module State where

import Control.Exception (catch, IOException, try)
import Control.Monad (filterM, when)
import Data.Bits ((.&.))
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)

import System.Directory
    ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist
    , listDirectory, removeDirectory, removeFile, renameFile
    )
import System.FilePath (takeFileName, (</>), takeDirectory, dropTrailingPathSeparator)
import System.IO
    ( hPutStrLn, stderr, hFileSize, hSeek
    , withBinaryFile, IOMode(ReadMode), SeekMode(AbsoluteSeek)
    )
import System.OsPath (encodeFS)
import System.Posix.Files
    ( FileStatus
    , getFileStatus, getSymbolicLinkStatus, fileSize, fileMode, modificationTime
    , deviceID, fileID, isDirectory, isSymbolicLink
    )
import System.Posix.Types (DeviceID, FileID)
import Ignore (Ignore, parse, ignores)
import qualified LinkTable
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Msg

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Text.Encoding as T
import qualified Data.Text.IO as TIO
import qualified Data.Text as T (pack, unpack)

-- | 空的 gitignore 规则集
emptyIgnore :: Ignore
emptyIgnore = parse (T.pack "")

-- ============================================================================
-- Data types
-- ============================================================================

-- | 文件状态
--
--   本地和远程都归一化到此类型：
--   * 本地：@EpochTime → UTCTime@（通过 'posixSecondsToUTCTime'）
--   * 远程：JSON 中的 epoch 秒整数 → 'UTCTime'（通过 json）
--   两者产生等价的 'Eq' 实例，'Sync.sync' 可直接比较。
data FileState = FileState
    { size     :: !Integer
    , mtime    :: !UTCTime
    , mode     :: !Int
    , filename :: !FilePath
    } deriving (Show, Eq, Ord)

-- | 单侧文件差异（4 种）
--
--   * 'Unchanged'  — 文件存在且未变
--   * 'New'        — 新增
--   * 'Updated'    — 修改
--   * 'Deleted'    — 删除
data DiffState = Unchanged | New | Updated | Deleted
    deriving (Show, Eq)

-- | 单侧文件在比较中的状态（精确 5 种，无冗余）
--
--   自身 4 种差异 + "该侧从未有过此文件"（Absent），
--   两者组合恰好覆盖 classifyOne 的全部输入域，
--   5×5 = 25 种双侧组合全部合法可达，无需 catch-all。
--
--   所有构造子都携带 'FileState'：即使是 'Absent'（该侧从未有过），
--   元信息（size=0, mtime=epoch）仍可用于 FileChange 输出与显示。
data SideState
    = Absent      !FileState      -- ^ 该侧从未有过此文件
    | SNew        !FileState      -- ^ 新增
    | SUpdated    !FileState      -- ^ 修改
    | SUnchanged  !FileState      -- ^ 未变
    | SDeleted    !FileState      -- ^ 删除
    deriving (Show, Eq, Ord)

-- | 文件变更决策，携带双方各自的 SideState
--
--   * 'Added'     — 本方应接收。root1Diff/root2Diff 说明两侧变化
--   * 'Del'   — 本方应删除
--   * 'Conflict'  — 双方冲突
--   * 'Noop' — 无变化
data FileChange
    = Noop FileState SideState SideState
    | Added     FileState SideState SideState
    | Del   FileState SideState SideState
    | Conflict  FileState SideState SideState
    deriving (Show, Eq)

-- ============================================================================
-- 获取当前文件状态（扫描 root 目录）
-- ============================================================================

-- | 从 @.bisync/ignore@ 读取忽略规则（**仓库级**，所有 profile 共用）
--
--   文件名与文件内容一律按 UTF-8 处理（进程入口已固定编码，见 Main.main）。
readIgnore :: FilePath -> IO Ignore
readIgnore root = do
    let ignoreFile = root </> ".bisync" </> "ignore"
    exists <- doesFileExist ignoreFile
    if exists
        then parse <$> TIO.readFile ignoreFile
        else return emptyIgnore

-- | 扫描 root 目录，返回所有文件的 FileState 列表（相对路径）
--
--   起始时用同步根自身的 (dev,ino) 播种环检测，这样 @link -> .@ 这类
--   指回根目录的链接在第 1 层就会被切断。
--
--   **只读**：不会改动文件树（@hsbisync diff@ 用的就是它）。
currentState :: FilePath -> IO [FileState]
currentState root = fst <$> currentStateWith False root

-- | 扫描 root 目录：返回（文件的 FileState 列表, 本次**每一次 rmdir 尝试**）。
--
--   @cleanup = True@ 时，**在扫描过程中**把空目录 rmdir 掉 —— 扫描本来就要
--   进入/查看/离开每一个目录，空判定是顺带得出的，不必再走一趟文件树。
--
--   判空用的是"扫描时看到的全部条目"，不只看被跟踪的文件：被 ignore 的条目与
--   悬空链接都**留在盘上**（见 'staying'），只要还剩一条，这个目录就不算空。
--   所以每个 rmdir 都是判定之后的提交，**应该总是成功**；只回报不抛异常
--   （见 'tryRemoveDirectory'）。
--
--   第二项记录**发起过的每一次 rmdir**（不只是成功的）：Bool = 是否真的删掉了。
--   正常情况下它恒为 True，所以出现 False 就是一个**值得看的信号**
--   （竞态 / 挂载点 EBUSY / 权限 / 只读文件系统），由主控端上报，不在这里吞掉。
--
--   同步流程用 @cleanup = True@；只读预览（diff）用 'currentState'。
currentStateWith :: Bool -> FilePath -> IO ([FileState], [(FilePath, Bool)])
currentStateWith cleanup root = do
    ign <- readIgnore root
    mRootId <- dirIdent root
    let seed = maybe [] (:[]) mRootId
    res <- scanRelFrom cleanup seed 0 root root ign
    sts <- mapM (statRel root) (srFiles res)
    return (sts, srRmdir res)

-- | @dir@ 相对 @root@ 的深度（相等为 0）。
--   供需要从任意子目录起步的调用方（如 'scanRelLinks'）定初值。
relDepth :: FilePath -> FilePath -> Int
relDepth root dir
    | dir == root = 0
    | otherwise   = length (filter (== '/') (makeRelative root dir)) + 1

-- ============================================================================
-- 扫描：文件阶段
-- ============================================================================

-- | 条目分类（文件阶段）
--
--   判据是**相对深度**（@depth@ = 1 表示同步根的直接子项），而不是
--   “是否在链接子树内”——后者在两端会得出相反结果：
--   同一个 @projA/inner_link@，在源端位于链接子树内，
--   对端却是普通目录 @projA/@ 下的第 2 层，于是被重复记录（实测踩到）。
--   深度是两端对同一个相对路径都能一致算出的量，不会分叉。
--
--   * @depth == 1@（同步根直接子项）：链接要**展开** —— 指向目录的递归进去，
--     指向文件的当普通文件。这就是 polyrepo 用法：根里放 @projA -> /src/projA@，
--     对端得到**真实目录 + 真实文件**，而不是一个指向本地路径的链接。
--
--   * @depth > 1@：链接不再跟随（'SymlinkEntry'），原样复制成链接由链接阶段负责。
--     它们“并不真实存在于同步目录中，而是一次展开的产物”。
--
--   为什么不无限制展开：多个链接指向同一文件时，同一份内容会被当成
--   多个文件反复扫描、反复同步；而且写入会穿透到链接目标
--   （可能在同步根之外，实测出现过无提示改写根外文件）。
--   **只展开同步根的第一层**，再往下不蔓开。
data EntryKind
    = SkipEntry        -- ^ 悬空节点 / 扫描期间消失：整条跳过
    | LinkToDirEntry   -- ^ 首层链接→目录：展开（递归进去）
    | LinkToFileEntry  -- ^ 首层链接→文件：当普通文件（读目标内容）
    | SymlinkEntry     -- ^ 深层链接：不跟随，交给链接阶段
    | DirEntry         -- ^ 真实目录：递归进去取内容（目录自身不记条目）
    | FileEntry        -- ^ 真实文件：记为条目
    deriving (Eq, Show)

-- | 分类一个条目。@depth@ = 距同步根的层数（根的直接子项为 1）
classifyEntry :: Int -> FilePath -> IO EntryKind
classifyEntry depth path = do
    lst <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case lst of
        Left _ -> return SkipEntry
        Right st
            | isSymbolicLink st ->
                if depth > 1
                    -- 深层链接：不再跟随（悬空与否都不管）
                    then return SymlinkEntry
                    -- 首层：看它指向什么，决定展开成目录还是文件
                    else do
                        tgt <- (try (getFileStatus path) :: IO (Either IOException FileStatus))
                        return $ case tgt of
                            Right tg | isDirectory tg -> LinkToDirEntry
                            Right _                   -> LinkToFileEntry
                            -- 悬空链接：没有内容可展开（链接阶段也不记：它在首层）
                            Left _                    -> SkipEntry
            | isDirectory st -> return DirEntry
            | otherwise      -> return FileEntry

-- | 一次目录递归扫描的产物
--
--   清理空目录需要在**离开目录时**知道它现在空不空，所以递归要把三件事带回来：
--   子树里的文件、子树里**发起过的每一次 rmdir**（路径 + 是否真的删掉）、
--   以及**本目录自身是否刚被删掉**（父目录据此判断自己是否也空了）。
--
--   @srRmdir@ 里出现 @False@ 意味着"预期必然成功"没有成立 —— 那是一个信号，
--   原样上报给主控端告警，不在这里抹掉。
data ScanResult = ScanResult
    { srFiles   :: [FilePath]             -- ^ 本目录及其子树里的文件（相对 root）
    , srRmdir   :: [(FilePath, Bool)]     -- ^ 发起过的 rmdir：相对路径 + 是否真的删掉（深 → 浅）
    , srRemoved :: Bool                   -- ^ 本目录**自身**是否刚被删掉
    }

-- | 空结果：软链接环 / 扫描期间消失 —— 没有文件，也没发起过 rmdir，自身不视为已删
--   （那些条目还留在盘上，所以上层目录不该被判空）
emptyScan :: ScanResult
emptyScan = ScanResult [] [] False

-- | rmdir 一个**已判定为空**的目录；返回是否真的删掉了。
--
--   只用 rmdir（'removeDirectory'）—— **绝不做递归删除**；失败不抛异常，
--   由调用方把这次尝试（含失败）报上去（挂载点 EBUSY / 权限 / 竞态）。
tryRemoveDirectory :: FilePath -> IO Bool
tryRemoveDirectory d = do
    r <- (try (removeDirectory d) :: IO (Either IOException ()))
    return (either (const False) (const True) r)

-- | 目录解析后的身份 (dev, ino)，跟随软链接；不存在返回 Nothing
--   用于切断软链接环（例如 @link -> .@ 这类指回祖先目录的链接）
dirIdent :: FilePath -> IO (Maybe (DeviceID, FileID))
dirIdent path = do
    r <- (try (getFileStatus path) :: IO (Either IOException FileStatus))
    return $ case r of
        Right st -> Just (deviceID st, fileID st)
        Left _   -> Nothing

-- | 递归扫描（文件阶段）：返回文件相对路径 + 本次顺带删掉的空目录
--
--   软链接按**相对深度**处理（见 'classifyEntry'）：
--   * 第一层：展开 —— 链接→目录递归进去，链接→文件当普通文件；
--   * 更深层：'SymlinkEntry'，整条跳过，交给链接阶段。
--   所以扫出的文件路径，其第 1 层可能是“链接展开后”的真实内容，
--   更深处的路径则一定不在链接上。
--
--   清理（@cleanup = True@）：离开一个目录时，如果它**现在**已经空无一物，就 rmdir。
--   "空"的判据是扫描时看到的全部条目 —— 被 ignore 的条目、悬空节点和
--   深层链接都算占位（'staying'），所以不会误删。
--
--   **最后一段是链接时不尝试 rmdir**：那一条目录项是**链接阶段的对象**，
--   清理本来就不该去删它（内核也会用 ENOTDIR 拒绝）。先判掉是为了不让
--   "明知会失败还发一次" 污染下面的失败上报。
scanRelFrom
    :: Bool                      -- ^ 是否顺带清理空目录（False = 纯只读扫描）
    -> [(DeviceID, FileID)]       -- ^ 当前路径上各级目录（解析后）的身份，用于环检测
    -> Int                        -- ^ @dir@ 自身的深度（同步根为 0，其直接子项为 1）
    -> FilePath -> FilePath -> Ignore -> IO ScanResult
scanRelFrom cleanup visited depth root dir ignoreRules = do
    entries <- listDirectory dir
    let atRoot  = dir == root
        visible = [ e | e <- entries
                      , not (atRoot && takeFileName e == ".bisync") ]

    let fullPaths  = [dir </> e | e <- visible]
    -- 本目录里的条目都在 depth+1 层
    kinds <- mapM (classifyEntry (depth + 1)) fullPaths

    -- 将路径转为相对于 root 的形式，供 gitignore 匹配
    let relPaths = map (makeRelative root) fullPaths
    osPaths  <- mapM encodeFS relPaths
    let isDirFlag k = case k of
            DirEntry -> True; LinkToDirEntry -> True; _ -> False
        ignored  = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
        -- 留在盘上的条目：被 ignore 的条目、悬空节点（'SkipEntry'）、**深层链接**。
        -- 只要还剩一条，本目录就永远不空 —— 这也是"不误删"的根据。
        -- 深层链接必须算占位：只含链接的目录若被判空，rmdir 会把用户的链接删掉。
        -- （第一层的链接不在此列：它们会被展开，不留在盘上。）
        staying  = [ fp | (fp, k, ign) <- zip3 fullPaths kinds ignored
                        , k == SkipEntry || k == SymlinkEntry || ign ]
        kept     = [ (fp, k) | (fp, k, ign) <- zip3 fullPaths kinds ignored
                             , k /= SkipEntry, k /= SymlinkEntry, not ign ]

    let dirs  = [ d | (d, DirEntry) <- kept ]
             ++ [ d | (d, LinkToDirEntry) <- kept ]
        -- 链接→文件：当普通文件（'statRel' 会跟随到目标取 size/mtime）
        files = [ f | (f, FileEntry)      <- kept ]
             ++ [ f | (f, LinkToFileEntry) <- kept ]

    subs <- mapM descend dirs
    let relFiles  = map (makeRelative root) files
        rmdirSub  = concatMap srRmdir subs
        -- 本目录现在空不空：没有留在盘上的条目、没有文件、且每个子目录都被删掉了
        emptyNow  = null staying && null files && all srRemoved subs
        rel       = makeRelative root dir

    (removed, rmdirSelf) <-
        if cleanup && not atRoot && emptyNow
            then do
                -- 最后一段是链接 → 那是链接阶段的对象，不尝试（不是失败，就没有记录）
                lst <- (try (getSymbolicLinkStatus dir)
                        :: IO (Either IOException FileStatus))
                case lst of
                    Right st | isSymbolicLink st -> return (False, [])
                    _ -> do
                        ok <- tryRemoveDirectory dir
                        -- 尝试过就记下来：成功/失败都报给主控端
                        return (ok, [(rel, ok)])
            else return (False, [])

    return ScanResult
        { srFiles   = concatMap srFiles subs ++ relFiles
        , srRmdir   = rmdirSub ++ rmdirSelf      -- 深 → 浅：子目录先删，父目录才可能空
        , srRemoved = removed
        }
  where
    -- 进入子目录：深度一律 +1（与“真实目录”/“链接引入”无关）
    descend d = do
        mIdent <- dirIdent d
        case mIdent of
            Just ident
                | ident `elem` visited -> do
                    hPutStrLn stderr $ "WARNING: symlink loop skipped: " ++ d
                    return emptyScan
                | otherwise -> scanRelFrom cleanup (ident : visited) (depth + 1) root d ignoreRules
            Nothing -> return emptyScan   -- 竞态：扫描期间消失

-- | 获取单个文件的 FileState（跟随软链接：size/mtime 取自目标）
--
--   第一层的“链接→文件”就是靠这里的跟随取到目标内容的：
--   相对路径仍是链接名，但 size/mtime 来自目标文件，于是对端会落成真实文件。
statRel :: FilePath -> FilePath -> IO FileState
statRel root relPath = do
    let fullPath = root </> relPath
    fs <- getFileStatus fullPath
    let sz = fromIntegral (fileSize fs)
        mt = posixSecondsToUTCTime (realToFrac (modificationTime fs))
        md = fromIntegral (fileMode fs) .&. 0o7777
    return $ FileState sz mt md relPath

-- ============================================================================
-- 扫描：链接阶段（不跟随，只收链接本身）
-- ============================================================================

-- | 链接扫描的条目分类
--
--   指向目录的链接**不**递归进去：一条链接就是一个条目，不展开成内容；
--   链接下的内容不归同步管（用户 2026-12-12 定的口径）。
data LinkEntryKind
    = LinkEntry       -- ^ 指向文件的链接，或悬空链接：都是一条链接条目
    | LinkDirEntry    -- ^ 指向目录的链接：一条链接条目，不递归
    | RealDirEntry    -- ^ 真实目录：递归
    | OtherEntry      -- ^ 普通文件/消失的条目：跳过
    deriving (Eq, Show)

classifyLinkEntry :: FilePath -> IO LinkEntryKind
classifyLinkEntry path = do
    lst <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case lst of
        Left _ -> return OtherEntry
        Right st
            | isSymbolicLink st -> do
                tgt <- (try (getFileStatus path) :: IO (Either IOException FileStatus))
                return $ case tgt of
                    Right tg | isDirectory tg -> LinkDirEntry
                    _                         -> LinkEntry
            | isDirectory st -> return RealDirEntry
            | otherwise      -> return OtherEntry

-- | 递归收集**深层**软链接，返回相对路径
--
--   与文件阶段同口径：跳过根目录下的 @.bisync@、按 ignore 规则过滤
--   （目录链接按"目录"参与匹配，使 @dir/@ 这类规则能命中）。
--
--   **第一层的链接不记录**：它们会被文件阶段**展开**成真实目录/文件
--   （polyrepo 用法）。若在这里也当链接同步，对端会先建出一个链接，
--   文件阶段再往 @链接/子路径@ 写时会穿透回源端——实测过的真实故障路径。
--
--   但**要递归进入**第一层的目录链接：里面的链接（更深层）要原样同步成链接。
--   判据与文件阶段一致：只看相对深度，不看"在不在链接子树内"（后者两端会分叉）。
--
--   第一个参数是"链接表模式"：
--     * @Nothing@      —— 普通仓库：用 lstat 判断是不是链接；
--     * @Just table@   —— jail 型仓库：磁盘上没有真链接（都是真实目录/文件），
--                         **表中命中即当链接**，且绝不解析它的目标。
scanRelLinks :: Maybe LinkTable.Table -> FilePath -> FilePath -> Ignore -> IO [FilePath]
-- 表模式：**表就是真相**，不扫目录 —— 只把表里的键按 ignore 过滤后返回。
--   磁盘上没有对应目录是正常的（链接目标的内容可能还没同步过来），
--   所以不能靠 listDirectory 来找"哪些条目是链接"。
scanRelLinks (Just tbl) root _ ignoreRules = do
    let names = Map.keys tbl
    osPaths <- mapM encodeFS names
    kinds <- mapM (\n -> do
                       isDir <- doesDirectoryExist (root </> n)
                       return (if isDir then LinkDirEntry else LinkEntry)) names
    let isDirFlag k = k == LinkDirEntry
        ignored = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
    return [ n | (n, ign) <- zip names ignored, not ign ]

scanRelLinks Nothing root dir0 ignoreRules0 = go (relDepth root dir0) dir0 ignoreRules0
  where
    -- @depth@ = @dir@ 自身的深度（同步根为 0），与文件阶段 'classifyEntry' 同一口径
    go depth dir ignoreRules = do
        entries <- listDirectory dir
        let atRoot  = dir == root
            visible = [ e | e <- entries
                          , not (atRoot && takeFileName e == ".bisync") ]

        let fullPaths = [dir </> e | e <- visible]
        kinds <- mapM classifyLinkEntry fullPaths

        let relPaths = map (makeRelative root) fullPaths
        osPaths <- mapM encodeFS relPaths
        let isDirFlag k = case k of LinkDirEntry -> True; RealDirEntry -> True; _ -> False
            ignored  = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
            kept     = [ (fp, k)
                       | (fp, k, ign) <- zip3 fullPaths kinds ignored
                       , k /= OtherEntry, not ign ]

        -- 只记录**深层**链接（@depth >= 1@ 意味着条目在 depth+1 >= 2 层）：
        -- 首层的链接归文件阶段展开（polyrepo），在这里也记会让对端先建出链接，
        -- 文件阶段再往里写就穿透回源端。
        let links  = [ l | (l, k) <- kept, depth >= 1
                        , k == LinkEntry || k == LinkDirEntry ]
            realDirs = [ d | (d, RealDirEntry) <- kept ]
            -- 首层的目录链接：**不记录，但递归进去**，找里面的深层链接
            linkDirs = [ d | (d, LinkDirEntry) <- kept, depth == 0 ]

        subsReal <- concat <$> mapM (\d -> go (depth + 1) d ignoreRules) realDirs
        subsLink <- concat <$> mapM (\d -> go (depth + 1) d ignoreRules) linkDirs
        return (map (makeRelative root) links ++ subsReal ++ subsLink)

-- | 扫描同步目录中**所有真实链接**（不限深度），供 jail 转换 / 预检使用。
--
--   与 'scanRelLinks' 的区别：后者是**链接阶段**的口径，会跳过第一层链接
--   （那一层归文件阶段展开）。但 jail 必须把**每一个**真实链接收进表 ——
--   否则表建成空表，链接阶段会判它们“消失”并向对端传播删除（实测踩到：
--   @jail: 0 link(s)@，而目录里明明有一条链接）。
--
--   所以这里不走 'scanRelLinks'，而是把所有 lstat 为链接的条目、连同
--   目录链接子树里的链接全部收集起来（目录链接自身也算一条，但不进它的子树：
--   表只需键到链接这一层）。
scanAllRealLinks :: FilePath -> Ignore -> IO [FilePath]
scanAllRealLinks root ignoreRules = go root
  where
    go dir = do
        entries <- listDirectory dir
        let atRoot  = dir == root
            visible = [ e | e <- entries
                          , not (atRoot && takeFileName e == ".bisync") ]

        let fullPaths = [dir </> e | e <- visible]
        kinds <- mapM classifyLinkEntry fullPaths

        let relPaths = map (makeRelative root) fullPaths
        osPaths <- mapM encodeFS relPaths
        let isDirFlag k = case k of LinkDirEntry -> True; RealDirEntry -> True; _ -> False
            ignored  = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
            kept     = [ (fp, k)
                       | (fp, k, ign) <- zip3 fullPaths kinds ignored
                       , k /= OtherEntry, not ign ]

            links    = [ l | (l, k) <- kept, k == LinkEntry || k == LinkDirEntry ]
            realDirs = [ d | (d, RealDirEntry) <- kept ]

        subs <- concat <$> mapM go realDirs
        return (map (makeRelative root) links ++ subs)

-- | 扫描同步目录中所有"可见"软链接（相对路径）
scanLinks :: Maybe LinkTable.Table -> FilePath -> IO [FilePath]
scanLinks mtbl root = do
    ign <- readIgnore root
    scanRelLinks mtbl root root ign

-- | 读本端的链接表：文件不存在 → @Nothing@（普通仓库）；内容坏 → 直接报错
--   （当空表会把所有链接判成"消失"，太危险）。
--
--   表是**仓库级**的（@.bisync/link_table.json@），与 profile 无关。
linkTableOf :: FilePath -> IO (Maybe LinkTable.Table)
linkTableOf root = do
    ok <- LinkTable.exists root
    if not ok
        then return Nothing
        else do
            r <- LinkTable.load root
            case r of
                Left e  -> ioError (userError e)
                Right t -> return (Just t)

-- | @.bisync@ 下的所有 profile 名（目录名，不含点开头的）
profilesUnder :: FilePath -> IO [FilePath]
profilesUnder root = do
    let dir = root </> ".bisync"
    has <- doesDirectoryExist dir
    if not has
        then return []
        else do
            es <- listDirectory dir
            filterM (doesDirectoryExist . (dir </>))
                    [ e | e <- es, not (isPrefixOf "." e) ]

-- | 扫描所有软链接的 FileState 列表（相对路径）
currentLinkState :: FilePath -> IO [FileState]
currentLinkState root = do
    mtbl <- linkTableOf root
    links <- scanLinks mtbl root
    mapM (statLinkRelT mtbl root) links

-- | 链接条目的元信息：lstat（不跟随）
--
--   size = st_size = 指向字符串长度，因此判定键 "(长度, 链接自身 mtime)" 就是
--   现有 'sameFile' 那套比较，完全不需要新比较函数。
statLinkRel :: FilePath -> FilePath -> IO FileState
statLinkRel root relPath = do
    fs <- getSymbolicLinkStatus (root </> relPath)
    let sz = fromIntegral (fileSize fs)
        mt = posixSecondsToUTCTime (realToFrac (modificationTime fs))
        md = fromIntegral (fileMode fs) .&. 0o7777
    return $ FileState sz mt md relPath

-- | 同 'statLinkRel'，但支持链接表模式（表里只有 target 与 mtime）。
statLinkRelT :: Maybe LinkTable.Table -> FilePath -> FilePath -> IO FileState
statLinkRelT Nothing      root relPath = statLinkRel root relPath
statLinkRelT (Just tbl) _ relPath = case Map.lookup relPath tbl of
    Nothing -> ioError (userError ("link table: no entry for " ++ relPath))
    Just e  -> return $ FileState
        (LinkTable.entrySize e)
        (posixSecondsToUTCTime (fromIntegral (LinkTable.entryMtime e)))
        0o777
        relPath

-- ============================================================================
-- 获取上次同步状态（从 .bisync/ 目录读取）
-- ============================================================================

-- ============================================================================
-- 状态文件：文件条目 / 链接条目
-- ============================================================================

-- | 状态文件种类
--
--   链接条目**完全复用**文件条目的机制与行格式（@size,mtime,path@）：
--   链接的 size = st_size = 指向字符串长度、mtime = 链接自身 mtime，
--   而指向字符串本身作为"内容"在传输阶段传递，不落在状态文件里。
data StateKind = FileKind | LinkKind
    deriving (Eq, Show)

-- | 各类别使用的三个文件名
kindFileNames :: StateKind -> (FilePath, FilePath, FilePath)
kindFileNames FileKind = ("state",      "added",      "deleted")
kindFileNames LinkKind = ("link_state", "link_added", "link_deleted")

-- | 取某个条目的元信息（相对路径 → FileState）
--
--   * 文件条目：用 'statRel'（第 1 层的"链接→文件"靠它跟随到目标取内容）
--   * 链接条目：lstat（链接自身语义）
statKindRel :: StateKind -> FilePath -> FilePath -> IO FileState
statKindRel FileKind = statRel
statKindRel LinkKind = statLinkRel

-- | 同 'statKindRel'，但链接条目可以走链接表
statKindRelT :: Maybe LinkTable.Table -> StateKind -> FilePath -> FilePath -> IO FileState
statKindRelT _ FileKind = statRel
statKindRelT mtbl LinkKind = statLinkRelT mtbl

-- | 从状态目录读取上次同步状态（只读，不写回不删文件）
--
--   自动合并 state / added / deleted 三个文件（链接阶段对应
--   @link_state@ / @link_added@ / @link_deleted@）：
--   * state   — 上次同步时的基准状态
--   * added   — 上次同步后新增的条目（覆盖/追加到 state）
--   * deleted — 上次同步后删除的条目（从 state 中移除）
--
--   与 'lastStateKind' 不同，此函数不修改任何文件。
readLastStateKind :: StateKind -> FilePath -> Maybe String -> IO [FileState]
readLastStateKind kind root mTag = do
    (st, mdels) <- readStateParts kind root mTag
    return $ case mdels of
        Nothing   -> st
        Just dels -> filter (\fs -> not (Set.member (filename fs) dels)) st

-- | 读三件套的“合并后、尚未应用 deleted”的结果
--
--   返回 @(条目, Just 被删除的名字集合)@；没有 deleted 文件时第二项是 'Nothing'
--   （与“文件存在但为空”区分：后者仍然要触发写回/清理，与旧行为一致）。
readStateParts
    :: StateKind -> FilePath -> Maybe String
    -> IO ([FileState], Maybe (Set.Set FilePath))
readStateParts kind root mTag = do
    let stateDir = root </> ".bisync" </> fromMaybe "" mTag
        (stateName, addedName, deletedName) = kindFileNames kind
        stateFile   = stateDir </> stateName
        addedFile   = stateDir </> addedName
        deletedFile = stateDir </> deletedName

    st <- readEntries stateFile

    hasAdded <- doesFileExist addedFile
    st' <- if hasAdded
        then do adds <- readEntries addedFile; return $ mergeAdds adds st
        else return st

    hasDeleted <- doesFileExist deletedFile
    if hasDeleted
        then do
            raw <- BS.readFile deletedFile
            let dels = Set.fromList (map (T.unpack . T.decodeUtf8) (bsLines raw))
            return (st', Just dels)
        else return (st', Nothing)

-- | 从状态目录读取上次同步状态，合并后写回并清理
--
--   内部调用 'lastStateKindT'，后者已写回 state 并删除 added / deleted。
lastStateKind :: StateKind -> FilePath -> Maybe String -> IO [FileState]
lastStateKind kind root mTag = fst <$> lastStateKindT kind root mTag

-- | 同 'lastStateKind'，但额外返回**本次被 deleted 抹掉的条目**（“墓碑”）。
--
--   用途：链接的删除要能再传播一步 —— 本轮删掉的链接，若对端仍持有**同一条**，
--   就顺手把对端也删掉；否则那端只显得“新增”，删除永远传不过去
--   （中转仓库 B 删掉后，C 还留着链接，下一轮 B 反而把链接重新收回来）。
--   墓碑本身照旧在本轮读状态时清掉，不会长期堆积。
lastStateKindT :: StateKind -> FilePath -> Maybe String -> IO ([FileState], [FileState])
lastStateKindT kind root mTag = do
    let stateDir = root </> ".bisync" </> fromMaybe "" mTag
        (stateName, addedName, deletedName) = kindFileNames kind
        stateFile   = stateDir </> stateName
        addedFile   = stateDir </> addedName
        deletedFile = stateDir </> deletedName

    (st, mdels) <- readStateParts kind root mTag
    let (kept, tombs) = case mdels of
            Nothing   -> (st, [])
            Just dels -> ( filter (\fs -> not (Set.member (filename fs) dels)) st
                         , [ fs | fs <- st, Set.member (filename fs) dels ] )

    hasAdded <- doesFileExist addedFile
    when (hasAdded || isJust mdels) $ do
        writeEntries stateFile kept
        when hasAdded       $ removeFileSilent addedFile
        when (isJust mdels) $ removeFileSilent deletedFile

    return (kept, tombs)

-- | 读取 state/added 文件（原始字节读，回避编码问题）
--
--   严格模式：空文件返回 []，非空则每行必须能解析，否则报错退出。
readEntries :: FilePath -> IO [FileState]
readEntries fp = do
    exists <- doesFileExist fp
    if not exists then return []
    else do
        raw <- BS.readFile fp
        let lineStrs = filter (not . null)
                     $ map (T.unpack . T.decodeUtf8)
                     $ bsLines raw
        return $ map parseLineStrict lineStrs

-- | 解析一行 "size,mtime,filename"，失败则 error 退出
--   mode 不存储在 state 文件中，解析时填 0（仅用于 diff 比较，不参与 sameFile）
parseLineStrict :: String -> FileState
parseLineStrict line =
    case break (== ',') line of
        (sizeStr, ',' : rest) ->
            case break (== ',') rest of
                (mtimeStr, ',' : file) ->
                    case (reads sizeStr, reads mtimeStr) of
                        ([(sz, "")], [(mt, "")]) ->
                            FileState
                                sz
                                (posixSecondsToUTCTime (realToFrac (mt :: Integer)))
                                0
                                file
                        _ -> bad
                _ -> bad
        _ -> bad
  where
    bad = error $ "parseLineStrict: invalid state line: " ++ line

-- | 写入 state 文件（原始字节写入，必须成功否则退出）
writeEntries :: FilePath -> [FileState] -> IO ()
writeEntries fp entries = do
    createDirectoryIfMissing True (takeDirectory fp)
    let tmpFp = fp ++ ".tmp"
    let content = BS.concat
            [ T.encodeUtf8 (T.pack (show (size fs) ++ "," ++ show (posixSecs (mtime fs)) ++ ","))
              <> T.encodeUtf8 (T.pack (filename fs))
              <> BS.singleton 10
            | fs <- entries ]
    BS.writeFile tmpFp content
    renameFile tmpFp fp
    -- 确认写入成功
    written <- BS.readFile fp
    when (BS.length written /= BS.length content) $
        error $ "writeEntries: verification failed for " ++ fp

-- | 合并 added 条目到 state：同文件名则覆盖，否则追加
--
--   用 Map/Set 索引（O((|st|+|adds|) log n)，不再每次线性重找）：
--   * 「同名覆盖」来自 Map，重复名字**保留先出现的那条**
--     （与旧的关联表 @lookup@ 语义一致）
--   * 追加部分先按名字去重：否则 added 里的重复行会在 state 里留两条同名记录
mergeAdds :: [FileState] -> [FileState] -> [FileState]
mergeAdds adds st =
    let addM    = indexStates adds
        stName  = nameSet st
        newOnes = [ a | a <- dedupOn filename adds, not (Set.member (filename a) stName) ]
    in map (\fs -> Map.findWithDefault fs (filename fs) addM) st ++ newOnes

-- ============================================================================
-- Helpers
-- ============================================================================

-- ============================================================================
-- 索引 / 去重（全部用 Map/Set：不要再用 linear lookup / notElem / nub）
-- ============================================================================

-- | 文件名 → 条目。同名重复时**保留先出现的那条**（与关联表 @lookup@ 语义一致）
indexStates :: [FileState] -> Map.Map FilePath FileState
indexStates = Map.fromListWith (\_ old -> old) . map (\fs -> (filename fs, fs))

-- | 一批条目占用哪些文件名
nameSet :: [FileState] -> Set.Set FilePath
nameSet = Set.fromList . map filename

-- | 顺序保持的去重（O(n log n)，替代 @Data.List.nub@ 的 O(n²)）：
--   按给定键判重，保留每个键**第一次**出现的那条
--
--   注意：**必须保序**（root1 的顺序在前），所以不能用 @Map.keys@ / @Set.toList@。
dedupOn :: Ord k => (a -> k) -> [a] -> [a]
dedupOn key = go Set.empty
  where
    go _    []       = []
    go seen (x : xs) | Set.member (key x) seen = go seen xs
                     | otherwise               = x : go (Set.insert (key x) seen) xs

dedup :: Ord a => [a] -> [a]
dedup = dedupOn id

-- | 按换行分割 ByteString（纯字节，不涉及编码）
bsLines :: BS.ByteString -> [BS.ByteString]
bsLines bs
    | BS.null bs = []
    | otherwise =
        let (line, rest) = BS.break (== 10) bs
            rest' = BS.dropWhile (== 10) rest
        in line : bsLines rest'

-- | monadic partition
partitionM :: (Monad m) => (a -> m Bool) -> [a] -> m ([a], [a])
partitionM _ []     = return ([], [])
partitionM p (x:xs) = do
    yes <- p x
    (ys, ns) <- partitionM p xs
    return $ if yes then (x:ys, ns) else (ys, x:ns)

-- | 静默删文件
removeFileSilent :: FilePath -> IO ()
removeFileSilent fp = catch (removeFile fp) handler
  where
    handler :: IOException -> IO ()
    handler _ = return ()

-- | 计算相对路径
makeRelative :: FilePath -> FilePath -> FilePath
makeRelative root path =
    let r = dropTrailingSlash root
    in dropTrailingSlash $ drop (length r + 1) path
  where
    dropTrailingSlash p
        | null p        = p
        | last p == '/' = init p
        | otherwise     = p

-- ============================================================================
-- Helper 复用：added/deleted 追加
-- ============================================================================

-- | 追加一条记录到 added / link_added（写入必须成功）
--
--   元信息按 kind 取：文件条目用 'statRel'（文件阶段扫出的路径已不含链接），
--   链接条目用 lstat。
appendAddedKind :: StateKind -> FilePath -> Maybe String -> FilePath -> IO ()
appendAddedKind kind root mTag relPath = do
    let stateDir = root </> ".bisync" </> fromMaybe "" mTag
        (_, addedName, _) = kindFileNames kind
        addedFp = stateDir </> addedName
    createDirectoryIfMissing True stateDir
    mtbl <- linkTableOf root
    fs <- statKindRelT mtbl kind root relPath
    let line = T.encodeUtf8 (T.pack (show (size fs) ++ "," ++ show (posixSecs (mtime fs)) ++ ","))
            <> T.encodeUtf8 (T.pack relPath)
            <> BS.singleton 10
    appendLineVerified "appendAdded" addedFp line

-- | 追加一条记录到 deleted / link_deleted（写入必须成功）
appendDeletedKind :: StateKind -> FilePath -> Maybe String -> FilePath -> IO ()
appendDeletedKind kind root mTag relPath = do
    let stateDir = root </> ".bisync" </> fromMaybe "" mTag
        (_, _, deletedName) = kindFileNames kind
        deletedFp = stateDir </> deletedName
    createDirectoryIfMissing True stateDir
    let line = T.encodeUtf8 (T.pack relPath) <> BS.singleton 10
    appendLineVerified "appendDeleted" deletedFp line

-- | 追加一行并**只校验刚写的这一行**（seek 到尾部读回比对）。
--
--   旧实现每追加一条都把整个文件读回来做 @isSuffixOf@：第 k 条要读 k 行，
--   N 条就是 O(N²) 字节。首次同步几万条 added 之后，光校验就要读十几 GB
--   ——用户看到的就是"统计已经打印出来，却还在等很久"。
--   这里成本与文件已有长度无关：一次追加 + 一次 seek 回读本行。
--
--   写入仍走 'BS.appendFile'（内核级 O_APPEND，跨进程原子），
--   校验另外用**只读句柄**打开 —— @AppendMode@ 的句柄不可读。
appendLineVerified :: String -> FilePath -> BS.ByteString -> IO ()
appendLineVerified what fp line = do
    BS.appendFile fp line
    let n = BS.length line
    back <- withBinaryFile fp ReadMode $ \h -> do
        sz <- hFileSize h
        when (sz < fromIntegral n) $
            error (what ++ ": verification failed for " ++ fp)
        hSeek h AbsoluteSeek (sz - fromIntegral n)
        BS.hGet h n
    when (back /= line) $ error (what ++ ": verification failed for " ++ fp)

-- | 刚在本端建/改了链接 @linkRel@：把本端文件状态里该链接**子树**下的基线条目作废。
--
--   为什么：链接此前在本端不可达（目标不存在、或本端原本是真实目录），扫描看不到
--   链接下的内容，那些基线条目已经过期。若不作废，diff 会得出 Deleted，进而让
--   **对端删掉自己的真实内容**；作废后这里对文件阶段就是"从未有过"（None），
--   走接收，等文件传过来（顺带把链接目标目录建出来）再以 added 记回正确状态。
--
--   只有一个副作用要注意：它会把合并后的基线写回 state（与 lastStateKind 一致）。
discardStateUnder :: FilePath -> Maybe String -> FilePath -> IO ()
discardStateUnder root mTag linkRel = do
    st <- lastStateKind FileKind root mTag
    let (stateName, _, _) = kindFileNames FileKind
        stateFile = root </> ".bisync" </> fromMaybe "" mTag </> stateName
        prefix  = dropTrailingPathSeparator linkRel
        under f = f == prefix || take (length prefix + 1) f == prefix ++ "/"
        dropped = [ filename fs | fs <- st, under (filename fs) ]
        kept    = [ fs | fs <- st, not (under (filename fs)) ]
    when (not (null dropped)) $ do
        writeEntries stateFile kept
        hPutStrLn stderr $ "  (baseline dropped under new symlink " ++ linkRel
            ++ ": " ++ show (length dropped) ++ " entries)"

-- | 比较两个 FileState 是否相同（基于 size 和整数秒级 mtime）
--   mode 不参与比较——权限变更不触发重新同步
sameFile :: FileState -> FileState -> Bool
sameFile a b =
    size a == size b &&
    posixSecs (mtime a) == posixSecs (mtime b)

-- | UTCTime → 整数 POSIX 秒
posixSecs :: UTCTime -> Integer
posixSecs = floor . utcTimeToPOSIXSeconds

-- | 计算单侧差异：last vs cur → [SideState]
--
--   索引化：一侧 O(n log n)，不再逐条线性查 prev / 线性 notElem 扫 cur
--   （n 大时那是 O(n²)，每次运行都要跑）。
diffOneSide :: [FileState] -> [FileState] -> [SideState]
diffOneSide prev cur =
    let prevM  = indexStates prev
        curSet = nameSet cur

        curDiffs = map (\fs ->
            case Map.lookup (filename fs) prevM of
                Nothing     -> SNew fs
                Just prevFs -> if sameFile fs prevFs
                    then SUnchanged fs
                    else SUpdated fs
            ) cur

        delDiffs = [ SDeleted fs
                   | fs <- prev
                   , not (Set.member (filename fs) curSet)
                   ]
    in curDiffs ++ delDiffs

-- ============================================================================
-- 状态列表的消息编解码（见 Msg：一行一个规范 JSON）
-- ============================================================================

-- | 状态列表 → 消息值（**位置式数组**，省掉每条重复的键名）：
--
--   > [[size,mtime,mode,name], ...]
--
--   设计取舍（2026-09-22 与用户定）：
--   * 不用二进制 JSON（CBOR）—— 实测它只省字节（-21%），不省 CPU；
--   * 批量数据用**数组**（对象形状 88.8 B/条 → 数组 55.8 B/条，解码也快一倍）；
--   * 名字只在这里转一次（'Msg.bytes' 接 UTF-8 字节），不再 String↔Text 反复转。
stateValue :: [FileState] -> Msg.Value
stateValue = Msg.arr . map one
  where
    one fs = Msg.arr [ Msg.int (size fs)
                     , Msg.int (posixSecs (mtime fs))
                     , Msg.int (fromIntegral (mode fs))
                     , Msg.bytes (T.encodeUtf8 (T.pack (filename fs)))
                     ]

-- | 状态列表的**流式编码**：直接写进 Builder，不建 `[Value]` 中间树。
--
--   输出字节与 'stateValue' 完全一致（同一套规范形状），只是省掉每条 4 个
--   `Value` 节点的分配——这就是 aeson `toEncoding` 那套“不建中间结构”的思路，
--   在 bytestring 上自己写只要十来行，不用引依赖。
stateBuilder :: [FileState] -> B.Builder
stateBuilder sts = B.word8 91 <> go sts <> B.word8 93
  where
    go []       = mempty
    go [x]      = one x
    go (x : xs) = one x <> B.word8 44 <> go xs
    one fs = B.word8 91
          <> Msg.intBuilder (size fs)                <> B.word8 44
          <> Msg.intBuilder (posixSecs (mtime fs))   <> B.word8 44
          <> Msg.intBuilder (fromIntegral (mode fs)) <> B.word8 44
          <> Msg.strBuilder (T.encodeUtf8 (T.pack (filename fs)))
          <> B.word8 93

-- | 从消息值解析状态列表（形状见 'stateValue'）
parseStateValue :: Msg.Value -> [FileState]
parseStateValue v = case Msg.asArr v of
    Nothing -> error "parseStateValue: expected an array"
    Just xs -> map oneEntry xs
  where
    oneEntry e = case Msg.asArr e of
        Just [a, b, c, d]
            | Just sz <- Msg.asInt a
            , Just mt <- Msg.asInt b
            , Just md <- Msg.asInt c
            , Just nm <- Msg.asStr d ->
                FileState sz (posixSecondsToUTCTime (fromIntegral mt))
                          (fromIntegral md) (T.unpack (T.decodeUtf8 nm))
        _ -> error "parseStateValue: expected [size,mtime,mode,name]"

