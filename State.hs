{-# LANGUAGE BangPatterns #-}
module State where

import Fail (fatal)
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
import System.FilePath (takeFileName, (</>), takeDirectory, dropTrailingPathSeparator, isAbsolute, normalise)
import System.IO
    ( hPutStrLn, stderr, hFileSize, hSeek
    , withBinaryFile, IOMode(ReadMode), SeekMode(AbsoluteSeek)
    )
import System.OsPath (encodeFS)
import System.Posix.Files
    ( FileStatus
    , getFileStatus, getSymbolicLinkStatus, readSymbolicLink
    , fileSize, fileMode, modificationTime
    , deviceID, fileID, isDirectory, isSymbolicLink
    )
import System.Posix.Types (DeviceID, FileID)
import Ignore (Ignore, parse, ignores)
import qualified LinkTable
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Msg

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Builder as B
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as TEE (lenientDecode)
import qualified Data.Text.IO as TIO
import qualified Data.Text as T (pack, unpack)

-- | 空的 gitignore 规则集
emptyIgnore :: Ignore
emptyIgnore = parse (T.pack "")

-- | 四路 zip（base 只有 zip3）
zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4 as bs cs ds
zip4 _ _ _ _                     = []

-- ============================================================================
-- Data types
-- ============================================================================

-- | 文件状态
--
--   本地和远程都归一化到此类型：
--   * 本地：@EpochTime → UTCTime@（通过 'posixSecondsToUTCTime'）
--   * 远程：JSON 中的 epoch 秒整数 → 'UTCTime'（通过 json）
--   两者产生等价的 'Eq' 实例，'Sync.sync' 可直接比较。
--
--   名字用严格 'BS.ByteString' 而不是 'FilePath'（= String）：Map/Set 的键比较
--   从此是 memcmp，而不是逐字符走链表。实测 115 万条基线时，String 键让
--   'Sync.sync' 花 150 CPU 秒，换成 ByteString 后降到秒级。
data FileState = FileState
    { size     :: !Integer
    , mtime    :: !UTCTime
    , mode     :: !Int
    , filename :: !BS.ByteString
    } deriving (Show, Eq, Ord)

-- | 条目名（严格字节）→ 文件系统路径。
--
--   只在与文件系统 / 终端交互的边界用：内部一律拿字节当键。
nameToPath :: BS.ByteString -> FilePath
nameToPath = T.unpack . T.decodeUtf8With TEE.lenientDecode

-- | 'filename' 的路径形式（'nameToPath' 的便捷包装）
filenamePath :: FileState -> FilePath
filenamePath = nameToPath . filename

-- | 文件系统路径 → 条目名（构造 'FileState' 时用）
pathToName :: FilePath -> BS.ByteString
pathToName = T.encodeUtf8 . T.pack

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
currentState root = (\(fs, _, _, _) -> fs) <$> currentStateWith False root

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
currentStateWith :: Bool -> FilePath -> IO ([FileState], [(FilePath, Bool)], [BS.ByteString], [BS.ByteString])
currentStateWith cleanup root = do
    ign <- readIgnore root
    mRootId <- dirIdent root
    let seed = maybe [] (:[]) mRootId
    res <- scanRelFrom cleanup False seed root root "" BS.empty ign
    -- 文件条目在扫描时就构造好了（'fileStateOf'），这里不再逐条重查 / 转换
    return (srFiles res, srRmdir res, srLinks res, srLinkRoots res)

-- | 把 stat 结果就地变成 'FileState'（扫描时调用，避免把 FileStatus 留在列表里）
fileStateOf :: BS.ByteString -> FileStatus -> FileState
fileStateOf nameBS fs =
    FileState (fromIntegral (fileSize fs))
              (posixSecondsToUTCTime (realToFrac (modificationTime fs)))
              (fromIntegral (fileMode fs) .&. 0o7777)
              nameBS

-- ============================================================================
-- 扫描：文件阶段
-- ============================================================================

-- | 条目分类（文件阶段）
--
--   **链接对路径透明**：这里用 stat 跟随，指向目录的链接就是目录（递归进去
--   取内容）、指向文件的链接就是文件（size/mtime 取自目标）。盘上是链接还是
--   真实节点，在这一阶段没有区别 —— 路径读写本来就穿透它。进入链接后得到的
--   一切当普通文件同步，不检查指向破坏。
--
--   唯一的例外是**悬空链接**（目标不存在）：没有内容可比，整条跳过。
--   链接本身仍由链接阶段按 lstat 同步，两阶段各管各的。
--
--   0.4.0~0.4.2 曾按相对深度分治（第一层展开、深层保留为链接），2026-12-12
--   撤销：那一套把“是不是链接”当成需要分阶段判断的事，结果链接被文件阶段
--   当成真实内容要求传输，而链接阶段又把它当另一回事 —— 来回拉扯。
data EntryKind
    = SkipEntry   -- ^ 悬空链接 / 扫描期间消失：整条跳过
    | DirEntry    -- ^ 目录（含指向目录的链接）：递归进去取内容（目录自身不记条目）
    | FileEntry   -- ^ 文件（含指向文件的链接）：记为条目（size/mtime 取自跟随后的目标）
    | NestedLinkEntry   -- ^ 穿透后遇到的链接：记为条目（size/mtime 取链接自身），原样同步链接，不进入
    deriving (Eq, Show)

-- | 分类一个条目。返回 @(类型, 跟随后的 stat, 是否来自链接穿透)@。
--
--   **链接只穿透一层**（仓库下的链接是真実文件，它指向的东西不属于仓库）：
--   * @inLink = False@（普通路径）遇到链接 → 读一次指向：
--       指向文件 → 'FileEntry'；指向目录 → 'DirEntry'（标记 linked）；
--       悬空 / 指向另一个链接 → 'SkipEntry'（不再跟）。
--   * @inLink = True@（已经穿透一次、递归进了链接指向的目录）→ 再遇到链接
--       一律 'SkipEntry'：不展开、不跟随。链接本身由链接阶段同步。
--   这样同时也消除了“链接指向祖先目录”的循环风险。
--
--   第二个返回值是**目标自己的 lstat**（@Nothing@ 表示不是文件），
--   随扫描一并拿走，不需要在 'currentStateWith' 里重查。
classifyEntry :: Bool -> FilePath -> IO (EntryKind, Maybe FileStatus, Bool)
classifyEntry inLink path = do
    lst <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case lst of
        Left _ -> return (SkipEntry, Nothing, False)
        Right st
            | isSymbolicLink st ->
                if inLink
                    then return (NestedLinkEntry, Just st, False)   -- 穿透后：记录链接本身，不进入
                    else followOne path
            | isDirectory st -> return (DirEntry, Nothing, False)
            | otherwise      -> return (FileEntry, Just st, False)
  where
    followOne p = do
        raw <- (try (readSymbolicLink p) :: IO (Either IOException FilePath))
        case raw of
            Left _ -> return (SkipEntry, Nothing, False)
            Right t -> do
                let target = if isAbsolute t then t
                             else normalise (takeDirectory p </> t)
                tst <- (try (getSymbolicLinkStatus target) :: IO (Either IOException FileStatus))
                return $ case tst of
                    Left _   -> (SkipEntry, Nothing, False)   -- 悬空
                    Right ts
                        | isSymbolicLink ts -> (SkipEntry, Nothing, False)  -- 只穿透一层
                        | isDirectory ts    -> (DirEntry, Nothing, True)
                        | otherwise         -> (FileEntry, Just ts, True)

-- | 一次目录递归扫描的产物
--
--   清理空目录需要在**离开目录时**知道它现在空不空，所以递归要把三件事带回来：
--   子树里的文件、子树里**发起过的每一次 rmdir**（路径 + 是否真的删掉）、
--   以及**本目录自身是否刚被删掉**（父目录据此判断自己是否也空了）。
--
--   @srRmdir@ 里出现 @False@ 意味着"预期必然成功"没有成立 —— 那是一个信号，
--   原样上报给主控端告警，不在这里抹掉。
data ScanResult = ScanResult
    { srFiles    :: [FileState]            -- ^ 本目录及其子树里的文件（相对 root 的名字）+ 属性
    , srRmdir    :: [(FilePath, Bool)]     -- ^ 发起过的 rmdir：相对路径 + 是否真的删掉（深 → 浅）
    , srRemoved  :: Bool                   -- ^ 本目录**自身**是否刚被删掉
    , srLinks    :: [BS.ByteString]        -- ^ 文件阶段里“穿透后遇到的链接”的相对路径
    , srLinkRoots :: [BS.ByteString]       -- ^ 第一层指向目录的链接（穿透入口），用于 rename 边界
    }

-- | 空结果：软链接环 / 扫描期间消失 —— 没有文件，也没发起过 rmdir，自身不视为已删
--   （那些条目还留在盘上，所以上层目录不该被判空）
emptyScan :: ScanResult
emptyScan = ScanResult [] [] False [] []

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
--   软链接在这里就是普通路径（stat 跟随、读写删都穿透中间链接）；
--   悬空链接扫不到东西，整条跳过（链接本身由链接阶段负责）。
--   环（@link -> .@ 这类）由 'descend' 里的祖先链 `dirIdent` 拦住。
--
--   清理（@cleanup = True@）：离开一个目录时，如果它**现在**已经空无一物，就 rmdir。
--   "空"的判据是扫描时看到的全部条目 —— 除了被跟踪的文件，被 ignore 的条目和
--   悬空链接也都算占位（'staying'），所以不会误删。
--
--   清理不特判软链接的子树（读、写、删都走同一条路径）。
--
--   @inLink@ = 当前目录是否已经位于“穿透一次的链接”之下：
--   此时再遇到链接不再展开（见 'classifyEntry'）。
scanRelFrom
    :: Bool                      -- ^ 是否顺带清理空目录（False = 纯只读扫描）
    -> Bool                      -- ^ 当前目录是否在“已穿透的链接”下
    -> [(DeviceID, FileID)]       -- ^ 当前路径上各级目录（解析后）的身份，用于环检测
    -> FilePath                   -- ^ 同步根
    -> FilePath                   -- ^ 当前目录的绝对路径
    -> FilePath                   -- ^ 当前目录的相对路径（String，给 ignore 用）
    -> BS.ByteString              -- ^ 当前目录的相对路径（ByteString，给 FileState 用）
    -> Ignore -> IO ScanResult
scanRelFrom cleanup inLink visited root dir relDirStr relDirBS ignoreRules = do
    entries <- listDirectory dir
    let atRoot  = dir == root
        visible = [ e | e <- entries
                      , not (atRoot && takeFileName e == ".bisync") ]

    -- 相对路径在这里一次拼好：String 给 ignore，ByteString 给 FileState。
    -- 不再对每个文件做 makeRelative（前缀比较）或整条路径的 pathToName。
    let fullPaths = [dir </> e | e <- visible]
        relStrs   = [ if null relDirStr then e else relDirStr </> e | e <- visible ]
        relBSs    = [ if BS.null relDirBS then pathToName e
                      else relDirBS <> B8.singleton '/' <> pathToName e
                    | e <- visible ]
    kinds <- mapM (classifyEntry inLink) fullPaths

    osPaths  <- mapM encodeFS relStrs
    let isDirFlag (k, _, _) = case k of DirEntry -> True; _ -> False
        ignored  = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
        items    = zip (zip4 fullPaths relStrs relBSs kinds) ignored
        -- 一次遍历 items，严格累加四个结果：避免 items 被多个惰性列表推导
        -- 共享、整份保留；也避免文件条目以 thunk 形式堆到最后才求值。
        (anyStaying, dirsRev, filesRev, linksRev, rootsRev) = foldl' step (False, [], [], [], []) items
        dirs      = reverse dirsRev       -- 递归子目录：完整路径 + 两条相对路径
        fileStats = reverse filesRev      -- 直接就是 [FileState]
        files     = fileStats
        linkNames = reverse linksRev      -- 穿透后遇到的链接（相对路径）
        linkRoots = reverse rootsRev      -- 第一层指向目录的链接（穿透入口）

    subs <- mapM descend dirs
    let relFiles  = fileStats
        rmdirSub  = concatMap srRmdir subs
        -- 本目录现在空不空：没有留在盘上的条目、没有文件、且每个子目录都被删掉了
        emptyNow  = not anyStaying && null files && all srRemoved subs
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
        { srFiles    = concatMap srFiles subs ++ relFiles
        , srRmdir    = rmdirSub ++ rmdirSelf      -- 深 → 浅：子目录先删，父目录才可能空
        , srRemoved  = removed
        , srLinks    = concatMap srLinks subs ++ linkNames
        , srLinkRoots = concatMap srLinkRoots subs ++ linkRoots
        }
  where
    -- 一次遍历 items：累积“是否有留在盘上的条目”、递归目录、文件条目、链接条目、顶层链接。
    -- 严格累加（BangPatterns + foldl'），不留下 thunk 链。
    step (!anyS, !ds, !fs, !ls, !rs) ((fp, relS, relB, (k, mfs, linked)), ign)
        | ign || k == SkipEntry = (True, ds, fs, ls, rs)
        | k == DirEntry         = (anyS, (fp, relS, relB, linked) : ds, fs, ls,
                                   if linked then relB : rs else rs)
        | k == NestedLinkEntry  = case mfs of
            Just stt -> (anyS, ds, fileStateOf relB stt : fs, relB : ls, rs)
            Nothing  -> (anyS, ds, fs, ls, rs)
        | otherwise = case mfs of
            Just stt -> (anyS, ds, fileStateOf relB stt : fs, ls, rs)
            Nothing  -> (anyS, ds, fs, ls, rs)

    -- 进入子目录：环检测；若这个目录是从链接穿透得来的，后续一律 inLink=True。
    descend (d, relS, relB, linked) = do
        mIdent <- dirIdent d
        case mIdent of
            Just ident
                | ident `elem` visited -> do
                    hPutStrLn stderr $ "WARNING: symlink loop skipped: " ++ d
                    return emptyScan
                | otherwise -> scanRelFrom cleanup (inLink || linked) (ident : visited)
                                              root d relS relB ignoreRules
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
    return $ FileState sz mt md (pathToName relPath)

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
scanRelLinks :: Maybe LinkTable.Table -> FilePath -> Ignore -> IO [FilePath]
-- 表模式：**表就是真相**，不扫目录 —— 只把表里的键按 ignore 过滤后返回。
--   磁盘上没有对应目录是正常的（链接目标的内容可能还没同步过来），
--   所以不能靠 listDirectory 来找"哪些条目是链接"。
scanRelLinks (Just tbl) root ignoreRules = do
    let names = Map.keys tbl
    osPaths <- mapM encodeFS names
    kinds <- mapM (\n -> do
                       isDir <- doesDirectoryExist (root </> n)
                       return (if isDir then LinkDirEntry else LinkEntry)) names
    let isDirFlag k = k == LinkDirEntry
        ignored = zipWith (ignores ignoreRules) osPaths (map isDirFlag kinds)
    return [ n | (n, ign) <- zip names ignored, not ign ]

scanRelLinks Nothing root ignoreRules = scanLinksWith root ignoreRules

-- | 递归收集同步目录下的**全部**软链接（不跟随，目录链接不进入它的子树），
--   返回相对路径；**第一层也算**。
--
--   链接阶段与 jail 转换 / 预检共用这一套口径：
--   链接就是链接，不管它在第几层、指向目录还是文件，都由链接阶段
--   用同一套 diff / 冲突消解 / 传输算法同步它本身；链接下的内容不归同步管。
--
--   为什么曾经分成两种口径（0.4.0~0.4.2）：那时让文件阶段把第一层链接
--   **展开**成真实内容同步。实测后果是链接被当成真实文件要求传输，
--   而落地的链接阶段又把它当另一回事 —— 来回拉扯。现在口径统一：
--   链接阶段收所有链接（含第一层），文件阶段穿透链接、只看路径上的内容。
scanLinksWith :: FilePath -> Ignore -> IO [FilePath]
scanLinksWith root ignoreRules = go root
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

            -- 每条链接就是一个条目，**目录链接也不递归进去**：
            -- 链接下的内容不归链接阶段管。
            links    = [ l | (l, k) <- kept, k == LinkEntry || k == LinkDirEntry ]
            realDirs = [ d | (d, RealDirEntry) <- kept ]

        subsReal <- concat <$> mapM go realDirs
        return (map (makeRelative root) links ++ subsReal)

-- | 扫描同步目录中**所有真实链接**（不限深度），供 jail 预检使用。
scanAllRealLinks :: FilePath -> Ignore -> IO [FilePath]
scanAllRealLinks = scanLinksWith

-- | 扫描同步目录中所有"可见"软链接（相对路径）
scanLinks :: Maybe LinkTable.Table -> FilePath -> IO [FilePath]
scanLinks mtbl root = do
    ign <- readIgnore root
    scanRelLinks mtbl root ign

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
    return $ FileState sz mt md (pathToName relPath)

-- | 同 'statLinkRel'，但支持链接表模式（表里只有 target 与 mtime）。
statLinkRelT :: Maybe LinkTable.Table -> FilePath -> FilePath -> IO FileState
statLinkRelT Nothing      root relPath = statLinkRel root relPath
statLinkRelT (Just tbl) _ relPath = case Map.lookup relPath tbl of
    Nothing -> ioError (userError ("link table: no entry for " ++ relPath))
    Just e  -> return $ FileState
        (LinkTable.entrySize e)
        (posixSecondsToUTCTime (fromIntegral (LinkTable.entryMtime e)))
        0o777
        (pathToName relPath)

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
    -> IO ([FileState], Maybe (Set.Set BS.ByteString))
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
            let dels = Set.fromList (filter (not . BS.null) (bsLines raw))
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
        let lineBytes = filter (not . BS.null) (bsLines raw)
        return $ map parseLineStrict lineBytes

-- | 解析一行 @"size,mtime,filename"@（字节直接切片，不经过 String），失败则 error 退出
--   mode 不存储在 state 文件中，解析时填 0（仅用于 diff 比较，不参与 sameFile）
parseLineStrict :: BS.ByteString -> FileState
parseLineStrict line =
    let (sizeStr, rest1) = B8.break (== ',') line
        (mtimeStr, rest2) = B8.break (== ',') (BS.drop 1 rest1)
        file = BS.drop 1 rest2
    in case (B8.readInt sizeStr, B8.readInteger mtimeStr) of
        (Just (sz, _), Just (mt, _))
            | not (BS.null rest1), not (BS.null rest2) ->
                FileState
                    (fromIntegral sz)
                    (posixSecondsToUTCTime (realToFrac (mt :: Integer)))
                    0
                    (BS.copy file)   -- 切片会拖住整块 buffer：拷一份独立的
        _ -> bad
  where
    bad = error $ "parseLineStrict: invalid state line: " ++ B8.unpack line

-- | 写入 state 文件（原始字节写入，必须成功否则退出）
writeEntries :: FilePath -> [FileState] -> IO ()
writeEntries fp entries = do
    createDirectoryIfMissing True (takeDirectory fp)
    let tmpFp = fp ++ ".tmp"
    let content = BS.concat
            [ B8.pack (show (size fs) ++ "," ++ show (posixSecs (mtime fs)) ++ ",")
              <> filename fs
              <> BS.singleton 10
            | fs <- entries ]
    BS.writeFile tmpFp content
    renameFile tmpFp fp
    -- 确认写入成功
    written <- BS.readFile fp
    when (BS.length written /= BS.length content) $
        fatal ("writeEntries: verification failed for " ++ fp)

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
indexStates :: [FileState] -> Map.Map BS.ByteString FileState
indexStates = Map.fromListWith (\_ old -> old) . map (\fs -> (filename fs, fs))

-- | 一批条目占用哪些文件名
nameSet :: [FileState] -> Set.Set BS.ByteString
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
appendAddedKind :: StateKind -> FilePath -> Maybe String -> FilePath -> Bool -> IO ()
appendAddedKind kind root mTag relPath isLink = do
    let stateDir = root </> ".bisync" </> fromMaybe "" mTag
        (_, addedName, _) = kindFileNames kind
        addedFp = stateDir </> addedName
    createDirectoryIfMissing True stateDir
    mtbl <- linkTableOf root
    -- 文件阶段的“穿透后链接”用 lstat（链接自身的 size/mtime），
    -- 普通文件仍用 stat（跟随，指向文件的链接就是文件）。
    fs <- if isLink && kind == FileKind
              then statLinkRelT mtbl root relPath
              else statKindRelT mtbl kind root relPath
    let line = B8.pack (show (size fs) ++ "," ++ show (posixSecs (mtime fs)) ++ ",")
            <> pathToName relPath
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
            fatal (what ++ ": verification failed for " ++ fp)
        hSeek h AbsoluteSeek (sz - fromIntegral n)
        BS.hGet h n
    when (back /= line) $ fatal (what ++ ": verification failed for " ++ fp)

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
        prefix  = pathToName (dropTrailingPathSeparator linkRel)
        slash   = B8.singleton '/'
        under f = f == prefix || BS.isPrefixOf prefix f && BS.isPrefixOf slash (BS.drop (BS.length prefix) f)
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
                     , Msg.bytes (filename fs)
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
          <> Msg.strBuilder (filename fs)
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
                          (fromIntegral md) (BS.copy nm)
        _ -> error "parseStateValue: expected [size,mtime,mode,name]"

