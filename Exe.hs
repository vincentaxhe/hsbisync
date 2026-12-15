module Exe where

import Fail (fatal)
import Control.Concurrent.Async (concurrently)
import Control.Exception (ErrorCall, IOException, bracket, catch, displayException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO
    ( IOMode(ReadMode), hClose, hFileSize, hFlush, openBinaryFile, stdout
    )
import System.Posix.User (getEffectiveUserName)
import qualified Data.Text as T (pack, unpack)
import qualified Data.Text.Encoding as T (encodeUtf8, decodeUtf8With)
import qualified Data.Text.Encoding.Error as TEE (lenientDecode)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8

import Connect (destroyHelper, handshakeInfo, prepareRemotes, spawnHelper)
import Ui
    ( showPrepare, changeName
    , showGroupFor, CandKind(..), showRmdirResults, showStats
    , showActionResult, showSummary, askProceed, pauseForReview )
import qualified LinkTable
import State
    ( FileState(..), FileChange(..), StateKind(..)
    , parseStateValue, statRel
    , currentStateWith, currentLinkState
    , lastStateKind, lastStateKindT, appendAddedKind, appendDeletedKind, discardStateUnder, posixSecs
    , linkTableOf, scanAllRealLinks
    , readIgnore
    , indexStates, dedup, sameFile, nameToPath
    )
import Sync (sync, SyncAction(..), resolveConflicts)
import Write
    ( HelperHandle(..), call, readMsg, sendMsg, hGetExactly
    , writeLinkVerified, readLinkContent
    , hashBytes, hashFile, removeFileSafe, removeLinkSafe, getIgnoreRemote, setMtimeOnly
    , writeRepoFile
    , copyFileStream, copyExactly, copyExactlyHash, discardExactly, padZeros
    , openTargetTemp, commitReceived, removeQuietly, renameFileVerified
    )
import qualified Msg
import Arg
    ( Root(..)
    , die
    , ensureRoot, formatOwnPath, requireRoot, rootLabel
    )

-- ============================================================================
-- 统一入口
-- ============================================================================

-- | 两个同步地址从哪来 —— 决定第 1 步（sync prepare）做什么
--
--   * 'RootsGiven'   —— 命令行写明了两个地址（hsbisync sync <profile> <r1> <r2>）：
--     缺目录就创建，并把对端地址写进双方的 repo，供以后免参同步；
--   * 'RootsFromRepo' —— 只给了 profile（地址来自本仓库的 repo 文件）：
--     不建、不写，只要求两端目录都真实存在。
data RootSource = RootsGiven | RootsFromRepo
    deriving (Eq, Show)


-- | 一次运行的命令行开关（由入口解析后显式传入）。
--
--   以前这三个值放在全局 IORef 里（@unsafePerformIO@），导致
--   @askYesNo :: String -> IO Bool@ 这类签名不诚实：看上去只依赖 prompt，
--   实际行为还取决于隐式全局状态，无法单独测试。
--   现在全部经参数传递，数据流一目了然。
data Opts = Opts
    { optJail        :: [String]   -- ^ @--jail <root>@：该端确保有链接表
    , optUnjail      :: [String]   -- ^ @--unjail <root>@：该端删掉链接表
    , optDryRun      :: Bool       -- ^ @--dryrun@：只展示到确认前，不执行
    }

-- | 默认：什么都不指定（正常确认、不动链接表）
defaultOpts :: Opts
defaultOpts = Opts [] [] False

-- | 按 @--jail@ / @--unjail@ 对指定端**只动 link_table.json**：
--   @--jail@ 确保它存在（空表；已存在则不动），@--unjail@ 确保它不存在（没有则不动）。
--
--   两者都不搬链接、不做任何转换；
--   也不在当前列表里的端完全不动（不保证表存在与否）。
--   之后链接阶段会自动按“表在不在”选择口径。
applyRepoModes :: Opts -> String -> Root -> Root -> IO ()
applyRepoModes opts profile r1 r2 = do
    let jspecs = optJail opts
        uspecs = optUnjail opts
    let names = map rootText [r1, r2]
    case [ s | s <- jspecs ++ uspecs, s `notElem` names ] of
        (bad:_) -> die ("--jail/--unjail must name one of the two roots; got: " ++ bad)
        []      -> return ()
    case [ s | s <- jspecs, s `elem` uspecs ] of
        (bad:_) -> die ("--jail and --unjail name the same root: " ++ bad)
        []      -> return ()
    mapM_ (applyOne jspecs uspecs) [r1, r2]
  where
    applyOne jspecs uspecs (Local root)
        | root `elem` jspecs = do
            ok <- LinkTable.exists root
            unless ok $ do
                -- 空表 + 磁盘上还有真链接 = 这些链接在链接阶段"消失"，会向
                -- 对端传播删除。先让用户在该端跑 jail 子命令，把链接搬进表。
                ign <- readIgnore root
                old <- scanAllRealLinks root ign
                if not (null old)
                    then die $ unlines
                        [ "--jail: " ++ root ++ " still has " ++ show (length old)
                            ++ " real symlink(s); an empty table would delete them on the peer"
                        , "  convert it by hand first: remove those links on that end"
                        ]
                    else do
                        createDirectoryIfMissing True (root </> ".bisync")
                        LinkTable.save root LinkTable.isEmptyTable
                        putStrLn ("  jail: created " ++ LinkTable.tablePath root)
        -- 只删文件（不还原链接）：本来就没有就什么都不做
        | root `elem` uspecs = do
            removed <- LinkTable.remove root
            when removed $ putStrLn ("  unjail: removed " ++ LinkTable.tablePath root)
        | otherwise = return ()
    applyOne jspecs uspecs (Remote host p)
        | (host ++ ":" ++ p) `elem` jspecs =
            -- 远端也自动建空表（走 helper 的 jail 命令，同样有“还有真链接就拒绝”的护栏）
            bracket (spawnHelper host p profile) destroyHelper $ \hh -> do
                r <- call hh (Msg.cmd "jail" [])
                case r of
                    Left e -> die ("--jail: " ++ host ++ ":" ++ p ++ ": " ++ e)
                    Right resp
                        | (Msg.field "created" resp >>= Msg.asBool) == Just True ->
                            putStrLn $ "  jail: created " ++ host ++ ":" ++ p
                                       ++ "/.bisync/link_table.json"
                        | otherwise -> return ()
        | (host ++ ":" ++ p) `elem` uspecs =
            bracket (spawnHelper host p profile) destroyHelper $ \hh -> do
                r <- call hh (Msg.cmd "unjail" [])
                case r of
                    Left e -> die ("--unjail: " ++ host ++ ":" ++ p ++ ": " ++ e)
                    Right resp
                        | (Msg.field "removed" resp >>= Msg.asBool) == Just True ->
                            putStrLn $ "  unjail: removed " ++ host ++ ":" ++ p
                                       ++ "/.bisync/link_table.json"
                        | otherwise -> return ()
        | otherwise = return ()
    rootText (Local p)    = p
    rootText (Remote h p) = h ++ ":" ++ p

-- ============================================================================
-- 本地端的链接操作（按“本端是不是 jail 型仓库”分支）
-- ============================================================================

-- | 读链接的“内容”：普通仓库读真实链接；链接表模式查表
lclLinkContent :: FilePath -> FilePath -> IO BS.ByteString
lclLinkContent root relPath = do
    mtbl <- linkTableOf root
    case mtbl of
        Nothing -> readLinkContent (root </> relPath)
        Just tbl -> case Map.lookup relPath tbl of
            Nothing -> ioError (userError ("link table: no entry for " ++ relPath))
            Just e  -> return (T.encodeUtf8 (T.pack (LinkTable.entryTarget e)))

-- | 写入链接：普通仓库建真链接；链接表模式只写表（磁盘上不出现链接）
lclLinkWrite :: FilePath -> FilePath -> BS.ByteString -> Int -> Integer -> String
             -> IO (Either String ())
lclLinkWrite root relPath content md mt expected = do
    mtbl <- linkTableOf root
    case mtbl of
        -- 同步路径：**不允许**用链接替换真实目录（拒绝并报错，绝不默默删数据）
        Nothing -> writeLinkVerified root (root </> relPath) content md mt expected
        Just tbl
            | hashBytes content /= expected ->
                return (Left "verification failed before commit; target untouched")
            | otherwise -> do
                LinkTable.save root
                    (LinkTable.putEntry relPath
                        (LinkTable.Entry (targetText content)
                                         (fromIntegral (BS.length content)) mt) tbl)
                return (Right ())

-- | 删除链接：普通仓库 unlink；链接表模式删条目（目录/文件不动）
lclLinkRemove :: FilePath -> FilePath -> IO Bool
lclLinkRemove root relPath = do
    mtbl <- linkTableOf root
    case mtbl of
        Nothing -> removeLinkSafe (root </> relPath)
        Just tbl -> do
            let (tbl', had) = LinkTable.delEntry relPath tbl
            when had $ LinkTable.save root tbl'
            return had

-- | 指向字符串的字节 → String
targetText :: BS.ByteString -> String
targetText = T.unpack . T.decodeUtf8With TEE.lenientDecode

-- | 同步主流程：标题之后一共 **6 步**
--
--   0. （不编号）先明确两端地址与 profile
--   1. sync prepare：确保同步需要的东西 + 与远端握手 + 写 repo（合成一步，见下）
--   2. 同步 ignore 规则（无条件先对齐，之后 ignore 不再参与文件同步）
--   3. 同步软链接结构（**闸门**：这一步没达成一致，4~6 步整体跳过）
--   4. 读两端状态
--   5. 计算同步动作（diff + 冲突消解 + 额外内容校验）
--   6. 列动作、确认、执行（真正的传输与记录）
--
--   第 1 步内部顺序固定为 **目录 → 握手 → repo**，三者是真依赖：
--   * 握手 = "按远端同步根把一个 helper ssh 起来"，所以根得先就位；
--   * 写远端 repo 又要用握手拿到的 helper 绝对路径。
--   可见"确保同步需要的东西"与"握手"本就是同一件事的两半：以前把握手单列成
--   第 1 步、把目录放第 2 步，等于要求"先握手、后建目录"，依赖是反的。
--
--   走到第 2 步时保证：两个同步目录一定存在（第 1 步要么建了、要么查了）。
runSync :: Opts -> RootSource -> String -> Root -> Root -> IO ()
runSync opts srcKind profile root1 root2 = do
    let (mHost1, path1) = case root1 of Local p -> (Nothing, p); Remote h p -> (Just h, p)
        (mHost2, path2) = case root2 of Local p -> (Nothing, p); Remote h p -> (Just h, p)
        mTag = Just profile

    -- 阶段 0：先明确两端地址（本地端就是一个路径，没有 local: 这种写法）
    putStrLn $ "\n  root1 = " ++ rootLabel root1
    putStrLn $ "  root2 = " ++ rootLabel root2
    putStrLn $ "  profile: " ++ profile

    -- 阶段 1：sync prepare —— **目录 → 握手 → repo**（依赖原因见函数注释）
    --
    --   目录：写明地址 → 缺目录就建（只建一层，见 'ensureRoot'）；
    --         只给 profile → 只查两端目录存在，不建不写（缺了就是错误退出）。
    --   握手：问出远端 helper 的真实路径并记进缓存，此后所有远端调用都复用它。
    --   repo：只有写明地址的模式才写（免参同步时 repo 是权威输入，不碰）。
    --
    --   输出（用户 2026-09-23 定）：**按 root1 / root2 side 分组**，每组只列真的发生了
    --   的动作（@create … [create OK]@ / @repo = … [write OK]@），ssh 端另报
    --   @helper@ / @home@；所以这三件事都先静默做完、把结果收集起来，
    --   最后交给 'showPrepare' 一次打印。
    putStrLn "\n[1/6] Sync prepare ..."
    (created1, created2) <- case srcKind of
        RootsGiven -> do
            c1 <- ensureRoot root1
            c2 <- ensureRoot root2
            return (c1, c2)
        RootsFromRepo -> do
            requireRoot root1
            requireRoot root2
            return (False, False)
    -- --jail <root>：决定本次哪端是 jail（存在即模式；不带开关的本地端默认普通）
    --   放在目录检查之后：否则 createDirectoryIfMissing True 会顺手把缺失的同步根
    --   建出来，绕过"只建一层"与"免参模式只查不建"的约定。
    applyRepoModes opts profile root1 root2
    prepareRemotes profile [root1, root2]
    handshakes <- handshakeInfo [root1, root2]
    repos <- case srcKind of
        RootsGiven    -> persistRepo profile root1 root2
        RootsFromRepo -> return (Nothing, Nothing)
    showPrepare root1 root2 (created1, created2) handshakes repos

    -- 阶段 2：无条件先同步当前 profile 的 ignore 文件（较新一端覆盖较旧一端）。
    -- 两端 ignore 必须先一致，之后各自扫描文件集合才不会出现偏差。
    -- 此阶段之后 ignore 文件不再参与文件同步。
    -- 输出：只在**真的复制了**才多一行；两端都没有 / 两边本来就一样 → 除了标题不说别的。
    putStrLn "\n[2/6] Syncing ignore rules ..."
    syncIgnoreFiles mHost1 path1 mHost2 path2

    -- 阶段 3：同步软链接（先让两端的链接结构完全一致）。
    -- 输出：只有真有动作（要用户确认）时才列清单 + 提问；结构调整一致时静默。
    --
    -- 返回 False = 链接结构**没**谈成（还有未消解的冲突、有动作没落地，或用户在确认处拒绝）
    -- → **不进文件阶段**。理由：文件阶段的比较键只有"相对路径 + (size,mtime)"，
    -- 它默认两端同一路径指同一个对象；链接没对齐时这个前提不成立，比较结果没有意义。
    -- （文件阶段会展开第 1 层的链接；结构未定时同步文件可能落到用户还没决定的那一边，
    --   所以闸门保留。）
    linksAgreed <- syncLinkPhase opts profile mTag mHost1 path1 mHost2 path2
    if linksAgreed
        then do
            syncFilePhases opts profile mTag mHost1 path1 mHost2 path2
            putStrLn (if optDryRun opts then "\nDry run complete." else "\nSync complete.")
        else
            putStrLn (if optDryRun opts
                         then "\nDry run complete."
                         else "\nSymlinks not in sync; stopping before the file phase.")

-- | 第 4~6 步：读状态 → 计算动作 → 执行。
--
--   **前提：两端链接结构已一致**（由 'syncLinkPhase' 把关）。链接没对齐时这里的
--   一切比较都失去依据 —— 见 'runSync' 阶段 3 的注释。
syncFilePhases
    :: Opts -> String -> Maybe String -> Maybe String -> FilePath -> Maybe String -> FilePath -> IO ()
syncFilePhases opts profile mTag mHost1 path1 mHost2 path2 = do
    -- 阶段 4：并行读取两端状态（各自按已统一的 ignore 过滤）
    --
    --   悬空链接不做特殊处理：它本来就归链接阶段管，文件阶段看不到它；
    --   diff 该得到 Deleted 就得到 Deleted（删除动作本身有确认关卡）。
    --   输出（用户 2026-09-22）：不统计条数 —— 想看变化看第 5 步的初步统计，
    --   这一步只留阶段标题。
    putStrLn "\n[4/6] Reading states ..."
    ((_label1, (last1, cur1), rmdir1, _, links1, roots1), (_label2, (last2, cur2), rmdir2, _, links2, roots2)) <-
        concurrently (readSideK SKFile mTag mHost1 path1) (readSideK SKFile mTag mHost2 path2)

    -- 第 4 步的收尾：扫描本来就要进入/查看/离开每一个目录，空判定是顺带得出的，
    -- 所以"清理空目录"就发生在这里（只用 rmdir，绝不递归删）。
    -- 两端各清各的：空不空只有本端盘上的真相说了算。
    showRmdirResults "root1" rmdir1
    showRmdirResults "root2" rmdir2

    -- 名字索引：名字 → 当前状态。后面（内容校验）只做 O(log n) 查询，
    -- 不再逐条线性重找（那是 O(n²)）。惰性：不会走到的路径就不会建索引。
    let idx1 = indexStates cur1
        idx2 = indexStates cur2
        keys1 = Map.keys idx1
        keys2 = Map.keys idx2
        linkSet1 = Set.fromList links1
        linkSet2 = Set.fromList links2
        hasUnder keys p = any (\n -> n == p || B8.isPrefixOf (p <> B8.singleton '/') n) keys
        -- 同一路径，一端是深层链接、另一端不是（真实目录/文件）：
        -- 结构已经不一致，不能把链接传给已有目录，也不该把链接内容当删除。
        linkClashes = [ p | p <- Set.toList (linkSet1 `Set.union` linkSet2)
                          , let in1 = Set.member p linkSet1
                                in2 = Set.member p linkSet2
                          , in1 /= in2
                          , hasUnder (if in1 then keys2 else keys1) p ]
        isLinkClash n = any (\p -> n == p || B8.isPrefixOf (p <> B8.singleton '/') n) linkClashes
        withoutClashes = filter (not . isLinkClash . filename)

        -- 结构型冲突在摘要里的两侧标签：链接端带 "(link)"，另一端按文件/目录给出
        -- 状态。目录本身不是条目（cur 索引里没有 p），所以看基线里有没有该路径下
        -- 的内容来区分 new / unchanged。
        lastIdx1 = indexStates last1
        lastIdx2 = indexStates last2
        clashLabel p lastIdx curIdx isLink =
            let tag = case Map.lookup p curIdx of
                        Just c  -> case Map.lookup p lastIdx of
                            Nothing -> "new"
                            Just l | sameFile l c -> "unchanged"
                                   | otherwise -> "updated"
                        Nothing -> if hasUnder (Map.keys lastIdx) p then "unchanged" else "new"
            in if isLink then tag ++ "(link)" else tag
        typeConflictRows = [ (nameToPath p, clashLabel p lastIdx1 idx1 (Set.member p linkSet1)
                                                         , clashLabel p lastIdx2 idx2 (Set.member p linkSet2))
                           | p <- linkClashes ]

    -- 阶段 5：计算最终动作（diff + 形式冲突消解 + 额外内容校验）。
    -- 只处理两端扫描出的普通文件；ignore 文件已在阶段 2、软链接已在阶段 3 处理。
    putStrLn "\n[5/6] Computing sync actions ..."
    -- 结构型冲突不传不删，但也不在这里单独提示：它们和普通冲突一起
    -- 列在第 6 步的 Conflicts 组（用户 2026-12-13 定）。
    -- 计算 + 消解形式冲突（同 size 同整数秒 mtime 的一对直接判作已同步）
    let (stats1, pairs1, stats2, pairs2) =
            sync (withoutClashes last1, withoutClashes last2)
                 (withoutClashes cur1, withoutClashes cur2)
        (_, pairs1', pairs2') = resolveConflicts pairs1 pairs2

    -- 初步统计：两端各自相对自己基线的状态变化（冲突消解 / 内容校验之前），
    -- 一端一行、四种都列（含 0；'None' = 该侧从未有过，不计）。
    showStats "root1" stats1
    showStats "root2" stats2

    -- 初步结果：两端动作合并、按种类计数（同样是**内容校验之前**的口径）。
    -- **恒定打印**（用户 2026-09-22）：就算五种全是 0，这一行也要在。
    showActionResult Nothing pairs1' pairs2'

    let hasWork = any (isJust . snd) pairs1' || any (isJust . snd) pairs2'
                    -- 只有结构型冲突时也要进第 6 步：它们要出现在 Conflicts 组里。
                    || not (null typeConflictRows)
    if not hasWork
        then putStrLn "\nNothing to do."
        else withHelpers mHost1 path1 mHost2 path2 profile $ \side1 side2 -> do
                -- 额外内容校验：冲突的、或要传输的，只要两端 size 相同就静默核对内容；
                -- 一致的“只更新属性并记录”，不一致的维持原判（见 'verifySameSizeCandidates'）。
                -- 深层链接（穿透后遇到的链接）跳过内容校验与 rename 检测：
                -- 它们的“内容”是指向字符串，不能用 hashFile（会读到目标文件）。
                let links1Set = Set.fromList links1
                    links2Set = Set.fromList links2
                    linkSetAll = links1Set `Set.union` links2Set
                (pairs1'', pairs2'', _ranContent) <- verifySameSizeCandidates idx1 idx2 side1 side2 linkSetAll pairs1' pairs2'

                -- 重命名检测：放在内容校验之后 —— 上一步已经消掉了“内容其实相同”
                -- 的假传输；这里再对“本端要删的旧名 vs 要收的新名”做同样的
                -- BLAKE3 比较，命中就只改名、不搬字节。无状态，不碰基线。
                -- 只输出命中个数（不列文件名）。
                (renames1, pairs1''', ran1) <- detectRenames side1 side2 roots1 linkSetAll pairs1''
                (renames2, pairs2''', ran2) <- detectRenames side2 side1 roots2 linkSetAll pairs2''
                let ranRename = ran1 || ran2
                    nRenames  = length renames1 + length renames2
                putStrLn "\n  Extra rename check ..."
                if ranRename
                    then putStrLn $ "  MV: " ++ show nRenames
                    else putStrLn "  MV: not needed"
                hFlush stdout
                -- 检查完之后再打一次最终动作统计（含 MV，0 也列），
                -- 然后停一下等任意键，再进入 [6/6] 的展示与执行；--dryrun 不分段。
                putStrLn ""
                showActionResult (Just nRenames) pairs1''' pairs2'''
                when (not (optDryRun opts)) pauseForReview

                -- 阶段 6：列出最终动作、确认、执行（真正的传输与记录）
                putStrLn "\n[6/6] Sync and record files ..."
                let mvs = [ (nameToPath (rpOld p), nameToPath (rpNew p))
                          | p <- renames1 ++ renames2 ]
                showSummary (not (optDryRun opts)) mvs pairs1''' pairs2''' typeConflictRows

                if optDryRun opts
                    then putStrLn "\nDry run: stopping before execution."
                    else do
                        -- 只剩冲突时没有任何要执行的东西（'execute' 对冲突本就是空操作）
                        -- → 不用确认，直接跑到底退出（用户 2026-09-23 定）。
                        yes <- if hasApplicableAction pairs1''' pairs2'''
                                  || not (null renames1) || not (null renames2)
                                   then askProceed "Proceed? [y/N] "
                                   else return True
                        if not yes
                            then putStrLn "Aborted."
                            else do
                                -- 文件阶段不设闸门（它就是最后一步）：执行失败会在上面自己报出来。
                                _ <- execute SKFile mTag side1 side2 pairs1''' renames1
                                             (Set.fromList links1) (Set.fromList links2)
                                _ <- execute SKFile mTag side2 side1 pairs2''' renames2
                                             (Set.fromList links2) (Set.fromList links1)
                                return ()


-- ============================================================================
-- 校验钩子：文件比较阶段，冲突 / 要传输 + 两端 size 相同 → 立刻核对内容
-- ============================================================================



-- | 文件比较阶段的钩子：把"有冲突的"和"要传输的"文件里**两端 size 相同**的拿出来，
--   安静地逐个校对两端内容（BLAKE3），然后把**确实一致**的按来时路分类列出：
--
--     Extra content check ...
--     Not real conflict:      <- 本来报冲突，实际内容一致（属性已静默对齐、只记 added）
--     - x.txt
--     No need transfer:       <- 本来要传输，实际内容一致（同上）
--     - y.txt
--
--   * **一致**（列表里的那些）——不传输：把**较旧那端**的 mtime 对齐到较新那端
--     （本地 'setMtimeOnly' / 远端 SETTIME），然后把两端都记成 added（'RecordAdd'），
--     它们会出现在下文的"已同步（纯纪录）"一段里。
--     对齐 + 记录之后，两端真实文件的 (size, mtime) 与各自的基线都一致，
--     下一次运行两边都是 Unchanged，这件事彻底消失。
--   * **不一致**（读不到也一样）——原样保留、**完全不提**：该传的照旧传、
--     该报的冲突照旧报，只在下文对应段落里出现。
--
--   为什么要做：mtime 不同但内容相同的文件（git checkout、cp 未保留时间戳、换机器
--   重建…）在纯 (size,mtime) 判定下会被当成"要传"甚至"冲突"，白跑一趟、白问一次。
--   只比 size 相同的对；size 不同必然不同内容，不浪费时间读字节。
--
--   只在**文件阶段**做；链接阶段的"内容"是指向字符串，另有判定。
--   调用点在展示摘要与确认之前，所以用户看到的是已经校完的最终结果。
verifySameSizeCandidates
    :: Map.Map BS.ByteString FileState             -- ^ root1 当前状态索引（'indexStates'）
    -> Map.Map BS.ByteString FileState             -- ^ root2 当前状态索引
    -> Side -> Side
    -> Set.Set BS.ByteString                      -- ^ 深层链接（文件阶段记录为条目的链接）
    -> [(FileChange, Maybe SyncAction)]          -- ^ pairs1
    -> [(FileChange, Maybe SyncAction)]          -- ^ pairs2
    -> IO ([(FileChange, Maybe SyncAction)], [(FileChange, Maybe SyncAction)], Bool)
verifySameSizeCandidates idx1 idx2 side1 side2 linkSet pairs1 pairs2 = do
    -- 两端合并只看一次：旧写法把 @pairs1 ++ pairs2@ 在下面拼了三遍，
    -- 每次都要把 400 万条的 spine 重走一遍。
    let allPairs = pairs1 ++ pairs2
        names = dedup $ [ filename fs | (Added fs _ _, Just Receive)      <- allPairs ]
                    ++ [ filename fs | (Conflict fs _ _, Just Unsolvable) <- allPairs ]
        conflictNames = Set.fromList [ filename fs | (Conflict fs _ _, _) <- allPairs ]
        sameSize n = case (Map.lookup n idx1, Map.lookup n idx2) of
            (Just a, Just b) -> size a == size b
            _                -> False
        -- 深层链接的“内容”是指向字符串，不是目标文件；不能用 hashFile 比。
        sized = [ (n, if Set.member n conflictNames then CandConflict else CandTransfer)
                | n <- names, sameSize n, not (Set.member n linkSet) ]
    if null sized
        then return (pairs1, pairs2, False)
        else do
            -- 额外内容校验：两端 size 相同的逐个安静校对（一致的同时把属性对齐），
            -- 再把**确实一致**的按来时路分类列出——它们既不是真冲突、也不需要传输。
            --
            -- 哈希**批量取**：本地逐个读；远端一次 hashmany 请求（N 次往返 → 1 次）。
            putStrLn "\n  Extra content check ..."
            hFlush stdout
            let sizedPaths = map (nameToPath . fst) sized
            hs1 <- hashSideContents side1 sizedPaths
            hs2 <- hashSideContents side2 sizedPaths
            ensureHashes "content check" sizedPaths hs1
            ensureHashes "content check" sizedPaths hs2
            confirmed <- filterM (\(n, _) -> identicalAndAlign idx1 idx2 side1 side2 hs1 hs2 n) sized
            let sameNames = map fst confirmed    -- 名字（ByteString），用于标记与集合
            showGroupFor (map nameToPath sameNames) [ (nameToPath n, k) | (n, k) <- confirmed ]
            if null sameNames
                then return (pairs1, pairs2, True)
                else do
                    -- 冲突在两侧各有一条；转换后只让其中一侧发起记录即可
                    -- （'execute' 的 RecordAdd 同时记两端，两边都转会在 added 里留重复行）
                    let sameSet     = Set.fromList sameNames
                        conflicts1S = Set.fromList [ filename fs | (Conflict fs _ _, _) <- pairs1 ]
                        pairs1'' = map (markRecordAdd sameSet) pairs1
                        pairs2'' = [ p | p@(fc, _) <- map (markRecordAdd sameSet) pairs2
                                       , not (Set.member (changeName fc) sameSet
                                              && Set.member (changeName fc) conflicts1S) ]
                    return (pairs1'', pairs2'', True)



-- | 核对一对文件：内容相同 → 把**较旧那端** mtime 对齐到较新那端并返回 True；
--   内容不同 / 读不到 → 维持原样返回 False。两种都不打印（结果只在摘要里体现）。
--
--   哈希由调用方批量取好（'hashSideContents'），这里只查表，不再逐对发请求。
identicalAndAlign :: Map.Map BS.ByteString FileState -> Map.Map BS.ByteString FileState
                  -> Side -> Side
                  -> Map.Map FilePath String -> Map.Map FilePath String
                  -> BS.ByteString -> IO Bool
identicalAndAlign idx1 idx2 side1 side2 hs1 hs2 name =
    case (Map.lookup name idx1, Map.lookup name idx2) of
        (Just fs1, Just fs2) -> do
            let p = nameToPath name
            case (Map.lookup p hs1, Map.lookup p hs2) of
                (Just h1, Just h2)
                    | h1 == h2 -> do
                        let t1    = posixSecs (mtime fs1)
                            t2    = posixSecs (mtime fs2)
                            newer = max t1 t2
                        when (t1 /= t2) $
                            setMtimeOnlySide (if t1 < t2 then side1 else side2) p newer
                        return True
                _ -> return False
        _ -> return False

-- | 把"实质相同"的一对改成"已同步、只需记录"（'execute' 会同时记两端）
markRecordAdd :: Set.Set BS.ByteString -> (FileChange, Maybe SyncAction) -> (FileChange, Maybe SyncAction)
markRecordAdd names (Conflict fs d1 d2, _)
    | Set.member (filename fs) names = (Noop fs d1 d2, Just RecordAdd)
markRecordAdd names (Added fs d1 d2, _)
    | Set.member (filename fs) names = (Noop fs d1 d2, Just RecordAdd)
markRecordAdd _ other = other

-- ============================================================================
-- 重命名检测：本端“要删的旧文件”与“要收的新文件”内容相同时，改名代替传输
-- ============================================================================

-- | 一次 rename：本端已有 @rpOld@，内容与对端 @rpNew@ 相同，于是改名为 @rpNew@。
data RenamePlan = RenamePlan
    { rpOld   :: !BS.ByteString  -- ^ 本端旧名（将消失）
    , rpNew   :: !BS.ByteString  -- ^ 本端新名（将出现）
    , rpMode  :: !Int            -- ^ 新名的 mode（取自对端）
    , rpMtime :: !Integer        -- ^ 新名的 mtime（取自对端，epoch 秒）
    }

-- | 在本端的动作列表里配对“删除”与“接收”：size 相同、内容哈希相同，
--   则它们只是同一个文件改了名。
--
--   为什么放在内容校验之后：校验已经把“两端 size 相同但内容其实一致”的
--   假冲突/假传输消掉了；剩下的 Receive 才是真正要搬的字节。这里再对
--   “要删的旧名 vs 要收的新名”做同样的 BLAKE3 比较，命中就只改名。
--   哈希只算在 size 有交集的候选上（size 不同必然不同内容）。
--   无状态：不读也不写任何基线字段，每轮现算；不涉及 inode。
detectRenames
    :: Side -> Side                                  -- ^ self（动作执行端）、other
    -> [BS.ByteString]                               -- ^ 第一层目录链接（rename 边界）
    -> Set.Set BS.ByteString                         -- ^ 深层链接（不参与 rename 配对）
    -> [(FileChange, Maybe SyncAction)]
    -> IO ([RenamePlan], [(FileChange, Maybe SyncAction)], Bool)
detectRenames self other roots linkSet pairs
    | null dels || null adds   = return ([], pairs, False)
    | otherwise = do
        let delBySize = Map.fromListWith (++) [ (size fs, [(n, fs)]) | (n, fs) <- dels ]
            addBySize = Map.fromListWith (++) [ (size fs, [(n, fs)]) | (n, fs) <- adds ]
            common = Set.toList (Map.keysSet delBySize `Set.intersection` Map.keysSet addBySize)
        if null common
            then return ([], pairs, False)
            else do
                -- 不在这里输出：调用方汇总两侧的命中个数（并把段落停一下）。
                -- 哈希批量取：本地逐个读，远端一次 hashmany（N 次往返 → 1 次）。
                let ds' = [ (n, fs) | sz <- common, (n, fs) <- Map.findWithDefault [] sz delBySize ]
                    as' = [ (n, fs) | sz <- common, (n, fs) <- Map.findWithDefault [] sz addBySize ]
                dh <- hashSideContents self  (map (nameToPath . fst) ds')
                ah <- hashSideContents other (map (nameToPath . fst) as')
                ensureHashes "rename check" (map (nameToPath . fst) ds') dh
                ensureHashes "rename check" (map (nameToPath . fst) as') ah
                let plans = concat [ matchSize delBySize addBySize sz dh ah | sz <- common ]
                if null plans
                    then return ([], pairs, True)
                    else do
                        let usedOld = Set.fromList (map rpOld plans)
                            usedNew = Set.fromList (map rpNew plans)
                            keep entry = case entry of
                                (Del fs _ _, Just Remove)    -> not (filename fs `Set.member` usedOld)
                                (Added fs _ _, Just Receive) -> not (filename fs `Set.member` usedNew)
                                _                            -> True
                        return (plans, filter keep pairs, True)
  where
    -- 路径属于哪个“顶层链接”。Nothing = 不经过链接的真实路径。
    -- rename 只在同一归属内配对：链接里的改名不会跨到真实目录，反之亦然。
    linkOf name = listToMaybe
        [ r | r <- roots, (r <> B8.singleton '/') `BS.isPrefixOf` name ]

    dels = [ (filename fs, fs) | (Del fs _ _, Just Remove) <- pairs
                               , not (Set.member (filename fs) linkSet) ]
    adds = [ (filename fs, fs) | (Added fs _ _, Just Receive) <- pairs
                               , not (Set.member (filename fs) linkSet) ]

    -- 同一 size、同一链接归属的候选：用批量取到的哈希按 (size, 哈希) 配对；
    -- 一个哈希值只消费一个接收条目（同内容多个新名时，其余走正常传输）。
    matchSize delBySize addBySize sz dh ah =
        let ds = Map.findWithDefault [] sz delBySize
            as = Map.findWithDefault [] sz addBySize
            addMap = Map.fromListWith (++)
                [ ((h, linkOf n), [(n, fs)]) | (n, fs) <- as
                                             , Just h <- [Map.lookup (nameToPath n) ah] ]
            delHashes = [ (n, fs, Map.lookup (nameToPath n) dh) | (n, fs) <- ds ]
        in go delHashes addMap []

    -- 两个路径是否互相包含（一个是另一个的祖先）。这种配对无法用一次 rename
    -- 完成，不论内容是否相同：
    --   * 新名在旧名之下（@X@ -> @X/legacy.json@）：新名的父目录链末尾就是
    --     旧名自己，旧名是文件时它不能同时当目录 → createDirectory 撞 EEXIST；
    --   * 旧名在新名之下：rename 的目标父链里包含旧名自身，同理失败。
    -- 实测就是一端把 @subagents.v1.json@（文件）改成了同名目录，另一端还是文件。
    -- 这类组合不配对，回退成正常的 DEL + ADD。
    nested a b =
        (a <> B8.singleton '/') `B8.isPrefixOf` b ||
        (b <> B8.singleton '/') `B8.isPrefixOf` a

    go [] _ acc = acc
    go ((n, _fs, mh) : rest) addMap acc = case mh of
        Nothing -> go rest addMap acc
        Just h ->
            let key = (h, linkOf n)
            in case Map.lookup key addMap of
                Just cands ->
                    -- 取第一个不构成包含关系的候选；都冲突就这轮不配对。
                    case break (\(an, _) -> not (nested n an)) cands of
                        (_, []) -> go rest addMap acc
                        (before, (an, afs) : after) ->
                            let remaining = before ++ after
                                addMap' = if null remaining then Map.delete key addMap
                                                           else Map.insert key remaining addMap
                            in go rest addMap'
                                  (RenamePlan n an (mode afs) (posixSecs (mtime afs)) : acc)
                _ -> go rest addMap acc

-- | 在本端执行一次改名，成功后把两端基线都记上：旧名删除、新名新增。
renameEnd :: SyncKind -> Side -> Side -> Maybe String -> RenamePlan -> IO Bool
renameEnd kind self other mTag p = do
    let from = nameToPath (rpOld p)
        to   = nameToPath (rpNew p)
    putStrLn $ "  " ++ kindRenameVerb kind ++ " " ++ from ++ " -> " ++ to
    r <- renameSide self from to (rpMode p) (rpMtime p)
    case r of
        -- 改名失败也是一种“停在出错位置”：pairs 已剔除，继续下去
        -- 这个文件既不会改名也不会传，不如直接中止。
        Left e -> fatal ("rename " ++ from ++ " -> " ++ to ++ " failed: " ++ e)
        Right () -> do
            appendEnd kind self  mTag RecDelete (nameToPath (rpOld p)) False
            appendEnd kind other mTag RecDelete (nameToPath (rpOld p)) False
            appendEnd kind self  mTag RecAdd    (nameToPath (rpNew p)) False
            appendEnd kind other mTag RecAdd    (nameToPath (rpNew p)) False
            return True

-- | 本端改名：本地直接 rename；远端发 @move@（内容不经过网络）。
renameSide :: Side -> FilePath -> FilePath -> Int -> Integer -> IO (Either String ())
renameSide (Lcl root) from to md mt =
    renameFileVerified (root </> from) (root </> to) md mt
renameSide (Rmt hh) from to md mt = do
    r <- call hh (Msg.cmd "move" [ ("from",  Msg.str from)
                                  , ("to",    Msg.str to)
                                  , ("mode",  Msg.int (fromIntegral md))
                                  , ("mtime", Msg.int mt) ])
    return (either Left (const (Right ())) r)

-- | 批量取某一端一批文件的内容 BLAKE3。
--
--   本地逐个读（没有往返）；远端一次 @hashmany@ 请求 —— 把 N 次往返压成 1 次。
--   读不到的路径不在结果里，调用方按“拿不到哈希”处理。
hashSideContents :: Side -> [FilePath] -> IO (Map.Map FilePath String)
hashSideContents (Lcl root) paths =
    Map.fromList <$> forM paths (\p -> do
        r <- try (hashFile (root </> p)) :: IO (Either IOException String)
        case r of
            Left e  -> fatal ("cannot hash " ++ (root </> p) ++ ": " ++ show e)
            Right h -> return (p, h))

hashSideContents (Rmt hh) paths = do
    res <- call hh (Msg.cmd "hashmany" [ ("kind",  kindName FileKind)
                                        , ("paths", Msg.arr (map Msg.str paths)) ])
    case res of
        Left e  -> fatal ("remote hashmany failed: " ++ e)
        Right v -> do
            let m = Map.fromList (Msg.fieldStrPairs "hashes" v)
            case [ p | p <- paths, Map.notMember p m ] of
                []    -> return m
                (p:_) -> fatal ("remote hashmany: no hash for " ++ p)

-- | 哈希必须覆盖所有候选：缺一个就中止。
--   哈希是自包含的（本地读 / 远端读），缺哈希说明状态已经变了，
--   继续下去会把“内容未知”当“内容不同”，退化成删除 + 传输。
ensureHashes :: String -> [FilePath] -> Map.Map FilePath String -> IO ()
ensureHashes what paths m =
    case [ p | p <- paths, Map.notMember p m ] of
        []    -> return ()
        (p:_) -> fatal (what ++ ": no hash for " ++ p)

-- | 把某一端文件的 mtime 对齐到给定秒数（失败只告警：不影响后续传输/记录）
setMtimeOnlySide :: Side -> FilePath -> Integer -> IO ()
setMtimeOnlySide (Lcl root) relPath t = setMtimeOnly (root </> relPath) t
setMtimeOnlySide (Rmt hh) relPath t = do
    res <- call hh (Msg.cmd "settime" [ ("path",  Msg.str relPath)
                                      , ("mtime", Msg.int t) ])
    case res of
        Left err -> putStrLn $ "  WARNING: settime failed for " ++ relPath ++ ": " ++ err
        Right _  -> return ()

-- ============================================================================
-- 链接同步阶段
-- ============================================================================

-- | 同步两端软链接的结构。
--
--   链接被当作"内容 = 指向字符串"的文件：
--   * size = st_size = 指向字符串长度，mtime = 链接自身 mtime
--     → 判定与消解直接复用文件阶段那一整套（'sameFile' / 'classifyOne' / 'resolveConflicts'）；
--   * 指向字符串作为"内容"走同一套 SEND/RECV/哈希校验/先校验后落地；
--   * 自己一套 state 文件（@link_state@ / @link_added@ / @link_deleted@，行格式相同）。
--
--   先做这一步的目的是：之后文件阶段只按"路径"读写（对链接完全透明）。
--
--   输出（用户 2026-09-22 定）：**只说动作** —— 没有任何动作时除了阶段标题一个字不输出；
--   有动作才由 'showSummary' 列出并问一次确认（不需要像文件阶段那样统计前后条数）。
--
--   返回值 = **链接结构是否已达成一致**（决定 'runSync' 要不要继续文件阶段）：
--   * 本来就一致（没有任何动作）→ 'True'
--   * 只剩冲突（没有能执行的动作）→ 'False'（不提问、不起 helper，列完清单就结束）
--   * 用户拒绝执行 → 'False'
--   * 有动作没落地（删除失败 / 链接没建上）→ 'False'
--   * 执行完仍有未消解冲突 → 'False'
--
--   即"真正一致" = 该做的都做成了 **且** 一条冲突都不剩。
syncLinkPhase
    :: Opts -> String -> Maybe String
    -> Maybe String -> FilePath -> Maybe String -> FilePath -> IO Bool
syncLinkPhase opts profile mTag mHost1 path1 mHost2 path2 = do
    putStrLn "\n[3/6] Syncing symlinks ..."
    ((_label1, (last1, cur1), _, tombs1, _, _), (_label2, (last2, cur2), _, tombs2, _, _)) <-
        concurrently (readSideK SKLink mTag mHost1 path1) (readSideK SKLink mTag mHost2 path2)

    -- 链接的删除要能再传播一步：本轮读状态时被 link_deleted 抹掉的墓碑，若对端
    -- **仍持有同一条链接**（size/mtime 相同）且本端现在没有它，就把墓碑放回基线，
    -- 让 diff 得出「对端删除」。否则那端只是显得“新增”，删除永远传不过去
    -- （中转仓库 B 删掉后，C 还留着链接，下一轮 B 反而把链接重新收回来）。
    let carry tombs ownMap peerMap =
            [ fs | fs <- tombs
                 , not (Map.member (filename fs) ownMap)
                 , Just peerFs <- [Map.lookup (filename fs) peerMap]
                 , sameFile fs peerFs ]
        idx2 = indexStates cur2
        idx1 = indexStates cur1
        last1' = last1 ++ carry tombs1 (indexStates cur1) idx2
        last2' = last2 ++ carry tombs2 (indexStates cur2) idx1

    let (_, pairs1, _, pairs2) = sync (last1', last2') (cur1, cur2)
        (_, pairs1', pairs2') = resolveConflicts pairs1 pairs2
    let hasWork = any (isJust . snd) pairs1' || any (isJust . snd) pairs2'

    -- 输出约定（用户 2026-09-22）：**只有真的有动作（要确认）时才列出来并提问**。
    -- 不统计两端软链接的前后条数（那是文件阶段的口径，链接阶段不需要），
    -- 链接结构本来就一致时这里一个字都不说。
    if not hasWork
        then return True
        else do
            showSummary (not (optDryRun opts)) [] pairs1' pairs2' []
            if optDryRun opts
                then do
                    putStrLn "\nDry run: stopping after symlink plan."
                    return False
                else if not (hasApplicableAction pairs1' pairs2')
                    then return False
                    else do
                        yes <- askProceed "Apply symlink changes? [y/N] "
                        if not yes
                            then do
                                putStrLn "Aborted (symlink phase)."
                                return False
                            else do
                                applied <- withHelpers mHost1 path1 mHost2 path2 profile $ \side1 side2 -> do
                                    ok1 <- execute SKLink mTag side1 side2 pairs1' [] Set.empty Set.empty
                                    discardLocal side1 mTag pairs1'
                                    ok2 <- execute SKLink mTag side2 side1 pairs2' [] Set.empty Set.empty
                                    discardLocal side2 mTag pairs2'
                                    return (ok1 && ok2)
                                unless applied $
                                    putStrLn "  WARNING: symlink changes not fully applied."
                                -- 真正一致 = 该做的都落地了 **且** 没留下未消解冲突
                                return (applied && not (hasUnresolved pairs1' pairs2'))


-- | 链接阶段刚在某端建/改了一个链接：把该端这个链接**子树**下的文件基线条目作废。
--
--   链接此前在该端不可达（目标不存在、或那里原本是真实目录），扫描看不到链接下的
--   内容，所以那些条目已过期——作废后文件阶段对它们是 None（"从未有过"）而不是
--   Deleted，于是走接收而不是让对端删数据。文件落地时会顺带把链接目标目录建出来，
--   然后再以 added 记回正确状态。
--
--   远端那一端由 helper 在 LINKRECV 落地后就地完成（同一函数）。
discardLocal :: Side -> Maybe String -> [(FileChange, Maybe SyncAction)] -> IO ()
discardLocal (Lcl root) mTag pairs =
    forM_ [ filename fs | (Added fs _ _, Just Receive) <- pairs ] $
        \relPath -> discardStateUnder root mTag (nameToPath relPath)
discardLocal (Rmt _) _ _ = return ()

-- | 按需为两端派生 helper，在其生命周期内执行动作（文件/链接阶段共用）
withHelpers
    :: Maybe String -> FilePath -> Maybe String -> FilePath -> String
    -> (Side -> Side -> IO a) -> IO a
withHelpers mHost1 path1 mHost2 path2 profile k =
    bracket (maybe (return Nothing) (\h -> Just <$> spawnHelper h path1 profile) mHost1)
            (maybe (return ()) (\hh -> destroyHelper hh))
            $ \mHh1 ->
      bracket (maybe (return Nothing) (\h -> Just <$> spawnHelper h path2 profile) mHost2)
              (maybe (return ()) (\hh -> destroyHelper hh))
              $ \mHh2 -> do
                  let side1 = case mHh1 of Just hh -> Rmt hh; Nothing -> Lcl path1
                      side2 = case mHh2 of Just hh -> Rmt hh; Nothing -> Lcl path2
                  k side1 side2

-- ============================================================================
-- Ignore 规则预同步（同步开始前对齐两端 .bisync/ignore）
-- ============================================================================

-- | 若该端为远程，则为其派生一个 helper 执行动作；本地端直接执行。
withSide :: Maybe String -> FilePath -> String -> (Side -> IO a) -> IO a
withSide Nothing path _ k = k (Lcl path)
withSide (Just host) path profile k =
    bracket (spawnHelper host path profile) destroyHelper (k . Rmt)

-- | ignore 文件相对路径（相对同步根目录）：**仓库级**，不按 profile 分
ignoreRel :: FilePath
ignoreRel = ".bisync" </> "ignore"

-- | 读取本地 ignore 文件元信息 @(mtime, mode, blake3)@，不存在返回 Nothing
localIgnoreMeta :: FilePath -> IO (Maybe (Integer, Int, String))
localIgnoreMeta root = do
    let rel  = ignoreRel
        full = root </> rel
    e <- doesFileExist full
    if not e
        then return Nothing
        else do
            fs <- statRel root rel
            content <- BS.readFile full
            return $ Just (posixSecs (mtime fs), mode fs, hashBytes content)

-- | 读取任一端 ignore 文件元信息
sideIgnoreMeta :: Side -> IO (Maybe (Integer, Int, String))
sideIgnoreMeta (Lcl root) = localIgnoreMeta root
sideIgnoreMeta (Rmt hh)   = getIgnoreRemote hh

-- | 对齐两端 ignore 文件（在扫描状态之前调用）
syncIgnoreFiles
    :: Maybe String      -- ^ root1 host（Nothing=本地）
    -> FilePath         -- ^ root1 路径
    -> Maybe String      -- ^ root2 host
    -> FilePath         -- ^ root2 路径
    -> IO ()
syncIgnoreFiles mHost1 path1 mHost2 path2 =
    withSide mHost1 path1 "" $ \side1 ->
      withSide mHost2 path2 "" $ \side2 ->
        syncIgnore side1 side2

-- | 两端 ignore 的合并决策：
--   * 都无 → 无事（**静默**）
--   * 仅一端有 → 复制到另一端
--   * 都有且内容相同 → 跳过（**静默**）
--   * 都有但内容不同 → 较新（mtime 大）的一端覆盖另一端；
--     mtime 相同则告警并采用 root1
--
--   输出约定（用户 2026-09-22）：**只有真的做了动作才打印**（即复制那一行）。
--   "两边都没有"和"两边一样"都不是动作，一个字都不说。
syncIgnore :: Side -> Side -> IO ()
syncIgnore sideA sideB = do
    mA <- sideIgnoreMeta sideA
    mB <- sideIgnoreMeta sideB
    case (mA, mB) of
        (Nothing, Nothing) ->
            return ()
        (Just a, Nothing) ->
            copyIgnore sideA sideB "root2" a
        (Nothing, Just b) ->
            copyIgnore sideB sideA "root1" b
        (Just a, Just b)
            | hashOf a == hashOf b ->
                return ()
            | otherwise ->
                case compare (mtOf a) (mtOf b) of
                    GT -> copyIgnore sideA sideB "root2" a
                    LT -> copyIgnore sideB sideA "root1" b
                    EQ -> do
                        putStrLn "  WARNING: ignore files differ but mtime is equal; using root1"
                        copyIgnore sideA sideB "root2" a
  where
    mtOf   (m, _, _) = m
    hashOf (_, _, h) = h

-- | 把 src 端的 ignore 文件同步到 dst 端（经 transferContent 保留 mtime/mode）。
--   只提示哪个 root 被更新了，不区分"较旧/缺失"、不指明来源。
copyIgnore
    :: Side -> Side -> String
    -> (Integer, Int, String)  -- ^ 源端 (mtime, mode, hash)
    -> IO ()
copyIgnore src dst dstName (mt, srcMode, _) = do
    result <- transferContent SKFile src dst ignoreRel srcMode mt
    case result of
        Left err -> putStrLn $ "  ERROR: failed to sync ignore file: " ++ err
        Right () -> putStrLn $ "  " ++ dstName ++ " ignore updated"

-- ============================================================================
-- 执行端类型
-- ============================================================================

data Side = Lcl FilePath | Rmt HelperHandle

-- ============================================================================
-- 状态读取
-- ============================================================================

-- | 同步阶段种类：文件阶段 / 链接阶段
--
--   两个阶段只差三件"内容来源与落地方式"：取内容（读文件 / 读指向字符串）、
--   落地（写文件 / 建链接）、状态文件（state / link_state）。
--   diff/消解/传输/校验/摘要全部共用同一套代码。
data SyncKind = SKFile | SKLink
    deriving (Eq, Show)

kindState :: SyncKind -> StateKind
kindState SKFile = FileKind
kindState SKLink = LinkKind

kindVerb :: SyncKind -> String
kindVerb _ = "ADD"

kindDeleteVerb :: SyncKind -> String
kindDeleteVerb _ = "DEL"

kindRenameVerb :: SyncKind -> String
kindRenameVerb _ = "MV"

-- | 协议里的 "kind" 字段：文件与链接共用同一套命令（helper 侧只差"内容是什么/怎么落地"）
kindName :: StateKind -> Msg.Value
kindName FileKind = Msg.str "file"
kindName LinkKind = Msg.str "link"

-- | 读取一端的状态：(label, (上次状态, 当前状态), 本次扫描发起过的每一次 rmdir, 墓碑, 文件阶段里的链接)
--
--   悬空链接没有特殊处理：扫描只是扫不到那里的东西。
--   第三项只对**文件**扫描有意义：链接扫描不清理（见 'State.currentStateWith'）。
--   第四项（墓碑）只对链接有意义：本轮被 @link_deleted@ 抹掉的条目，见 'lastStateKindT'。
--   第五项是文件阶段穿透后遇到的链接（见 'State.EntryKind' 的 'LinkEntry'）：
--   它们被当作条目同步，但传输/删除要用链接的方式。
readSideK
    :: SyncKind -> Maybe String -> Maybe String -> FilePath
    -> IO (String, ([FileState], [FileState]), [(FilePath, Bool)], [FileState], [BS.ByteString], [BS.ByteString])
readSideK kind mTag mHost path =
    case mHost of
        Nothing -> do
            (l, tombs) <- case kind of
                SKFile -> (\s -> (s, [])) <$> lastStateKind FileKind path mTag
                SKLink -> lastStateKindT LinkKind path mTag
            (c, rmdirs, links, rootLinks) <- case kind of
                SKFile -> currentStateWith True path
                SKLink -> (\s -> (s, [], [], [])) <$> currentLinkState path
            return ("local", (l, c), rmdirs, tombs, links, rootLinks)
        Just host -> do
            hh <- spawnHelper host path (fromMaybe "" mTag)
            (l, _, tombs, _, _)             <- getHelperStates hh "last"  (kindState kind)
            (c, rmdirs, _, links, rootLinks) <- getHelperStates hh "state" (kindState kind)
            destroyHelper hh
            return ("ssh " ++ host, (l, c), rmdirs, tombs, links, rootLinks)

-- | 读对端状态：which = "state"（本次扫描）或 "last"（上次基线）
--
--   "state" 的响应里还可能带 @rmdir@：本次**发起过的每一次 rmdir**，形如
--   @[{"相对路径": 是否成功}, …]@（**数组**保序，深 → 浅）；
--   "last" 只读基线，不带这个字段 → 空列表；链接的 "last" 还可能带 @tombstones@
--   （本轮被 deleted 抹掉的条目，形状同 @entries@）。
getHelperStates
    :: HelperHandle -> String -> StateKind
    -> IO ([FileState], [(FilePath, Bool)], [FileState], [BS.ByteString], [BS.ByteString])
getHelperStates hh which kind = do
    r <- call hh (Msg.cmd which [("kind", kindName kind)])
    case r of
        Left err -> fatal (which ++ " failed: " ++ err)
        Right v  -> case Msg.field "entries" v of
            Just e  -> return ( parseStateValue e
                              , Msg.fieldBools "rmdir" v
                              , maybe [] parseStateValue (Msg.field "tombstones" v)
                              , parseNameList (Msg.field "linkfiles" v)
                              , parseNameList (Msg.field "linkroots" v) )
            Nothing -> fatal (which ++ ": response has no \"entries\"")
  where
    -- @linkfiles@ / @linkroots@ 是字节串数组（相对路径）；缺失 = 空列表。
    parseNameList v = case v >>= Msg.asArr of
        Just xs -> [ b | x <- xs, Just b <- [Msg.asStr x] ]
        Nothing -> []

-- ============================================================================
-- Helper 管理
--
--   派生/销毁/握手都在 Connect.hs（"怎么在对面跑起 hsbisync"单独一层）。
-- ============================================================================

-- ============================================================================
-- 执行操作
-- ============================================================================

-- | 记录类型：ADD / DELETE
--
data Rec = RecAdd | RecDelete

-- | 这批动作里有没有**真正要执行**的东西。
--
--   'Unsolvable'（冲突）虽然也记在 @Just@ 里，但它是"发现了冲突、跳过"的标记，
--   'execute' 对它什么都不做 —— 所以**只有冲突**时不需要用户确认，直接跑完退出
--   （用户 2026-09-23 定）。与 'Nothing'（无动作）一起都算"没有可执行的"。
hasApplicableAction
    :: [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)] -> Bool
hasApplicableAction pairs1 pairs2 = any applicable (pairs1 ++ pairs2)
  where
    applicable (_, Just Unsolvable) = False
    applicable (_, Just _)          = True
    applicable (_, Nothing)         = False

-- | 这批动作里**还有没有未消解的冲突**（@Conflict … Just Unsolvable@）。
--
--   链接阶段用它判断"结构到底有没有谈成"：冲突在 pairs1 / pairs2 里各有一条，
--   只要还剩一条，两端链接结构就仍有分歧 → 'syncLinkPhase' 返回 'False'，
--   文件阶段整体不做（见 'runSync' 阶段 3）。
hasUnresolved
    :: [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)] -> Bool
hasUnresolved pairs1 pairs2 = any unresolved (pairs1 ++ pairs2)
  where
    unresolved (Conflict _ _ _, Just Unsolvable) = True
    unresolved _                                 = False

-- | 执行一侧的所有操作（文件/链接阶段共用，动作按 kind 区分）。
--
--   顺序固定为：**del 记录、add 记录、MV、DEL 删除、ADD 传输**
--   （与 'Ui.summaryGroupOrder' 的展示顺序一致）。
--
--   返回值 = **删除/链接动作真的落地了**；传输与改名失败会直接 'fatal'，
--   停在出错位置，不会带着错误继续执行。
--   链接阶段用它当闸门的一部分：只要有一个动作没落地，两端链接结构就仍不一致
--   → 文件阶段不做（见 'syncLinkPhase' / 'runSync' 阶段 3）。
--   没落地的动作**不写记录**：记录等于断言“这件事发生了”，写了会让基线撒谎、
--   把分歧在下一轮隐掉；留原样才能下一轮重新发现它。
execute
    :: SyncKind -> Maybe String -> Side -> Side
    -> [(FileChange, Maybe SyncAction)] -> [RenamePlan]
    -> Set.Set BS.ByteString -> Set.Set BS.ByteString -> IO Bool
execute kind mTag self other pairs renames selfLinks otherLinks = do
    let receives   = [ (nameToPath (filename fs), filename fs, mode fs, posixSecs (mtime fs))
                     | (Added     fs _ _, Just Receive)       <- pairs ]
        removes    = [ (nameToPath (filename fs), filename fs, d1, d2)
                     | (Del   fs d1 d2, Just Remove)      <- pairs ]
        recordAdds = [ (nameToPath (filename fs), Set.member (filename fs) selfLinks)
                     | (Noop fs _ _, Just RecordAdd)     <- pairs ]
        recordDels = [ nameToPath (filename fs)
                     | (Del   fs _ _, Just RecordDelete)  <- pairs ]
    unless (null recordDels) $ do
        putStrLn $ "\nRecording as deleted (" ++ show (length recordDels) ++ ")..."
        forM_ recordDels $ \relPath -> do
            putStrLn $ "  del " ++ relPath
            appendEnd kind self  mTag RecDelete relPath False
            appendEnd kind other mTag RecDelete relPath False
    unless (null recordAdds) $ do
        putStrLn $ "\nRecording as added (" ++ show (length recordAdds) ++ ")..."
        forM_ recordAdds $ \(relPath, isLink) -> do
            putStrLn $ "  add " ++ relPath
            appendEnd kind self  mTag RecAdd relPath isLink
            appendEnd kind other mTag RecAdd relPath isLink
    okRenames <- if null renames
        then return True
        else do
            putStrLn $ "\nMV (" ++ show (length renames) ++ "):"
            and <$> forM renames (renameEnd kind self other mTag)
    -- 删除排在改名之后、传输之前（与展示顺序 del / add / MV / DEL / ADD 一致）。
    -- 改名与删除命中的条目已被 'detectRenames' 从 pairs 里剔除，不会与这里重叠。
    okRemoves <-
        if null removes
            then return True
            else do
                putStrLn $ "\nDeleting then record (" ++ show (length removes) ++ ")..."
                and <$> forM removes (\(relPath, name, _, _) -> do
                    let delKind =
                            if kind == SKFile && Set.member name selfLinks
                                then SKLink else kind
                    putStrLn $ "  " ++ kindDeleteVerb delKind ++ " " ++ relPath
                    ok <- delEnd delKind self relPath
                    if ok
                        then do
                            appendEnd kind self  mTag RecDelete relPath False
                            appendEnd kind other mTag RecDelete relPath False
                        -- 没删成 → **不写记录**：留原样，下一轮才会重新发现这个分歧
                        else return ()
                    return ok)
    okReceives <- if null receives
        then return True
        else do
            putStrLn $ "\nReceiving then record (" ++ show (length receives) ++ ")..."
            and <$> forM receives (\(relPath, name, srcMode, srcMtime) -> do
                let transferKind =
                        if kind == SKFile && Set.member name otherLinks
                            then SKLink else kind
                putStrLn $ "  " ++ kindVerb transferKind ++ " " ++ relPath
                copyEndToEnd transferKind kind other self mTag relPath srcMode srcMtime)
    return (okRenames && okReceives && okRemoves)

-- ============================================================================
-- End 操作
-- ============================================================================

-- | 删除一侧的条目。返回值 = **真的删了**（对文件来说：删动作没抛异常就算成功）。
--
--   链接阶段：只删链接本身（unlink），不跟随到目标；占位不是链接则**不算成功**
--   （扫描→执行之间本地被改成了真实文件/目录）——不能当成"已对齐"放行。
delEnd :: SyncKind -> Side -> FilePath -> IO Bool
delEnd SKFile (Lcl root) relPath = do
    removeFileSafe (root </> relPath)
    return True
delEnd SKFile (Rmt hh)  relPath = do
    res <- call hh (Msg.cmd "unlink" [("kind", kindName FileKind), ("path", Msg.str relPath)])
    case res of
        Left err -> fatal ("remote unlink failed: " ++ err)
        Right _  -> return True
delEnd SKLink (Lcl root) relPath = do
    ok <- lclLinkRemove root relPath
    unless ok $ putStrLn $ "  WARNING: not a symlink, left untouched: " ++ relPath
    return ok
delEnd SKLink (Rmt hh) relPath = do
    res <- call hh (Msg.cmd "unlink" [("kind", kindName LinkKind), ("path", Msg.str relPath)])
    case res of
        Left err -> fatal ("remote unlink (link) failed: " ++ err)
        Right v  -> case Msg.asBool =<< Msg.field "notLink" v of
            Just True -> do
                putStrLn $ "  WARNING: not a symlink, left untouched: " ++ relPath
                return False
            _         -> return True

appendEnd :: SyncKind -> Side -> Maybe String -> Rec -> FilePath -> Bool -> IO ()
appendEnd kind (Lcl root) mTag rec relPath isLink =
    case rec of
        RecDelete -> appendDeletedKind (kindState kind) root mTag relPath
        RecAdd    -> appendAddedKind   (kindState kind) root mTag relPath isLink
appendEnd kind (Rmt hh) _mTag rec relPath isLink = do
    let cmd = case rec of RecAdd -> "add"; RecDelete -> "delete"
    res <- call hh (Msg.cmd cmd [ ("kind", kindName (kindState kind))
                                , ("path", Msg.str relPath)
                                , ("link", Msg.JBool isLink) ])
    case res of
        Left err -> fatal ("remote " ++ cmd ++ " failed: " ++ err)
        Right _  -> return ()

-- | 跨端复制文件：传输 + 校验（rename 之前） + 记录。
--   校验在目标端 rename 之前完成——不通过则目标文件完全不受影响。
--
--   **传输错误一律致命**（哈希不符、连接中断、源被截断）：
--   不再收集错误继续跑后面的文件 —— 停在出错的位置，删除也不会执行，
--   旧文件留在盘上，重跑即可。
copyEndToEnd :: SyncKind -> SyncKind -> Side -> Side -> Maybe String -> FilePath -> Int -> Integer -> IO Bool
copyEndToEnd transferKind recordKind src dst mTag relPath srcMode srcMtime = do
    result <- transferContent transferKind src dst relPath srcMode srcMtime
    case result of
        Left err -> fatal err
        Right () -> do
            putStrLn "    verified OK"
            let isLink = transferKind == SKLink && recordKind == SKFile
            appendEnd recordKind dst mTag RecAdd relPath isLink
            appendEnd recordKind src mTag RecAdd relPath isLink
            return True

-- | 执行内容传输。**文件一律流式**（一块 64 KiB，内存 O(1)，与是不是 ssh 无关）：
--
--     * 本地 → 本地：读源文件、直接写目标临时文件（不进内存），rename 提交；
--     * 本地 → 远端：发 recv（size/mode/mtime）→ 流式灌载荷 → 补哈希尾行 → 读结果；
--     * 远端 → 本地：send 拿 size → 流式收进目标临时文件（边收边算哈希）→
--       读发送端的哈希尾行比对 → 通过才 rename；
--     * 远端 → 远端：本端只搬运、不落盘，把发送端算的哈希尾行转给接收端。
--
--   载荷格式（文件与链接相同）：请求 → @{"ok":true,…}@ → size 字节裸数据 →
--   一条 @{"ok":true,"hash":…}@ 尾行 → 结果。哈希由**发送端边读边算**、接收端边收边算，
--   收完才比对 —— 所以不需要先单独读一遍文件拿哈希（旧实现为此多了一次整文件读取）。
transferContent :: SyncKind -> Side -> Side -> FilePath -> Int -> Integer -> IO (Either String ())
transferContent SKFile = transferFile
transferContent SKLink = transferLink

-- ============================================================================
-- 文件：流式
-- ============================================================================

transferFile :: Side -> Side -> FilePath -> Int -> Integer -> IO (Either String ())
transferFile (Lcl srcRoot) (Lcl dstRoot) relPath srcMode srcMtime =
    copyFileStream (srcRoot </> relPath) dstRoot (dstRoot </> relPath) srcMode srcMtime

transferFile (Lcl srcRoot) (Rmt hhDst) relPath srcMode srcMtime = do
    r <- try (openBinaryFile (srcRoot </> relPath) ReadMode)
    case r of
        Left e -> return $ Left ("cannot read source: " ++ show (e :: IOException))
        Right srcH -> do
            sz <- hFileSize srcH
            res <- remoteRecvFrom hhDst relPath sz srcMode srcMtime
                       (copyExactlyHash srcH (Just (hhIn hhDst)) sz)
            hClose srcH
            return res

transferFile (Rmt hhSrc) (Lcl dstRoot) relPath srcMode srcMtime = do
    es <- remoteSend hhSrc SKFile relPath
    case es of
        Left e -> return (Left e)
        Right sz -> do
            prep <- openTargetTemp dstRoot (dstRoot </> relPath)
            case prep of
                Left e -> do
                    -- 源端已经答应了 sz 字节：必须吃掉，否则它的 stdout 被写满会卡住
                    drainRemoteSend hhSrc sz
                    return (Left e)
                Right (target, tmpPath, h) -> do
                    (actual, n) <- copyExactlyHash (hhOut hhSrc) (Just h) sz
                    hFlush h
                    hClose h
                    if n < sz
                        then do
                            removeQuietly tmpPath
                            return $ Left "connection closed before payload completed; target untouched"
                        else do
                            eh <- remoteHashTrailer hhSrc
                            case eh of
                                Left e -> removeQuietly tmpPath >> return (Left e)
                                Right expected ->
                                    commitReceived target tmpPath srcMode srcMtime actual expected

transferFile (Rmt hhSrc) (Rmt hhDst) relPath srcMode srcMtime = do
    es <- remoteSend hhSrc SKFile relPath
    case es of
        Left e -> return (Left e)
        Right sz -> do
            eb <- remoteRecvBegin hhDst SKFile relPath sz srcMode srcMtime
            case eb of
                Left e -> drainRemoteSend hhSrc sz >> return (Left e)
                Right () -> do
                    n <- copyExactly (hhOut hhSrc) (hhIn hhDst) sz
                    eh <- remoteHashTrailer hhSrc
                    finishRemoteRecv hhDst sz n (either (const "") id eh)

-- ============================================================================
-- 链接：内容是"指向字符串"（几十字节），整块传输；载荷格式与文件一致
-- ============================================================================

transferLink :: Side -> Side -> FilePath -> Int -> Integer -> IO (Either String ())
transferLink (Lcl srcRoot) (Lcl dstRoot) relPath srcMode srcMtime = do
    content <- lclLinkContent srcRoot relPath
    lclLinkWrite dstRoot relPath content srcMode srcMtime (hashBytes content)

transferLink (Lcl srcRoot) (Rmt hhDst) relPath srcMode srcMtime = do
    content <- lclLinkContent srcRoot relPath
    let hsh = hashBytes content
        sz  = toInteger (BS.length content)
    eb <- remoteRecvBegin hhDst SKLink relPath sz srcMode srcMtime
    case eb of
        Left e -> return (Left e)
        Right () -> do
            BS.hPut (hhIn hhDst) content
            hFlush (hhIn hhDst)
            finishRemoteRecv hhDst sz sz hsh

transferLink (Rmt hhSrc) (Lcl dstRoot) relPath srcMode srcMtime = do
    es <- remoteSend hhSrc SKLink relPath
    case es of
        Left e -> return (Left e)
        Right sz -> do
            content <- hGetExactly (hhOut hhSrc) (fromIntegral sz)
            eh <- remoteHashTrailer hhSrc
            case eh of
                Left e -> return (Left e)
                Right expected ->
                    lclLinkWrite dstRoot relPath content srcMode srcMtime expected

transferLink (Rmt hhSrc) (Rmt hhDst) relPath srcMode srcMtime = do
    es <- remoteSend hhSrc SKLink relPath
    case es of
        Left e -> return (Left e)
        Right sz -> do
            eb <- remoteRecvBegin hhDst SKLink relPath sz srcMode srcMtime
            case eb of
                Left e -> drainRemoteSend hhSrc sz >> return (Left e)
                Right () -> do
                    content <- hGetExactly (hhOut hhSrc) (fromIntegral sz)
                    eh <- remoteHashTrailer hhSrc
                    let hsh = either (const "") id eh
                    BS.hPut (hhIn hhDst) content
                    hFlush (hhIn hhDst)
                    finishRemoteRecv hhDst sz sz hsh

-- ============================================================================
-- 传输协议：recv / send
--
--   请求与响应仍是一行规范 JSON；载荷是紧跟响应之后的裸字节，长度由 "size" 决定。
--   载荷之后**再补一条** @{"ok":true,"hash":…}@ —— 哈希要边读边算，没法在请求里先给。
-- ============================================================================

-- | recv 第一阶段：发请求，等接收端说"准备好"。
--   失败时一个字节都还没发（接收端也是先准备临时文件再回 OK），协议不会错位。
remoteRecvBegin
    :: HelperHandle -> SyncKind -> FilePath -> Integer -> Int -> Integer
    -> IO (Either String ())
remoteRecvBegin hh kind relPath sz mode_ mtime_ = do
    r <- call hh (Msg.cmd "recv" [ ("kind",  kindName (kindState kind))
                                 , ("path",  Msg.str relPath)
                                 , ("size",  Msg.int sz)
                                 , ("mode",  Msg.int (fromIntegral mode_))
                                 , ("mtime", Msg.int mtime_) ])
    return $ case r of
        Left e  -> Left ("recv: " ++ e)
        Right _ -> Right ()

-- | recv 第二阶段：载荷已写完（不足 sz 时这里补零，保持帧对齐）→ 哈希尾行 → 读结果
finishRemoteRecv :: HelperHandle -> Integer -> Integer -> String -> IO (Either String ())
finishRemoteRecv hh sz n hsh = do
    er <- try (do
            when (n < sz) $ padZeros (hhIn hh) (sz - n)
            hFlush (hhIn hh)
            sendMsg hh (Msg.obj [("ok", Msg.JBool True), ("hash", Msg.str hsh)])
            r <- readMsg hh
            return $ either (Left . ("verify: " ++)) (const (Right ())) r)
    return $ either (\e -> Left ("transport: " ++ show (e :: IOException))) id er

-- | 本地内容 → 远端：发 recv 请求，再跑 @payload@（往 hhIn 写正好 sz 字节），然后收尾
remoteRecvFrom
    :: HelperHandle -> FilePath -> Integer -> Int -> Integer
    -> IO (String, Integer)          -- ^ 载荷动作：(本端算出的哈希, 实发字节数)
    -> IO (Either String ())
remoteRecvFrom hh relPath sz mode_ mtime_ payload = do
    eb <- remoteRecvBegin hh SKFile relPath sz mode_ mtime_
    case eb of
        Left e -> return (Left e)
        Right () -> do
            (hsh, n) <- payload
            finishRemoteRecv hh sz n hsh

-- | 让远端发送内容：响应里的 size 决定紧随其后的载荷长度
remoteSend :: HelperHandle -> SyncKind -> FilePath -> IO (Either String Integer)
remoteSend hh kind relPath = do
    r <- call hh (Msg.cmd "send" [ ("kind", kindName (kindState kind))
                                 , ("path", Msg.str relPath) ])
    return $ case r of
        Left e -> Left ("send: " ++ e)
        Right v -> case Msg.fieldInt "size" v of
            Just sz -> Right sz
            Nothing -> Left "send: response has no \"size\""

-- | 读发送端载荷之后那条哈希尾行
remoteHashTrailer :: HelperHandle -> IO (Either String String)
remoteHashTrailer hh = do
    r <- readMsg hh
    return $ case r of
        Left e  -> Left ("send: " ++ e)
        Right v -> maybe (Left "send: trailer has no \"hash\"") Right (Msg.fieldStr "hash" v)

-- | 不吃掉源端的载荷就必须排空：它已经答应了 sz 字节，不读走会把管道写满而卡死，
--   之后所有命令都会错位。
drainRemoteSend :: HelperHandle -> Integer -> IO ()
drainRemoteSend hh sz = do
    discardExactly (hhOut hh) sz
    _ <- readMsg hh
    return ()

-- ============================================================================
-- 其他
-- ============================================================================





-- ============================================================================
-- repo：显式双端同步时把对端地址写下来（供以后 hsbisync sync <profile> 免参同步）
-- ============================================================================

-- | 把对端地址强制写进双方的 @.bisync/\<profile\>/repo@，返回**两端各自写进去的地址**
--   （'Nothing' = 内容没变、没写；展示统一由 'showPrepare' 做）。
--
--   既然命令里已给出完整路径，它就是权威输入：直接覆盖，不与旧内容比较。
--   * 两端都是本地 → 两端互写对方的绝对路径（本机 Local 路径不经 shell，
--     不能用相对路径）
--   * 一端本地一端远程 → 本地端写 @host:远端路径@（沿用输入的原样路径）；
--     远程端写 @本机用户@本机IP:本机路径@ —— IP 由远端 helper 从 sshd 的
--     SSH_CONNECTION 里取，路径按家目录简写（见 'recordRemoteRepo'）
--   * 两端都远程 → 都跳过（互相的地址在对方看来未必可用）
persistRepo :: String -> Root -> Root -> IO (Maybe String, Maybe String)
persistRepo profile r1 r2 =
    case (r1, r2) of
        (Local p1, Local p2) -> do
            a1 <- canonicalizePath p1
            a2 <- canonicalizePath p2
            w1 <- writeRepo profile p1 a2
            w2 <- writeRepo profile p2 a1
            return (w1, w2)
        (Local p1, Remote h2 p2) -> do
            w1 <- writeRepo profile p1 (remoteAddr r2)
            w2 <- recordRemoteRepo h2 p2 profile p1
            return (w1, w2)
        (Remote h1 p1, Local p2) -> do
            w2 <- writeRepo profile p2 (remoteAddr r1)
            w1 <- recordRemoteRepo h1 p1 profile p2
            return (w1, w2)
        (Remote _ _, Remote _ _) -> return (Nothing, Nothing)
  where
    -- 仅在 r1/r2 为 Remote 时调用
    remoteAddr (Remote h p) = h ++ ":" ++ p
    remoteAddr (Local _)    = ""

-- | 把对端地址写进某个本地仓库：**只在内容真会变时**才写，返回写进去的地址。
--
--   第 1 步（sync prepare）的约定：只报有实际变化的动作 —— 所以先看一眼现有 repo，
--   已经是这个地址就什么都不做（返回 'Nothing'，'showPrepare' 也就不提这一行）。
writeRepo :: String -> FilePath -> String -> IO (Maybe String)
writeRepo profile localPath addr = do
    let fp = localPath </> ".bisync" </> profile </> "repo"
        want = B8.pack addr
    same <- do
        e <- doesFileExist fp
        if not e
            then return False
            else (== want) . B8.strip <$> BS.readFile fp
    if same
        then return Nothing
        else do
            writeRepoFile fp addr
            return (Just addr)

-- ============================================================================
-- repo 记录：让远端也写下"本机（登录方）地址"
-- ============================================================================

-- | 让远端 helper 把它自己的 .bisync/<profile>/repo 写成**本机（登录方）地址**：
--
--     <本机用户名>@<本机IP>:<本机路径>
--
--   * IP 只有对面知道（sshd 把 SSH_CONNECTION 放进远端进程的环境里），
--     所以 host 部分由 helper 补上，本机只提供用户名与路径；
--   * 用户名取本机当前登录用户 —— 反向 ssh 到本机时用的就是这个名字；
--   * 路径取本机同步根，按家目录简写规则 'formatOwnPath' 处理
--     （家目录之下写相对路径，其余写绝对路径）。
--
--   这样远端也具备 repo，在远端直接 `hsbisync sync <profile>` 即可反向免参同步。
--   repo 只是"下次免参同步"的缓存，所以任何失败都只提示、不中断同步。
--
--   成功且内容真的变了才返回 @Just 地址@；没变（helper 回 unchanged）或没写成
--   都返回 'Nothing' —— 打印由 'showPrepare' 统一做（只报有实际变化的动作）。
recordRemoteRepo :: String -> FilePath -> String -> FilePath -> IO (Maybe String)
recordRemoteRepo host remotePath profile ownPath = do
    r <- tryOurErrors $
            bracket (spawnHelper host remotePath profile) destroyHelper $ \hh -> do
                user <- getEffectiveUserName
                path <- formatOwnPath ownPath
                call hh (Msg.cmd "putrepo" [ ("user", Msg.str user)
                                           , ("path", Msg.str path) ])
    case r of
        Left err         -> note ("not written (" ++ err ++ ")")
        Right (Left err) -> note ("not written (" ++ err ++ ")")
        Right (Right v)
            | Just True <- Msg.asBool =<< Msg.field "noclient" v ->
                note "not written: cannot tell which address the peer sees us as (SSH_CONNECTION unset)"
            | Just addr <- Msg.fieldStr "addr" v ->
                -- 远端 repo 内容没变时 helper 会回 unchanged：没写 → 不报（第 1 步只报有变化的动作）
                if isUnchanged v
                    then return Nothing
                    else return (Just addr)
            | otherwise -> note "not written: unexpected response"
  where
    -- 失败/无法判定都只是提示（repo 只是缓存）：打完继续，这一端就没写得成的 repo
    note msg = putStrLn ("  NOTE: " ++ host ++ ": repo " ++ msg) >> return Nothing

    isUnchanged v = case Msg.asBool =<< Msg.field "unchanged" v of
        Just True -> True
        _         -> False

-- | 只捕获"我们自己的"失败（IO 异常 + 我们 error 出来的 ErrorCall），
--   不吞 Ctrl-C 之类的异步异常。Left 是可读的失败原因。
tryOurErrors :: IO a -> IO (Either String a)
tryOurErrors act = (Right <$> act) `catch` ioToLeft `catch` callToLeft
  where
    ioToLeft :: IOException -> IO (Either String a)
    ioToLeft e = return (Left (show e))

    callToLeft :: ErrorCall -> IO (Either String a)
    callToLeft = return . Left . displayException