-- | 所有面向用户的输出（标题、各步骤的统计与清单）。
--
--   从 Exe.hs 拆出来：Exe 里混着同步执行链（runSync / execute / transfer*）
--   和纯显示逻辑，后者依赖面窄、没有任何 IO 副作用之外的耦合，单独成模块
--   后 Exe 只负责“做什么”，这里只负责“怎么说”。
--
--   本模块**只读**状态、**只写 stdout**：不碰文件系统、不发协议。
module Ui
    ( printBanner
    , showPrepare
    , changeName
    , changeFS
    , showGroupFor
    , CandKind(..)
    , showRmdirResults
    , showStats
    , showActionResult
    , showSummary
    , askProceed
    , pauseForReview
    ) where

import Control.Exception (IOException, bracket, catch, try)
import Control.Monad (forM_, unless, when)
import Data.Char (toLower)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import System.IO
    ( BufferMode(NoBuffering), hFlush, hGetBuffering, hGetChar, hReady
    , hSetBuffering, stdin, stdout
    )
import System.Posix.IO (stdInput)
import System.Posix.Terminal
    ( TerminalMode(EnableEcho, ProcessInput), TerminalState(Immediately)
    , getTerminalAttributes, queryTerminal, setTerminalAttributes, withoutMode
    )
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Set as Set

import Arg (Root(..), rootLabel)
import State (FileChange(..), FileState(..), SideState, filename, nameToPath, dedup)
import Sync (SyncAction(..), SideStats(..), sideStateLabel)

-- | 程序标题：总是最先打印（在任何检查、握手、建目录之前）
printBanner :: IO ()
printBanner = do
    putStrLn "==================================="
    putStrLn "  hsbisync - Bidirectional Sync"
    putStrLn "==================================="

-- | 第 1 步（sync prepare）的输出：**按 root1 / root2 side 分组**，
--   每组只列真的发生了的动作：
--
--     [1/6] Sync prepare ...
--       at root1 side:
--         create vincent@192.168.1.140:Sync  [create OK]
--         helper = /usr/local/bin/hsbisync
--         home   = /home/vincent
--         repo = vincent@192.168.1.160:Sync  [write OK]
--       at root2 side:
--         repo = vincent@192.168.1.140:Sync  [write OK]
--
--   三件事决定每一行（用户 2026-09-23 定）：
--   * **哪一端** —— 分组标题 @at root1 side:@ / @at root2 side:@，不再拿地址当行首
--     标签：远端根常写成 @host:目录名@，再拼上格式里的冒号就成了 @host:目录: repo = …@
--     那样的双冒号，读不出来；
--   * **是不是 ssh** —— 只有远程端才报 @helper@ / @home@：那是握手唯一有意义的产物
--     （远端在跑哪份二进制、家目录在哪），本地端没有远端信息可报；
--   * **有没有动作** —— 同步目录**真建了**才 @create <路径>  [create OK]@、
--     repo **真写了**才 @repo = <地址>  [write OK]@；
--     没建、没写、本地端又无动作 → 连 @at rootN side:@ 标题都不出现。
showPrepare
    :: Root -> Root
    -> (Bool, Bool)                              -- ^ 两端是否各建了同步目录
    -> [(String, Maybe String, Maybe FilePath)]  -- ^ 握手结果（只含远程端）
    -> (Maybe String, Maybe String)              -- ^ 两端各写进 repo 的地址（Nothing = 没写）
    -> IO ()
showPrepare root1 root2 (created1, created2) handshakes (repo1, repo2) =
    mapM_ showSide [ ("root1", root1, created1, repo1)
                   , ("root2", root2, created2, repo2) ]
  where
    showSide (which, root, created, mRepo) = do
        let actions = concat
                [ [ "create " ++ rootLabel root ++ "  [create OK]" | created ]
                , handshakeLines root
                , [ "repo = " ++ a ++ "  [write OK]" | Just a <- [mRepo] ]
                ]
        unless (null actions) $ do
            putStrLn $ "  at " ++ which ++ " side:"
            mapM_ (putStrLn . ("    " ++)) actions

    -- 远程端报 helper / home（本地端没有远端可握手 → 一行都没有）。
    -- 握手结果最多两条（一个 host 一条），直接找。
    handshakeLines root = case root of
        Local _    -> []
        Remote h _ -> case [ (mHome, mExe) | (host, mHome, mExe) <- handshakes, host == h ] of
            ((mHome, mExe) : _) ->
                [ "helper = " ++ fromMaybe "(not reported)" mExe
                , "home   = " ++ fromMaybe "?" mHome
                ]
            [] -> []

-- | FileChange 的文件名（不管哪个构造子）
changeName :: FileChange -> BS.ByteString
changeName fc = case fc of
    Noop fs _ _     -> filename fs
    Added fs _ _    -> filename fs
    Del fs _ _      -> filename fs
    Conflict fs _ _ -> filename fs

-- | FileChange 携带的 FileState（不管哪个构造子）
changeFS :: FileChange -> FileState
changeFS fc = case fc of
    Noop fs _ _     -> fs
    Added fs _ _    -> fs
    Del fs _ _      -> fs
    Conflict fs _ _ -> fs

-- | 把校验结果按“本来是冲突”/“本来要传”分两组输出**个数**（不列文件名，
--   用户 2026-12-15 定）。检查跑过就两行都输出，为 0 也显示。
showGroupFor :: [FilePath] -> [(FilePath, CandKind)] -> IO ()
showGroupFor _same confirmed = do
    putStrLn $ "  Not real conflict: "
        ++ show (length [ () | (_, CandConflict) <- confirmed ])
    putStrLn $ "  No need transfer: "
        ++ show (length [ () | (_, CandTransfer) <- confirmed ])

-- | 校验钩子里候选的来源：本来就报冲突的 / 本来要传输的
--   （用来把"校验后一致"的文件分成两组显示：will not conflict / will not transfer）
data CandKind = CandConflict | CandTransfer
    deriving (Eq, Show)

-- | 第 4 步的收尾：本次扫描期间**发起过的每一次 rmdir**，按 root 分别列出。
--
--   * 成功的 → 列在 "removed empty directories" 下面（正常情况就是全部）；
--   * **失败的单独告警**：判定为空之后 rmdir 本该必然成功，出现失败说明
--     "判定"与"事实"不一致（竞态：判定与 rmdir 之间进了新条目），或文件系统拒绝
--     （挂载点 EBUSY / 权限不足 / 只读文件系统）—— 这是值得看一眼的信号，不静默吞掉。
--
--   顺序是深 → 浅（子目录先被删掉，父目录才可能变空）。什么都没发起就一个字不说。
showRmdirResults :: String -> [(FilePath, Bool)] -> IO ()
showRmdirResults which rs = do
    let ok  = [ p | (p, True)  <- rs ]
        bad = [ p | (p, False) <- rs ]
    unless (null ok) $ do
        putStrLn $ "\n" ++ which ++ " removed empty directories:"
        forM_ ok $ \d -> putStrLn $ "  - " ++ d
    unless (null bad) $ do
        putStrLn $ "\nWARNING: " ++ which ++ " could not remove empty directories:"
        forM_ bad $ \d -> putStrLn $ "  - " ++ d

-- | 第 5 步的初步统计：一端一行，四种状态都列（含 0）。
--
--   两端地址第 0 步已经列过（@root1 = …@ / @root2 = …@），这里不再重复，只写
--   @root1@ / @root2@（用户 2026-09-22 要求）。
--   统计内容是**每侧相对自己基线**的状态变化（'diffOneSide' 的直接结果），
--   早于冲突消解与内容校验，所以叫"初步"。
--   四种 = new / updated / unchanged / deleted；'None' 表示该侧从未有过该条目，
--   不属于它的"自身状态变化"，故不列。
showStats :: String -> SideStats -> IO ()
showStats which s = putStrLn $
    "  " ++ which ++ ": new "       ++ show (statNew s)
        ++ ", updated "   ++ show (statUpdated s)
        ++ ", unchanged " ++ show (statUnchanged s)
        ++ ", deleted "   ++ show (statDeleted s)

-- | 第 5 步的**初步结果**：把两端算出来的动作按种类计数（紧跟在两端状态统计之后）。
--
--   种类就是 'SyncAction' 的 5 个构造子（无动作的 'Nothing' 不是种类，不计）：
--   receive（要接收）/ delete（要删除）/ conflict（冲突，跳过）/
--   record-add（已同步，只记 added）/ record-delete（两端已删，只记 deleted）。
--   两端**合并计数**、五种都列（含 0）。计数按**名字去重**：一个真冲突在 pairs1 /
--   pairs2 里各有一条（同一个文件），它只算 1 个（与 'showSummary' 的 "N conflicts" 同口径）。
--
--   这是"初步"的：内容校验（接下来的 Extra content check）会把一部分
--   receive / conflict 改成 record-add，所以这里的数字可能比第 6 步的摘要注意大。
--   恒定打印（全 0 也打），位置在两端状态统计之后、`Nothing to do.` / 内容校验之前。
--
--   参数 @Maybe Int@：@Nothing@ = 检查前的初步结果（仍按旧版五种）；
--   @Just n@ = 检查后的最终动作统计（含 MV，为 0 也列；顺序 del / add / MV / DEL / ADD / conflict）。
showActionResult
    :: Maybe Int
    -> [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)] -> IO ()
showActionResult mMVs pairs1 pairs2 = do
    -- 一次建集、一次分桶。旧写法对 entries 做 5 次 dedup（每次一个 200 万
    -- 元素的 String Set），光是这一步就要几分钟，而它发生在 showStats 之后
    -- ——用户看到的就是"统计已经打出来了却还卡着"。
    -- 去重键仍是 (名字, 动作)，与原来的逐段 dedup 同语义。
    let uniq = Set.fromList [ (changeName fc, a) | (fc, Just a) <- pairs1 ++ pairs2 ]
        counts = Set.foldl' (\m (_, a) -> Map.insertWith (+) a (1 :: Int) m)
                            Map.empty uniq
        n a = Map.findWithDefault 0 a counts
    case mMVs of
        Nothing ->
            putStrLn $ "  result: " ++ show (n RecordAdd)      ++ " add"
                         ++ ", "      ++ show (n RecordDelete)   ++ " del"
                         ++ ", "      ++ show (n Remove)         ++ " DEL"
                         ++ ", "      ++ show (n Receive)        ++ " ADD"
                         ++ ", "      ++ show (n Unsolvable)     ++ " conflict"
        Just nMVs ->
            putStrLn $ "  result: " ++ show (n RecordDelete)   ++ " del"
                         ++ ", "      ++ show (n RecordAdd)      ++ " add"
                         ++ ", "      ++ show nMVs               ++ " MV"
                         ++ ", "      ++ show (n Remove)         ++ " DEL"
                         ++ ", "      ++ show (n Receive)        ++ " ADD"
                         ++ ", "      ++ show (n Unsolvable)     ++ " conflict"

-- | 分组顺序 = 'Exe.execute' 的执行顺序（del、add、MV、DEL、ADD），
--   冲突不执行，放最后。
summaryGroupOrder :: String
summaryGroupOrder = "daMDAc"

-- | 某一组是不是空的（空组不展示、不暂停：用户 2026-12-14 定）。
groupEmpty :: Char -> SummaryView -> Bool
groupEmpty c v = case c of
    'a' -> null (svRecAdds v)
    'd' -> null (svRecDels v)
    'M' -> null (svMVs v)
    'A' -> null (svAdd1 v) && null (svAdd2 v)
    'D' -> null (svDel1 v) && null (svDel2 v)
    'c' -> null (svConf v)
    _   -> True

-- | 逐段展示全部动作：只列非空组，每组列完打印该组统计；@pausable@ 时
--   中间各组之后停下等一个键（用户 2026-12-14 定）；**最后一组之后不再停**，
--   直接打 Total 并进入 y/N 确认（用户 2026-12-15 定）。
--
--   @--dryrun@ 传 @False@：它就是为了一次看完整张清单，不分段暂停
--   （用户 2026-12-14 定）。
showSummary
    :: Bool
    -> [(FilePath, FilePath)]
    -> [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)]
    -> [(FilePath, String, String)]
    -> IO ()
showSummary pausable mvs pairs1 pairs2 typeConflicts = do
    let v = summaryView mvs pairs1 pairs2 typeConflicts
        go [] = return ()
        go [c] = showSummaryPart c v   -- 最后一组：不暂停，直接到 Total/确认
        go (c : cs) = do
            showSummaryPart c v
            when pausable pauseForReview
            go cs
    go (filter (\c -> not (groupEmpty c v)) summaryGroupOrder)
    showTotal v

-- | 逐段查看时的停顿：任意按键继续，Ctrl-C 打断整个同步。
--
--   只在本端 stdin 是终端时暂停：管道 / 重定向（含 @--dryrun@ 接脚本）没有
--   "按键"可言，直接继续，行为与旧版一次打完全部清单一致。
--   提示与光标停在同一行，按一个键就继续（不等回车）。
pauseForReview :: IO ()
pauseForReview = do
    tty <- queryTerminal stdInput
    when tty $ do
        putStr "  ..."
        hFlush stdout
        _ <- readKey
        putStrLn ""

-- | 读一个按键（不回显、不等回车），并把该行**已经就绪**的剩余输入丢掉。
--
--   为什么要清行：一次运行会连续问好几次（逐段暂停、链接确认、文件确认），
--   而单字符读取只取走一个字节；用户顺手敲的回车若留在队列里，会被下一个
--   提示当成“取消”。所以读完只看 'hReady' —— 有就丢，没有就立刻返回。
--   这里**不能**阻塞等回车：终端可能把按键即时送达（没跟回车），阻塞会让人
--   以为“要按两次 y”（ad355cc 修的就是这个）。
--
--   终端上临时关掉 @EnableEcho@（不回显）与 @ProcessInput@（= ICANON，不等回车）；
--   @KeyboardInterrupts@（ISIG）保持开启，所以 Ctrl-C 仍然产生 SIGINT，由 Main
--   的信号处理转成主线程的 'UserInterrupt' 退出。'bracket' 保证无论正常返回、
--   EOF 还是 Ctrl-C，终端属性与 stdin 缓冲模式都恢复。
--
--   返回 @Nothing@ = EOF / 没有可读的输入（管道输入不足时不会抛异常挂掉）。
readKey :: IO (Maybe Char)
readKey = bracket (hGetBuffering stdin) (hSetBuffering stdin) $ \_ -> do
    hSetBuffering stdin NoBuffering
    tty <- queryTerminal stdInput
    mc <- if tty
        then bracket (getTerminalAttributes stdInput)
                     (\a -> setTerminalAttributes stdInput a Immediately)
                     (\a -> do
                         setTerminalAttributes stdInput
                             (withoutMode (withoutMode a EnableEcho) ProcessInput)
                             Immediately
                         getOne)
        else getOne
    drainLine
    return mc
  where
    getOne = either (const Nothing) Just
             <$> (try (hGetChar stdin) :: IO (Either IOException Char))

    -- 只丢“已经可读”的该行剩余部分：遇到换行或队列空了就停。
    drainLine = do
        ready <- hReady stdin `catch` eofAsFalse
        when ready $ do
            mc <- getOne
            case mc of
                Just '\n' -> return ()
                Nothing   -> return ()
                Just _    -> drainLine

    eofAsFalse :: IOException -> IO Bool
    eofAsFalse _ = return False

-- | 摘要的提取结果：一次提取，供“全部展示 / 单组展示 / Total”复用。
--
--   冲突组的标签已经格式化成字符串：普通冲突是 @new@ / @updated@ …，
--   结构型冲突还会在链接那一端带上 @(link)@。
data SummaryView = SummaryView
    { svRecAdds :: [FilePath]
    , svRecDels :: [FilePath]
    , svMVs     :: [(FilePath, FilePath)]
    , svAdd1    :: [(FilePath, SideState, SideState)]
    , svAdd2    :: [(FilePath, SideState, SideState)]
    , svDel1    :: [(FilePath, SideState, SideState)]
    , svDel2    :: [(FilePath, SideState, SideState)]
    , svConf    :: [(FilePath, String, String)]
    }

summaryView :: [(FilePath, FilePath)]
            -> [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)]
            -> [(FilePath, String, String)]
            -> SummaryView
summaryView mvs pairs1 pairs2 typeConflicts =
    let allPairs = pairs1 ++ pairs2
    in SummaryView
        { svRecAdds = map nameToPath
            (dedup [ f | (Noop fs _ _, Just RecordAdd) <- allPairs, let f = filename fs ])
        , svRecDels = map nameToPath
            (dedup [ f | (Del fs _ _, Just RecordDelete) <- allPairs, let f = filename fs ])
        , svMVs = mvs
        , svAdd1 = [ (nameToPath (filename fs), d1, d2)
                   | (Added fs d1 d2, Just Receive) <- pairs1 ]
        , svAdd2 = [ (nameToPath (filename fs), d1, d2)
                   | (Added fs d1 d2, Just Receive) <- pairs2 ]
        , svDel1 = [ (nameToPath (filename fs), d1, d2)
                   | (Del fs d1 d2, Just Remove) <- pairs1 ]
        , svDel2 = [ (nameToPath (filename fs), d1, d2)
                   | (Del fs d1 d2, Just Remove) <- pairs2 ]
        , svConf = typeConflicts
                ++ map (\(f, d1, d2) -> (nameToPath f, sideStateLabel d1, sideStateLabel d2))
                       (dedup [ (f, d1, d2) | (Conflict fs d1 d2, Just Unsolvable) <- allPairs
                                             , let f = filename fs ])
        }

-- | 打印某一组的内容 + **该组的统计行**（用户 2026-12-14 定：每组输出后
--   都要有对应统计）。
--
--   只由 'showSummary' 按顺序调用（确认处不再支持按键重看，用户 2026-12-14 定：
--   清单在逐段浏览时已看完，确认只问一次 y/N）。
showSummaryPart :: Char -> SummaryView -> IO ()
showSummaryPart c v = case c of
    'a' -> do
        list "add" (map (\p -> "  - add " ++ p) (svRecAdds v))
        count "add" (length (svRecAdds v))
    'd' -> do
        list "del" (map (\p -> "  - del " ++ p) (svRecDels v))
        count "del" (length (svRecDels v))
    'M' -> do
        list "MV" [ "  - MV " ++ o ++ " -> " ++ n | (o, n) <- svMVs v ]
        count "MV" (length (svMVs v))
    'A' -> do
        dir "root1 ADD (root2 -> root1)" "ADD" (svAdd1 v)
        dir "root2 ADD (root1 -> root2)" "ADD" (svAdd2 v)
        count "ADD" (length (svAdd1 v) + length (svAdd2 v))
    'D' -> do
        dir "root1 DEL" "DEL" (svDel1 v)
        dir "root2 DEL" "DEL" (svDel2 v)
        count "DEL" (length (svDel1 v) + length (svDel2 v))
    'c' -> do
        dirLabels "Conflicts (will skip)" "" (svConf v)
        count "conflicts" (length (svConf v))
    _   -> return ()
  where
    list title xs = unless (null xs) $ do
        putStrLn $ "\n" ++ title ++ ":"
        mapM_ putStrLn xs

    count lbl n = putStrLn $ "  " ++ lbl ++ ": " ++ show n

    dir title prefix xs = unless (null xs) $ do
        putStrLn $ "\n" ++ title ++ " (" ++ show (length xs) ++ "):"
        forM_ xs $ \(f, d1, d2) ->
            putStrLn $ "  - " ++ lead prefix ++ f
                        ++ "  [r1:" ++ sideStateLabel d1
                        ++ " r2:" ++ sideStateLabel d2 ++ "]"

    -- 冲突组：标签已经是算好的字符串（可能带 "(link)"），不再经过 sideStateLabel。
    dirLabels title prefix xs = unless (null xs) $ do
        putStrLn $ "\n" ++ title ++ " (" ++ show (length xs) ++ "):"
        forM_ xs $ \(f, s1, s2) ->
            putStrLn $ "  - " ++ lead prefix ++ f
                        ++ "  [r1:" ++ s1 ++ " r2:" ++ s2 ++ "]"
    lead "" = ""
    lead w  = w ++ " "

-- | 只打印 Total 行（最后确认前）。
--   同样只列计数不为 0 的项（用户 2026-12-14 定）；全 0 时写 @nothing to execute@。
showTotal :: SummaryView -> IO ()
showTotal v = do
    let nAdd = length (svRecAdds v)
        nDel = length (svRecDels v)
        nMV  = length (svMVs v)
        nADD = length (svAdd1 v) + length (svAdd2 v)
        nDEL = length (svDel1 v) + length (svDel2 v)
        nConf = length (svConf v)
        total = nAdd + nDel + nMV + nADD + nDEL
        shown = [ show n ++ " " ++ lbl
                | (n, lbl) <- [ (nDel, "del"), (nAdd, "add"), (nMV, "MV")
                              , (nDEL, "DEL"), (nADD, "ADD") ]
                , n /= 0 ]
    putStrLn $ "\nTotal: " ++ show total ++ " operations"
                 ++ (if null shown then " (nothing to execute)"
                                   else " (" ++ intercalate ", " shown ++ ")")
                 ++ (if nConf == 0 then "" else ", " ++ show nConf ++ " conflicts")

-- | 确认：只问一次 @y/N@，提示与光标停在同一行，按一个键就定（不等回车）。
--   与旧版（@askYesNo@，提交 5391a0d / ad355cc）一致：
--
--   * @y@（不分大小写）执行；**其它任何键**（@n@、回车、空格、别的字母）一律退出；
--   * 终端上不回显，按下后由这里把那个键补显出来（@Proceed? [y/N] y@）；
--   * EOF 也视为退出，并补一个换行，避免后续输出粘在提示行尾。
--
--   文件阶段与链接阶段共用：动作清单已经由 'showSummary' 逐段列出并核对过。
askProceed :: String -> IO Bool
askProceed prompt = do
    putStr prompt
    hFlush stdout
    mc <- readKey
    case mc of
        Nothing -> putStrLn "" >> return False
        -- 单个键已关闭回显，这里把它补显出来（与旧版一致）。
        Just c  -> putStrLn [c] >> return (toLower c == 'y')
