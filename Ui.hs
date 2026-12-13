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
    , askReview
    ) where

import Control.Monad (forM_, unless)
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import System.IO (isEOF)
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

-- | 把校验结果按“本来是冲突”/“本来要传”分两组打印（一致的那些）
showGroupFor :: [FilePath] -> [(FilePath, CandKind)] -> IO ()
showGroupFor same confirmed = do
    let showGroup lbl ns = unless (null ns) $ do
            putStrLn $ "  " ++ lbl ++ ":"
            forM_ ns $ \n -> putStrLn $ "  - " ++ n
    unless (null same) $ do
        showGroup "Not real conflict" [ n | (n, CandConflict) <- confirmed ]
        showGroup "No need transfer" [ n | (n, CandTransfer) <- confirmed ]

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
showActionResult
    :: [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)] -> IO ()
showActionResult pairs1 pairs2 = do
    -- 一次建集、一次分桶。旧写法对 entries 做 5 次 dedup（每次一个 200 万
    -- 元素的 String Set），光是这一步就要几分钟，而它发生在 showStats 之后
    -- ——用户看到的就是"统计已经打出来了却还卡着"。
    -- 去重键仍是 (名字, 动作)，与原来的逐段 dedup 同语义。
    let uniq = Set.fromList [ (changeName fc, a) | (fc, Just a) <- pairs1 ++ pairs2 ]
        counts = Set.foldl' (\m (_, a) -> Map.insertWith (+) a (1 :: Int) m)
                            Map.empty uniq
        n a = Map.findWithDefault 0 a counts
    putStrLn $ "  result: " ++ show (n RecordAdd)      ++ " add"
                 ++ ", "      ++ show (n RecordDelete)   ++ " del"
                 ++ ", "      ++ show (n Remove)         ++ " DEL"
                 ++ ", "      ++ show (n Receive)        ++ " ADD"
                 ++ ", "      ++ show (n Unsolvable)     ++ " conflict"

-- | 确认前的动作摘要。**按 'Exe.execute' 的实际执行顺序分组**：
--
--   1. 仅记录（不动文件，只补基线）
--   2. 删除
--   3. 传输
--   4. 冲突（跳过，不会执行）
--
--   每组标题带条数：确认后执行阶段会逐条打出文件名，这份清单很容易被
--   刷出屏幕；条数让用户事后还能对上「刚才到底答应了几件事」。
--
--   @typeConflicts@ 是文件阶段的结构型冲突（同一路径一端是深层链接、另一端不是），
--   它们不参与执行，和普通冲突一起列在最后一组。标签由调用方算好（链接端带
--   @(link)@ 后缀），这里只负责显示。
showSummary
    :: [(FilePath, FilePath)]
    -> [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)]
    -> [(FilePath, String, String)]
    -> IO ()
showSummary mvs pairs1 pairs2 typeConflicts =
    let v = summaryView mvs pairs1 pairs2 typeConflicts
    in do mapM_ (`showSummaryPart` v) "adMADc"
          showTotal v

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

-- | 只打印某一组（交互按键用）：a add / d del / M MV / A ADD / D DEL / c conflicts
showSummaryPart :: Char -> SummaryView -> IO ()
showSummaryPart c v = case c of
    'a' -> list "add" (map (\p -> "  - add " ++ p) (svRecAdds v))
    'd' -> list "del" (map (\p -> "  - del " ++ p) (svRecDels v))
    'M' -> list "MV" [ "  - MV " ++ o ++ " -> " ++ n | (o, n) <- svMVs v ]
    'A' -> do
        dir "root1 ADD (root2 -> root1)" "ADD" (svAdd1 v)
        dir "root2 ADD (root1 -> root2)" "ADD" (svAdd2 v)
    'D' -> do
        dir "root1 DEL" "DEL" (svDel1 v)
        dir "root2 DEL" "DEL" (svDel2 v)
    'c' -> dirLabels "Conflicts (will skip)" "" (svConf v)
    _   -> return ()
  where
    list title xs = unless (null xs) $ do
        putStrLn $ "\n" ++ title ++ " (" ++ show (length xs) ++ "):"
        mapM_ putStrLn xs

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

-- | 只打印 Total 行（交互按键后重新展示时用；与 Proceed 相邻）。
showTotal :: SummaryView -> IO ()
showTotal v = do
    let nAdd = length (svRecAdds v)
        nDel = length (svRecDels v)
        nMV  = length (svMVs v)
        nADD = length (svAdd1 v) + length (svAdd2 v)
        nDEL = length (svDel1 v) + length (svDel2 v)
        total = nAdd + nDel + nMV + nADD + nDEL
    putStrLn $ "\nTotal: " ++ show total ++ " operations"
                 ++ " (" ++ show nAdd ++ " add"
                 ++ ", " ++ show nDel ++ " del"
                 ++ ", " ++ show nMV  ++ " MV"
                 ++ ", " ++ show nADD ++ " ADD"
                 ++ ", " ++ show nDEL ++ " DEL)"
                 ++ ", " ++ show (length (svConf v)) ++ " conflicts"

-- | 文件阶段的确认：读整行；y 执行、c 取消，a/d/M/A/D 重新展示对应分组。
--   Total 与 Proceed 紧贴：每次按键后都先打 Total，再打提示。
askReview
    :: [(FilePath, FilePath)]
    -> [(FileChange, Maybe SyncAction)] -> [(FileChange, Maybe SyncAction)]
    -> [(FilePath, String, String)]
    -> IO Bool
askReview mvs pairs1 pairs2 typeConflicts = do
    let v = summaryView mvs pairs1 pairs2 typeConflicts
    prompt
    loop v
  where
    prompt = putStrLn "Proceed? [y/N]  (a add, d del, M MV, A ADD, D DEL, c conflict, n cancel)"

    loop v = do
        eof <- isEOF
        if eof
            then return False
            else do
                line <- getLine
                case trim line of
                    "y" -> return True
                    "n" -> return False
                    "a" -> showSummaryPart 'a' v >> showTotal v >> prompt >> loop v
                    "d" -> showSummaryPart 'd' v >> showTotal v >> prompt >> loop v
                    "M" -> showSummaryPart 'M' v >> showTotal v >> prompt >> loop v
                    "A" -> showSummaryPart 'A' v >> showTotal v >> prompt >> loop v
                    "D" -> showSummaryPart 'D' v >> showTotal v >> prompt >> loop v
                    "c" -> showSummaryPart 'c' v >> showTotal v >> prompt >> loop v
                    _   -> prompt >> loop v

    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
