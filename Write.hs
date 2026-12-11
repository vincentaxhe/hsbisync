module Write where

import Fail (fatal)
import Control.Exception (IOException, bracket, catch, try)
import System.Directory
    ( createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist
    , listDirectory, removeDirectory, removeFile, renameFile
    )
import System.FilePath (takeDirectory, isAbsolute, normalise, (</>))
import System.IO
    ( Handle, IOMode(ReadMode), hClose, hFileSize, hFlush, openBinaryFile
    )
import System.Posix.Files
    ( FileStatus
    , setFileMode, setFileTimes
    , getSymbolicLinkStatus, isDirectory, isSymbolicLink
    , readSymbolicLink, createSymbolicLink, removeLink
    , setSymbolicLinkTimesHiRes
    )

import Crypto.Hash
    ( hash, hashInit, hashUpdate, hashFinalize, Context, SHA512(..), Digest )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T (pack, unpack)
import qualified Data.Text.Encoding as T (encodeUtf8, decodeUtf8With)
import qualified Data.Text.Encoding.Error as TEE (lenientDecode)

import qualified Msg
import qualified Tmp

-- ============================================================================
-- 临时文件脚手架
-- ============================================================================

-- | 在临时文件上干活：创建 → 交给 @act@（写完由调用方 rename 到目标名 = 提交）。
--
--   **不做任何自动清理**：中断（Ctrl-C / 断线 / 断电）留下的临时文件就留在磁盘上，
--   下一次扫描会看到它（文件树保持真实），要不要排除由 ignore 决定，要清就手工删。
--   命名可识别（见 'Tmp'）就是为了让这件事做得成。
withTemp :: FilePath -> (FilePath -> Handle -> IO a) -> IO a
withTemp dir act = do
    (tmpPath, h) <- Tmp.createTemp dir
    act tmpPath h

-- ============================================================================
-- Types
-- ============================================================================

-- | 连接到 helper 进程的句柄对
data HelperHandle = HelperHandle
    { hhIn  :: !Handle    -- ^ 写入 helper 的 stdin（发请求）
    , hhOut :: !Handle    -- ^ 读取 helper 的 stdout（收响应）
    }

-- ============================================================================
-- 底层 I/O：流式（内存 O(1)）
--
--   文件内容**从不整块进内存**：发送端边读边发、接收端边收边写盘，两边各自
--   用增量 SHA512 推进。峰值内存 = 一块 buffer，与文件大小无关。
-- ============================================================================

-- | 每块大小。64 KiB 与管道/ssh 的内部缓冲区同量级：再小就只剩 syscall 开销。
streamChunkSize :: Int
streamChunkSize = 64 * 1024

-- | 增量哈希的一步。
--
--   **必须强制求值**：cryptonite 的 'hashUpdate' 是惰性的，不 @seq@ 的话整条
--   更新链会把每一块的 ByteString 都扣在内存里（实测 2 GB 文件：惰性链常驻
--   1.17 GB，每块 seq 后只有 86 KB）。
hashStep :: Context SHA512 -> BS.ByteString -> Context SHA512
hashStep ctx bs = let ctx' = hashUpdate ctx bs in ctx' `seq` ctx'

-- | 空的 SHA512 上下文
hashInit512 :: Context SHA512
hashInit512 = hashInit

-- | 收尾成 hex 字符串
hashFinish :: Context SHA512 -> String
hashFinish = show . (hashFinalize :: Context SHA512 -> Digest SHA512)

-- | 泵数据：从 @src@ 读最多 @limit@ 字节（'Nothing' = 读到 EOF），写入 @mdst@（若给定），
--   同时（可选）推进 SHA512。返回 @(哈希, 实读字节数)@。
--
--   **读写异常不抛出**，而是返回已经处理完的字节数：调用方靠这个数字补齐载荷，
--   保证帧（"size 字节裸数据"）始终对齐，后面的命令不会错位。
pump
    :: Handle          -- ^ 源
    -> Maybe Handle    -- ^ 目的（'Nothing' = 丢弃）
    -> Bool            -- ^ 是否计算哈希（纯转发时不需要）
    -> Maybe Integer   -- ^ 上限（'Nothing' = 读到 EOF）
    -> IO (String, Integer)
pump src mdst hashing mlimit = go hashInit512 0
  where
    go ctx n = case mlimit of
        Just lim | n >= lim -> return (finish ctx, n)
        _ -> do
            let want = case mlimit of
                    Just lim -> fromIntegral (min (toInteger streamChunkSize) (lim - n))
                    Nothing  -> streamChunkSize
            r <- try (BS.hGetSome src want)
            case r of
                Left e -> do
                    ignoreIOError e
                    return (finish ctx, n)
                Right chunk
                    | BS.null chunk -> return (finish ctx, n)
                    | otherwise -> do
                        w <- case mdst of
                            Nothing -> return (Right ())
                            Just d  -> try (BS.hPut d chunk)
                        case w of
                            Left e -> do
                                ignoreIOError e
                                return (finish ctx, n)
                            Right () -> do
                                -- **必须在这里强制求值**：'go' 的参数是惰性的，
                                -- 直接 @go (if hashing then hashStep ctx chunk else ctx)@
                                -- 会堆起一串 thunk，每个都捕获着这一块的 chunk；
                                -- 而不算哈希时 ctx 永远不被求值 → 整份文件都留在内存里
                                -- （实测 256 MB 文件 = 264 MB 驻留）。
                                let ctx' = if hashing then hashStep ctx chunk else ctx
                                ctx' `seq` go ctx' (n + fromIntegral (BS.length chunk))
    finish ctx = if hashing then hashFinish ctx else ""
    ignoreIOError :: IOException -> IO ()
    ignoreIOError _ = return ()

-- | 精确搬运 @n@ 字节（不算哈希，纯转发用）；返回实搬字节数
copyExactly :: Handle -> Handle -> Integer -> IO Integer
copyExactly src dst n = snd <$> pump src (Just dst) False (Just n)

-- | 精确搬运 @n@ 字节，同时算 SHA512；返回 @(哈希, 实搬字节数)@
copyExactlyHash :: Handle -> Maybe Handle -> Integer -> IO (String, Integer)
copyExactlyHash src mdst n = pump src mdst True (Just n)

-- | 排空 @n@ 字节（丢弃载荷）：发送端已经答应的数据必须吃掉，否则它的 stdout
--   会被写满而卡住，后续命令全部错位。
discardExactly :: Handle -> Integer -> IO ()
discardExactly h n = () <$ pump h Nothing False (Just n)

-- | 写 @n@ 个零字节（分块，不会给 1 GB 分配一块内存）。
--
--   用途：发送端读源出错/提前 EOF 时把帧补齐 —— 接收端长度仍然对齐，而哈希必然
--   对不上，于是它自己删临时文件、回错误。这比悄悄截短载荷（会把后面的命令当数据读）安全。
padZeros :: Handle -> Integer -> IO ()
padZeros h = go
  where
    zeros = BS.replicate streamChunkSize 0
    go n
        | n <= 0 = return ()
        | otherwise = do
            let m = min n (toInteger streamChunkSize)
            BS.hPut h (if m >= toInteger streamChunkSize then zeros else BS.take (fromIntegral m) zeros)
            go (n - m)

-- | 从 Handle 精确读取 n 字节，保证读满或 EOF
--
--   只用于**链接内容**这类短内容（文件一律走 'pump' 流式）。
hGetExactly :: Handle -> Int -> IO BS.ByteString
hGetExactly h n = BS.concat . reverse <$> go n []
  where
    go 0     chunks = return chunks
    go remaining chunks = do
        chunk <- BS.hGet h remaining
        let got = BS.length chunk
        if got == 0
            then return chunks
            else go (remaining - got) (chunk : chunks)

-- ============================================================================
-- Helper 协议通信：一行一个规范 JSON（见 Msg）
--
--   * 请求：{"cmd":"…", …}
--   * 响应：{"ok":true,…} / {"ok":false,"error":"…"}
--   * 文件内容不走 JSON：SEND/RECV 的响应里给出 "size"，紧跟其后的就是 <size> 字节裸数据
--   * 控制行全用 ByteString 读/写（不碰 Handle 的文本编码层）——
--     所以不再需要 hSetBinaryMode / hSetEncoding 来回切换（那一对是以前的坑）
-- ============================================================================

-- | 发一条请求（一行规范 JSON）
sendMsg :: HelperHandle -> Msg.Value -> IO ()
sendMsg hh req = do
    BL.hPut (hhIn hh) (Msg.encodeLine req)
    hFlush (hhIn hh)

-- | 读一条响应；@ok=false@ 或格式错都归成 Left
readMsg :: HelperHandle -> IO (Either String Msg.Value)
readMsg hh = do
    line <- B8.hGetLine (hhOut hh)
    return $ case Msg.decodeStrict line of
        Left e  -> Left ("bad response (" ++ e ++ "): " ++ show line)
        Right v -> case Msg.asBool =<< Msg.field "ok" v of
            Just True -> Right v
            _         -> Left (maybe ("remote error: " ++ show line) id (Msg.fieldStr "error" v))

-- | 请求 → 响应（成功时返回响应对象，供调用方取字段）
call :: HelperHandle -> Msg.Value -> IO (Either String Msg.Value)
call hh req = sendMsg hh req >> readMsg hh

-- ============================================================================
-- repo 文件
-- ============================================================================

-- | 覆盖写入 .bisync/\<profile\>/repo（地址写成一行 + 换行）
--
--   显式给出双端地址的 sync 是“权威输入”：直接覆盖，不与旧内容比较
--   （旧内容可能来自上一次同步或手工编辑，不参与决策）。
--
--   repo 是我们自己的数据文件，按“字节 + 显式 UTF-8”处理，不依赖进程 locale。
writeRepoFile :: FilePath -> String -> IO ()
writeRepoFile fp content = do
    createDirectoryIfMissing True (takeDirectory fp)
    BS.writeFile fp (T.encodeUtf8 (T.pack (content ++ "\n")))

-- ============================================================================
-- 文件写入（统一入口：原子写入 + 属性 + 哈希）
-- ============================================================================

-- | 计算内存中 ByteString 的 SHA512 哈希（hex 字符串），无需读磁盘
--
--   只用于**已经在内存里的短内容**（链接指向、ignore 文件）；文件一律走 'hashFile'。
hashBytes :: BS.ByteString -> String
hashBytes = show . (hash :: BS.ByteString -> Digest SHA512)

-- | 流式计算本地文件 SHA512（hex 字符串），内存 O(1)
--
--   旧实现是 @BS.readFile@ 后再算：1 GB 文件就是 1 GB 常驻。
hashFile :: FilePath -> IO String
hashFile fp = bracket (openBinaryFile fp ReadMode) hClose $ \h -> do
    sz <- hFileSize h
    fst <$> copyExactlyHash h Nothing sz

-- | 只把 mtime（与 atime）设成给定秒数：不动内容、不动 mode。
--
--   用于“内容实质相同、只差时间戳”时把较旧那端对齐到较新的 mtime：
--   对齐后两端真实文件的 (size, mtime) 一致，记成 added 之后下次运行就是 Unchanged。
--   与落盘写入一致地解析末端链接（作用到链接指向的目标上，保留链接本身）。
setMtimeOnly :: FilePath -> Integer -> IO ()
setMtimeOnly path t = do
    target <- resolveLeafLink path
    setFileTimes target (fromIntegral t) (fromIntegral t)

-- | 原子写入文件：系统分配随机临时文件名，写入成功后原子 rename 到目标路径。
--
--   使用 'openTempFile' 确保临时文件名唯一，多进程并发写同一目标文件也不会冲突。
--   保证并发读者永远看到完整文件——要么旧文件，要么新文件，不会看到写入一半的内容。
--   即使在写入过程中程序崩溃，也只会留下孤儿临时文件，不会破坏目标文件。
writeFileAtomic :: FilePath -> BS.ByteString -> IO ()
writeFileAtomic path content = do
    let dir = takeDirectory path
    createDirectoryIfMissing True dir
    withTemp dir $ \tmpPath h -> do
        BS.hPut h content
        hClose h
        renameFile tmpPath path

-- ============================================================================
-- 目录创建：穿透悬空软链接（让"路径透明"在写文件时真正成立）
-- ============================================================================

-- | 确保目录 @d@ 存在；路径上遇到的**悬空软链接**会被落实为它指向的目录。
--
--   为什么需要：同步是"先同步链接结构、再按路径透明地传文件"。写文件时路径可能
--   穿过一个刚建好、目标还不存在的目录链接，此时：
--   * @createDirectoryIfMissing@ 对链接名本身会 EEXIST（名字已存在但不是目录）；
--   * 再往下（@L/sub@）内核解析链接就会 ENOENT → 写入失败。
--   所以写入前先把链接指向的目录建出来，之后路径自然可达。
--
--   只建目录，**绝不建空文件**：若先造一个空文件，后续 size/mtime 比较全错。
--   链接成环时靠 depth 上限退出并报错。
ensureDirChain :: FilePath -> IO (Either String ())
ensureDirChain = go (0 :: Int)
  where
    go depth d
        | depth > 40 =
            return $ Left ("too many symlink levels while creating directory " ++ d)
        | otherwise = do
            exists <- doesDirectoryExist d
            if exists
                then return (Right ())
                else do
                    let parent = takeDirectory d
                    pRes <- if parent == d then return (Right ()) else go (depth + 1) parent
                    case pRes of
                        Left e -> return (Left e)
                        Right () -> do
                            isLink <- isSymLink d
                            if isLink
                                then do
                                    -- 悬空链接：建出它指向的目录
                                    tgt <- (try (readSymbolicLink d) :: IO (Either IOException FilePath))
                                    case tgt of
                                        Left e ->
                                            return $ Left ("cannot read symlink " ++ d ++ ": " ++ show e)
                                        Right t -> do
                                            let t' = if isAbsolute t
                                                        then t
                                                        else normalise (parent </> t)
                                            go (depth + 1) t'
                                else do
                                    r <- (try (createDirectory d) :: IO (Either IOException ()))
                                    case r of
                                        Right () -> return (Right ())
                                        Left e -> do
                                            -- 竞态：别人刚建好了同名目录
                                            nowDir <- doesDirectoryExist d
                                            if nowDir
                                                then return (Right ())
                                                else return $ Left
                                                    ("cannot create directory " ++ d ++ ": " ++ show e)

-- ============================================================================
-- 目标落地：临时文件 → 校验 → rename
--
--   这是 rsync 的核心安全保证（与文件大小无关，流式同样成立）：
--   * 校验在 rename 之前——哈希不匹配则删临时文件，目标文件完全不受影响；
--   * 校验通过才原子替换——新文件从出现的第一刻起内容和属性就完全正确；
--   * 不会出现"写完了才发现不对但原文件已经没了"的情况。
--
--   目录语义（与 rsync 一致）：
--   * 同步根 @root@ 必须**已存在**——不自动创建，避免 root 写错（或对端路径
--     不存在）时凭空造出一整棵树；
--   * 根**之下**的中间目录（目标文件全路径的父目录）按需**递归**创建，
--     否则往全新的空目录同步时，任何嵌套文件都会因"父目录不存在"而失败。
-- ============================================================================
--
-- | 准备目标：校验同步根、解析末端链接、递归建目录链、建可识别临时文件。
--
--   返回 @(实际目标路径, 临时文件路径, 句柄)@。提交用 'commitReceived'；放弃用
--   'removeQuietly'（临时文件命名规则见 'Tmp'：中断留下的残骸人工清）。
openTargetTemp :: FilePath -> FilePath -> IO (Either String (FilePath, FilePath, Handle))
openTargetTemp root path = do
    rootExists <- doesDirectoryExist root
    if not rootExists
        then return $ Left ("sync root does not exist: " ++ root)
        else do
            -- 目标位置若是"指向文件的链接"：写到它指向的真实文件上，保留链接本身
            target <- resolveLeafLink path
            let dir = takeDirectory target
            mk <- ensureDirChain dir
            case mk of
                Left e -> return (Left e)
                Right () -> do
                    (tmpPath, h) <- Tmp.createTemp dir
                    return (Right (target, tmpPath, h))

-- | 删一个文件，不存在/失败都静默（清理临时文件用）
removeQuietly :: FilePath -> IO ()
removeQuietly fp = removeFile fp `catch` handler
  where
    handler :: IOException -> IO ()
    handler _ = return ()

-- | 校验 + 设属性 + 提交（rename）。**校验在 rename 之前**：不通过就删临时文件，
--   目标路径上的旧文件完全不受影响。
commitReceived
    :: FilePath    -- ^ 目标路径
    -> FilePath    -- ^ 临时文件
    -> Int         -- ^ 目标 mode
    -> Integer     -- ^ 目标 mtime（epoch 秒）
    -> String      -- ^ 本端边收边算的哈希
    -> String      -- ^ 发送端边读边算的哈希
    -> IO (Either String ())
commitReceived target tmpPath mode_ mtime_ actual expected
    | actual /= expected = do
        removeQuietly tmpPath
        return $ Left "verification failed before commit; target untouched"
    | otherwise = do
        setFileMode tmpPath (fromIntegral mode_)
        setFileTimes tmpPath (fromIntegral mtime_) (fromIntegral mtime_)
        renameFile tmpPath target
        return (Right ())

-- | 本地文件 → 本地目标（流式，内存 O(1)）。
--
--   不计算哈希：同一批字节既读又写，哈希在这里提供不了任何信息（旧实现的两个
--   哈希都算在同一块内存上，比较恒真）。真正有意义的检查是**源文件没有被截断**：
--   实读字节数小于开始时的 size 就丢弃临时文件 —— 否则会把一个前缀当成完整文件提交。
copyFileStream
    :: FilePath -> FilePath -> FilePath -> Int -> Integer -> IO (Either String ())
copyFileStream srcPath root path mode_ mtime_ = do
    r <- try (openBinaryFile srcPath ReadMode)
    case r of
        Left e -> return $ Left ("cannot read source: " ++ show (e :: IOException))
        Right srcH -> do
            sz0 <- hFileSize srcH
            res <- openTargetTemp root path >>= \prep -> case prep of
                Left e -> return (Left e)
                Right (target, tmpPath, h) -> do
                    n <- copyExactly srcH h sz0
                    hFlush h
                    hClose h
                    if n < sz0
                        then do
                            removeQuietly tmpPath
                            return $ Left "source truncated while copying; target untouched"
                        else do
                            setFileMode tmpPath (fromIntegral mode_)
                            setFileTimes tmpPath (fromIntegral mtime_) (fromIntegral mtime_)
                            renameFile tmpPath target
                            return (Right ())
            hClose srcH
            return res

-- | 安全删除文件：不存在则静默跳过，不抛异常。
--
--   与写入路径对称：目标位置是"指向文件的链接"时删除**它指向的文件**（保留链接），
--   否则删链接只会留下目标、删目标才会真正镜像对端的删除。
removeFileSafe :: FilePath -> IO ()
removeFileSafe fp = do
    target <- resolveLeafLink fp
    exists <- doesFileExist target
    if exists then removeFile target else return ()

-- ============================================================================
-- GETIGNORE — 通过 helper 协议读取远端 ignore 元信息
-- ============================================================================

-- | 通过 helper 协议读取远端 ignore 文件元信息（用于跨端比较）
--
--   协议：GETIGNORE
--   文件存在：OK <mtime> <mode> <sha512hex>
--   文件不存在：OK -
--   返回 @(mtime, mode, sha512hex)@；文件不存在返回 @Nothing@
getIgnoreRemote :: HelperHandle -> IO (Maybe (Integer, Int, String))
getIgnoreRemote hh = do
    r <- call hh (Msg.cmd "getignore" [])
    case r of
        Left err -> fatal ("getignore failed: " ++ err)
        Right v
            | Just False <- Msg.asBool =<< Msg.field "exists" v -> return Nothing
            | otherwise -> case ( Msg.fieldInt "mtime" v
                                , Msg.fieldInt "mode" v
                                , Msg.fieldStr "hash" v ) of
                (Just mt, Just md, Just h) -> return $ Just (mt, fromIntegral md, h)
                _ -> fatal ("getignore: bad response: " ++ show v)

-- ============================================================================
-- 符号链接：把链接当成"内容 = 指向字符串"的文件
--
--   链接条目的 size = st_size = 指向字符串长度、mtime = 链接自身 mtime，
--   而"内容"就是指向字符串本身 —— 因此 SEND/RECV/哈希校验/先校验后落地全部复用文件那套。
-- ============================================================================

-- | 路径本身是否为符号链接（lstat，不跟随）。不存在/不可访问 → False
isSymLink :: FilePath -> IO Bool
isSymLink path = do
    r <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    return $ case r of
        Right st -> isSymbolicLink st
        Left _   -> False

-- | 路径上是否仍"占着东西"（lstat 成功即可，不跟随链接：链接、文件、目录都算）。
--
--   用途：区分"链接被人删掉了"（路径不存在 → 删除该传播）与
--   "链接被真实文件/目录替换了"（路径存在 → 应该把链接还原回来）。
entryExists :: FilePath -> IO Bool
entryExists path = do
    r <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    return $ case r of
        Right _ -> True
        Left _  -> False

-- | 读取符号链接的"内容"：它的指向字符串（UTF-8 字节，可直接参与哈希/SEND/RECV）
readLinkContent :: FilePath -> IO BS.ByteString
readLinkContent path = T.encodeUtf8 . T.pack <$> readSymbolicLink path

-- | 指向字符串的字节 → FilePath（'readLinkContent' 的逆）
linkTargetPath :: BS.ByteString -> FilePath
linkTargetPath = T.unpack . T.decodeUtf8With TEE.lenientDecode

-- | 删除链接本身（unlink），不跟随到目标；返回是否真的删掉了一个链接
removeLinkSafe :: FilePath -> IO Bool
removeLinkSafe path = do
    isLink <- isSymLink path
    if not isLink
        then return False
        else do
            r <- (try (removeLink path) :: IO (Either IOException ()))
            return (either (const False) (const True) r)

-- | 静默执行一个清理动作：失败不报（清理临时文件/链接用）。
--
--   只在“操作失败也不影响正确性”的地方用 —— 比如删临时文件、删一个刚建叉的链接。
--   真正需要报告的失败应该返回 @Left@。
ignoreIO :: IO () -> IO ()
ignoreIO action = action `catch` handler
  where
    handler :: IOException -> IO ()
    handler _ = return ()

-- | 递归删除一棵目录树（**只给用户显式发起的 @unjail@ 用**）。
--
--   目录内部的链接只 unlink，不跟随：避免删到根外。
removeTreeRecursively :: FilePath -> IO ()
removeTreeRecursively path = do
    r <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case r of
        Left _ -> return ()
        Right st
            | isSymbolicLink st -> ignoreIO (removeLink path)
            | isDirectory st -> do
                entries <- listDirectory path
                mapM_ (removeTreeRecursively . (path </>)) entries
                ignoreIO (removeDirectory path)
            | otherwise -> ignoreIO (removeFile path)

-- | 解析路径**末端**的符号链接（父目录不动）：返回实际应当读写的目标路径。
--
--   为什么需要：文件阶段对"指向文件的链接"是按**指向的文件**比较的，落地时必须写到
--   目标上——@commitReceived@ 用 rename(2) 提交，而 rename 替换的是**链接本身**，
--   直接 rename 到链接名会把链接变成真实文件。链接链逐级解析，有上限保护。
resolveLeafLink :: FilePath -> IO FilePath
resolveLeafLink = go (0 :: Int)
  where
    go depth path
        | depth > 8 = return path
        | otherwise = do
            isLink <- isSymLink path
            if not isLink
                then return path
                else do
                    r <- (try (readSymbolicLink path) :: IO (Either IOException FilePath))
                    case r of
                        Left _ -> return path
                        Right t -> do
                            let p  = takeDirectory path
                                t' = normalise (if isAbsolute t then t else p </> t)
                            -- 指向目录时不再往下解析（文件阶段不会把目录当条目写入）
                            isDir <- doesDirectoryExist t'
                            if isDir then return t' else go (depth + 1) t'

-- | 建/改一个符号链接（**同步路径**）。
--
--   **不做任何“预清占位”**（用户 2026-12-12 定）：链接就是一次 @createSymbolicLink@，
--   而且“覆盖”本身是需要慎重的事 —— 所以只区分三种情况：
--
--   * 路径不存在 → 直接建。
--   * 已是**同名链接** → unlink 后重建。这是同一逻辑条目的“更新”（指向变了）。
--   * 真实文件 / 真实目录 → **一律不动**，返回 @Left@ 并跳过。
--     文件内容不丢；目录也不会被递归删（以前递归删过，实测静默删掉用户 3 个文件）。
--
--   用户显式发起的 @unjail@ 转换用 'replaceWithLink'（那个会清理占位）。
--
--   写入后读回指向做一次哈希校验（几十字节，便宜）；不符则删掉并报错。
--
--   @mode@ 在 Linux 上对链接无意义：链接权限恒为 0777 且不可设置
--   （没有 lchmod，fchmodat(AT_SYMLINK_NOFOLLOW) 返回 ENOTSUP），而 setFileMode 会跟随链接
--   改到**目标文件**的权限上，属于破坏性操作，绝对不能调用。
writeLinkVerified
    :: FilePath       -- ^ 同步根（必须已存在，不会被自动创建）
    -> FilePath       -- ^ 目标链接全路径（@root </> relPath@）
    -> BS.ByteString  -- ^ 链接指向（UTF-8 字节）
    -> Int            -- ^ 目标权限 mode（链接不适用，忽略）
    -> Integer        -- ^ 链接自身 mtime（epoch 秒）
    -> String         -- ^ 期望的 SHA512（指向字符串的哈希）
    -> IO (Either String ())
writeLinkVerified = writeLinkAt False

-- | 建/改一个符号链接（**@unjail@ 转换专用**）：占位节点挡路时先清理。
--
--   与 'writeLinkVerified' 的唯一差别：目标位置上已有真实文件/目录时，
--   先把它删掉再建链接。这是用户**显式**发起的“把这些位置换回链接”，
--   内容本来就会从对端重新同步。
--
--   同步流程永远走 'writeLinkVerified'，不会悄悄删掉对端的真实数据。
replaceWithLink
    :: FilePath -> FilePath -> BS.ByteString -> Int -> Integer -> String
    -> IO (Either String ())
replaceWithLink = writeLinkAt True

-- | 两个入口的共用实现。@replace@ = 允许用链接换掉真实文件/目录。
writeLinkAt
    :: Bool           -- ^ 占位挡路时是清理（True）还是拒绝（False）
    -> FilePath -> FilePath -> BS.ByteString -> Int -> Integer -> String
    -> IO (Either String ())
writeLinkAt replace root path targetBytes _mode mtime_ expectedHash = do
    rootExists <- doesDirectoryExist root
    if not rootExists
        then return $ Left ("sync root does not exist: " ++ root)
        else do
            let dir = takeDirectory path
            mk <- ensureDirChain dir
            case mk of
                Left e -> return $ Left e
                Right () -> do
                    gate <- prepareLinkSlot replace path
                    case gate of
                        Left e -> return $ Left e
                        Right () -> do
                            rl <- (try (createSymbolicLink (linkTargetPath targetBytes) path)
                                    :: IO (Either IOException ()))
                            case rl of
                                Left e -> return $ Left ("cannot create symlink " ++ path
                                                         ++ ": " ++ show e)
                                Right () -> do
                                    setSymbolicLinkTimesHiRes path
                                        (fromIntegral mtime_) (fromIntegral mtime_)
                                    back <- readLinkContent path
                                    if hashBytes back /= expectedHash
                                        then do
                                            ignoreIO (removeLink path)
                                            return $ Left
                                                "verification failed after write; link removed"
                                        else return (Right ())

-- | 为链接腾位置。
--
--   * 不存在 → @Right ()@（直接建）
--   * 符号链接 → unlink（“同一个链接换个指向”，属于更新）
--   * @replace = True@（@unjail@）→ 删除占位节点（目录整棵删，不跟随内部链接）
--   * @replace = False@ 且是真实文件/目录 → @Left@，**不删任何东西**
prepareLinkSlot :: Bool -> FilePath -> IO (Either String ())
prepareLinkSlot replace path = do
    st <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case st of
        Left _ -> return (Right ())          -- 不存在：直接建
        Right s
            | isSymbolicLink s -> do
                r <- (try (removeLink path) :: IO (Either IOException ()))
                return $ either (Left . describe) (const (Right ())) r
            | replace -> do
                r <- (try (removeTreeRecursively path) :: IO (Either IOException ()))
                return $ either (Left . describe) (const (Right ())) r
            | otherwise ->
                return $ Left ("refusing to overwrite " ++ path
                               ++ " (exists and is not a symlink; left untouched)")
  where
    describe :: IOException -> String
    describe e = "cannot replace " ++ path ++ ": " ++ show e
