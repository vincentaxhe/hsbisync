module Write where

import Fail (fatal)
import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar
    ( modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar )
import Control.Exception (IOException, bracket, catch, finally, mask, onException, try)
import Control.Monad (forM, when)
import Data.Bits (shiftR, (.&.))
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Word (Word8)
import Foreign.C.Types (CSize(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import System.IO.Unsafe (unsafePerformIO)
import System.Directory
    ( createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist
    , removeFile, renameFile
    )
import System.FilePath (takeDirectory, isAbsolute, normalise, (</>))
import System.IO
    ( Handle, IOMode(ReadMode), hClose, hFileSize, hFlush, openBinaryFile
    )
import System.Posix.Files
    ( FileStatus
    , setFileMode, setFileTimes
    , getSymbolicLinkStatus, isSymbolicLink
    , readSymbolicLink, createSymbolicLink, removeLink
    , setSymbolicLinkTimesHiRes
    )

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
--   临时文件在 'Tmp' 里“创建即登记”，所以进程被 Ctrl-C / SIGTERM / SIGHUP
--   打断时，顶层收尾（'Main.topLevelCleanup'）会把它清掉。这里额外兜一层：
--   @act@ 抛异常（不一定是异步异常，也可能是本地 IO 错误）时立即关句柄、删文件，
--   不必等到顶层 —— 调用方若捕获了异常继续跑，也不会留下残骸。
--   成功返回前注销：此时文件要么已被 @act@ rename 成目标，要么已被它自己删掉。
withTemp :: FilePath -> (FilePath -> Handle -> IO a) -> IO a
withTemp dir act = mask $ \restore -> do
    (tmpPath, h) <- Tmp.createTemp dir
    r <- restore (act tmpPath h) `onException` do
        hClose h `catch` ignoreIOError
        removeQuietly tmpPath
    Tmp.unregisterTemp tmpPath
    return r
  where
    ignoreIOError :: IOException -> IO ()
    ignoreIOError _ = return ()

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
--   用增量 BLAKE3 推进。峰值内存 = 一块 buffer，与文件大小无关。
-- ============================================================================

-- | 每块大小。64 KiB 与管道/ssh 的内部缓冲区同量级：再小就只剩 syscall 开销。
streamChunkSize :: Int
streamChunkSize = 64 * 1024

-- ============================================================================
-- BLAKE3（官方 C 实现，静态链接进二进制）
--
--   cbits/ 里是 BLAKE3 官方的 C 源码与 SIMD 实现（见 cbits/LICENSE）；
--   这里只调四个包装函数，运行时按 CPU 能力选 AVX2/SSE/portable。
-- ============================================================================

foreign import ccall unsafe "hss_blake3_new"
    c_blake3New :: IO (Ptr ())

foreign import ccall unsafe "hss_blake3_update"
    c_blake3Update :: Ptr () -> Ptr Word8 -> CSize -> IO ()

foreign import ccall unsafe "hss_blake3_finalize"
    c_blake3Finalize :: Ptr () -> Ptr Word8 -> CSize -> IO ()

foreign import ccall unsafe "hss_blake3_free"
    c_blake3Free :: Ptr () -> IO ()

-- | 新建一个增量哈希上下文（C 侧 malloc）。
hashInit :: IO (Ptr ())
hashInit = do
    p <- c_blake3New
    when (p == nullPtr) $ ioError (userError "blake3: out of memory")
    return p

-- | 再喂一块数据。
hashStep :: Ptr () -> BS.ByteString -> IO ()
hashStep ctx bs =
    BS.useAsCStringLen bs $ \(p, n) ->
        c_blake3Update ctx (castPtr p) (fromIntegral n)

-- | 收尾成 hex 字符串（BLAKE3-256，64 个 hex 字符）。
hashFinish :: Ptr () -> IO String
hashFinish ctx = allocaBytes digestLen $ \out -> do
    c_blake3Finalize ctx out (fromIntegral digestLen)
    bs <- BS.packCStringLen (castPtr out, digestLen)
    return (hexOf bs)
  where
    digestLen = 32

hexOf :: BS.ByteString -> String
hexOf = concatMap byteHex . BS.unpack
  where
    byteHex w = [hexDigit (w `shiftR` 4), hexDigit (w .&. 0x0f)]
    hexDigit n
        | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
        | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- | 泵数据：从 @src@ 读最多 @limit@ 字节（'Nothing' = 读到 EOF），写入 @mdst@（若给定），
--   同时（可选）推进 BLAKE3。返回 @(哈希, 实读字节数)@。
--
--   **读写异常不抛出**，而是返回已经处理完的字节数：调用方靠这个数字补齐载荷，
--   保证帧（"size 字节裸数据"）始终对齐，后面的命令不会错位。
pump
    :: Handle          -- ^ 源
    -> Maybe Handle    -- ^ 目的（'Nothing' = 丢弃）
    -> Bool            -- ^ 是否计算哈希（纯转发时不需要）
    -> Maybe Integer   -- ^ 上限（'Nothing' = 读到 EOF）
    -> IO (String, Integer)
pump src mdst hashing mlimit = do
    ctx <- if hashing then hashInit else return nullPtr
    res <- go ctx 0
    when hashing (c_blake3Free ctx)
    return res
  where
    go ctx n = case mlimit of
        Just lim | n >= lim -> finish ctx n
        _ -> do
            let want = case mlimit of
                    Just lim -> fromIntegral (min (toInteger streamChunkSize) (lim - n))
                    Nothing  -> streamChunkSize
            r <- try (BS.hGetSome src want)
            case r of
                Left e -> do
                    ignoreIOError e
                    finish ctx n
                Right chunk
                    | BS.null chunk -> finish ctx n
                    | otherwise -> do
                        w <- case mdst of
                            Nothing -> return (Right ())
                            Just d  -> try (BS.hPut d chunk)
                        case w of
                            Left e -> do
                                ignoreIOError e
                                finish ctx n
                            Right () -> do
                                when hashing (hashStep ctx chunk)
                                go ctx (n + fromIntegral (BS.length chunk))
    finish ctx n = do
        h <- if hashing then hashFinish ctx else return ""
        return (h, n)
    ignoreIOError :: IOException -> IO ()
    ignoreIOError _ = return ()

-- | 精确搬运 @n@ 字节（不算哈希，纯转发用）；返回实搬字节数
copyExactly :: Handle -> Handle -> Integer -> IO Integer
copyExactly src dst n = snd <$> pump src (Just dst) False (Just n)

-- | 精确搬运 @n@ 字节，同时算 BLAKE3；返回 @(哈希, 实搬字节数)@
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

-- | 往 .bisync/\<profile\>/repo 追加一行地址（每次同步都追加，不去重）。
--
--   repo 是一个地址历史：每次显式同步在两端各追加一行，免参 sync 时从
--   最后一行开始尝试。
--
--   repo 是我们自己的数据文件，按“字节 + 显式 UTF-8”处理，不依赖进程 locale。
writeRepoFile :: FilePath -> String -> IO ()
writeRepoFile fp content = do
    createDirectoryIfMissing True (takeDirectory fp)
    BS.appendFile fp (T.encodeUtf8 (T.pack (content ++ "\n")))

-- | 把 repo 文件文本切成非空地址行（去掉每行首尾空白）。
repoLinesFromText :: String -> [String]
repoLinesFromText raw =
    [ l | l0 <- lines raw, let l = trim l0, not (null l) ]
  where
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | 读 repo 文件的非空行（去掉每行首尾空白）；文件不存在返回空表。
readRepoLines :: FilePath -> IO [String]
readRepoLines fp = do
    e <- doesFileExist fp
    if not e
        then return []
        else repoLinesFromText <$> readFile fp

-- ============================================================================
-- 文件写入（统一入口：原子写入 + 属性 + 哈希）
-- ============================================================================

-- | 计算内存中 ByteString 的 BLAKE3 哈希（hex 字符串），无需读磁盘
--
--   只用于**已经在内存里的短内容**（链接指向、ignore 文件）；文件一律走 'hashFile'。
hashBytes :: BS.ByteString -> String
hashBytes bs = unsafePerformIO $ do
    ctx <- hashInit
    hashStep ctx bs
    r <- hashFinish ctx
    c_blake3Free ctx
    return r
{-# NOINLINE hashBytes #-}

-- | 流式计算本地文件 BLAKE3 哈希（hex 字符串），内存 O(1)
--
--   旧实现是 @BS.readFile@ 后再算：1 GB 文件就是 1 GB 常驻。
hashFile :: FilePath -> IO String
hashFile fp = bracket (openBinaryFile fp ReadMode) hClose $ \h -> do
    sz <- hFileSize h
    (hsh, n) <- copyExactlyHash h Nothing sz
    -- 'pump' 吞掉读异常以保持传输帧对齐；文件哈希不允许这样：
    -- 读不满（读错误 / 提前 EOF / 文件被截短）必须当失败上报，不能拿
    -- 部分内容的哈希当完整文件的哈希。
    when (n /= sz) $
        ioError (userError ("hashFile: short read on " ++ fp
                            ++ " (" ++ show n ++ "/" ++ show sz ++ " bytes)"))
    return hsh

-- | 并行计算一组文件的 BLAKE3，使用有界 worker 池。
--
--   * worker 数 = @min capabilities 文件数@（至少 1），由 RTS 的 @-N@ 决定
--     实际可用 capability 数；固定池避免同时打开过多文件句柄。
--   * 失败即中断：任一文件打开/读取失败，立即停止派发新任务，等在飞任务
--     结束后返回第一个失败（输入下标 + 异常）。调用方必须中止，不能把
--     “拿不到哈希”当成“内容不同”。
--   * 全部成功时返回与输入同序、等长的哈希列表。
hashFiles :: [FilePath] -> IO (Either (Int, IOException) [String])
hashFiles files
    | null files = return (Right [])
    | otherwise = do
        caps <- getNumCapabilities
        let n = max 1 (min caps (length files))
        queue   <- newMVar (zip [0 :: Int ..] files)
        results <- newMVar []
        failure <- newMVar Nothing
        workers <- forM [1 .. n] $ \_ -> do
            done <- newEmptyMVar
            _ <- forkIO $ do
                let loop = do
                        mFail <- readMVar failure
                        case mFail of
                            Just _  -> return ()
                            Nothing -> do
                                mTask <- modifyMVar queue $ \q -> case q of
                                    []            -> return ([], Nothing)
                                    (i, f) : rest -> return (rest, Just (i, f))
                                case mTask of
                                    Nothing -> return ()
                                    Just (i, f) -> do
                                        r <- try (hashFile f) :: IO (Either IOException String)
                                        case r of
                                            Right h -> do
                                                modifyMVar_ results (return . ((i, h) :))
                                                loop
                                            Left e -> do
                                                modifyMVar_ failure $ \cur ->
                                                    return $ case cur of
                                                        Nothing -> Just (i, e)
                                                        Just _  -> cur
                                                -- 清空队列，让其它 worker 不再领取新任务
                                                modifyMVar_ queue (return . const [])
                loop `finally` putMVar done ()
            return done
        mapM_ takeMVar workers
        mfail <- readMVar failure
        case mfail of
            Just (i, e) -> return (Left (i, e))
            Nothing -> do
                rs <- takeMVar results
                return (Right (map snd (sortOn fst rs)))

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
--   'removeQuietly'。临时文件一经创建就在 'Tmp' 登记，进程被信号打断时由
--   顶层收尾统一删除。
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

-- | 删一个文件并注销登记（清理临时文件用），不存在/失败都静默
removeQuietly :: FilePath -> IO ()
removeQuietly fp = do
    Tmp.unregisterTemp fp
    removeFile fp `catch` handler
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
        Tmp.unregisterTemp tmpPath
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
                            Tmp.unregisterTemp tmpPath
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

-- | 把本端已有的文件改名成新名字（重命名检测的落地），并设好目标属性。
--
--   与写文件 / 删文件同一套路径透明度：末端是链接时作用于它指向的真实文件
--   （链接本身留下）。目标必须不存在 —— @rename(2)@ 会静默覆盖已存在的文件，
--   而扫描之后才出现的东西不能被吃掉。
renameFileVerified
    :: FilePath    -- ^ 源（本端已有）
    -> FilePath    -- ^ 目标（本端将出现）
    -> Int         -- ^ 目标 mode
    -> Integer     -- ^ 目标 mtime（epoch 秒）
    -> IO (Either String ())
renameFileVerified srcPath dstPath mode_ mtime_ = do
    src <- resolveLeafLink srcPath
    dst <- resolveLeafLink dstPath
    exists <- doesFileExist dst
    if exists
        then return $ Left "rename target already exists; target untouched"
        else do
            mk <- ensureDirChain (takeDirectory dst)
            case mk of
                Left e -> return (Left e)
                Right () -> do
                    r <- try (renameFile src dst)
                    case r of
                        Left e -> return $ Left ("cannot rename: " ++ show (e :: IOException))
                        Right () -> do
                            setFileMode dst (fromIntegral mode_)
                            setFileTimes dst (fromIntegral mtime_) (fromIntegral mtime_)
                            return (Right ())

-- ============================================================================
-- GETIGNORE — 通过 helper 协议读取远端 ignore 元信息
-- ============================================================================

-- | 通过 helper 协议读取远端 ignore 文件元信息（用于跨端比较）
--
--   协议：GETIGNORE
--   文件存在：OK <mtime> <mode> <blake3hex>
--   文件不存在：OK -
--   返回 @(mtime, mode, blake3hex)@；文件不存在返回 @Nothing@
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
--   **不用临时文件 + rename**（用户 2026-12-12 定）：链接只是一次 @symlink(2)@，
--   没有“写了一半”的中间态；@rename@ 覆盖非空目录还会失败。所以就是一次
--   @createSymbolicLink@，直接落在目标名上。
--
--   **不预判路径上是什么**：只有“已经是一条链接”需要先 unlink
--   （否则 @symlink(2)@ 必然 @EEXIST@，那是同一逻辑条目的“换指向”）。
--   其余情况交给内核：路径上是真实文件/目录 → @EEXIST@ → 转成 @Left@。
--   链接没同步上就不能进文件阶段，不需要在这里替内核做类型判断。
--
--   三步系统调用包在同一个 @try@ 里：失败一律变成 @Left@，不会以异常
--   形式炸穿调用方而绕过闸门。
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
    -> String         -- ^ 期望的 BLAKE3（指向字符串的哈希）
    -> IO (Either String ())
writeLinkVerified root path targetBytes _mode mtime_ expectedHash = do
    rootExists <- doesDirectoryExist root
    if not rootExists
        then return $ Left ("sync root does not exist: " ++ root)
        else do
            let dir = takeDirectory path
            mk <- ensureDirChain dir
            case mk of
                Left e -> return $ Left e
                Right () -> do
                    gate <- prepareLinkSlot path
                    case gate of
                        Left e -> return $ Left e
                        Right () -> do
                            r <- try (do
                                    createSymbolicLink (linkTargetPath targetBytes) path
                                    setSymbolicLinkTimesHiRes path
                                        (fromIntegral mtime_) (fromIntegral mtime_)
                                    back <- readLinkContent path
                                    return (hashBytes back == expectedHash))
                            case r of
                                Left e -> return $ Left ("cannot create symlink " ++ path
                                                         ++ ": " ++ show (e :: IOException))
                                Right True -> return (Right ())
                                Right False -> do
                                    ignoreIO (removeLink path)
                                    return $ Left
                                        "verification failed after write; link removed"

-- | 为链接腾位置：只做“已是链接 → unlink”这一件事，其余交给 @symlink(2)@。
prepareLinkSlot :: FilePath -> IO (Either String ())
prepareLinkSlot path = do
    st <- (try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus))
    case st of
        Left _ -> return (Right ())          -- 不存在：直接建
        Right s
            | isSymbolicLink s -> do
                r <- (try (removeLink path) :: IO (Either IOException ()))
                return $ either (Left . describe) (const (Right ())) r
            | otherwise -> return (Right ())   -- 挡路就让 symlink(2) 报 EEXIST
  where
    describe :: IOException -> String
    describe e = "cannot replace " ++ path ++ ": " ++ show e
