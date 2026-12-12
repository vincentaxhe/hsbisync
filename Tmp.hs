-- | 临时文件的命名约定 + 在飞登记表 —— 起名、独占创建、以及退出前清理。
--
--   为什么还需要一个模块：原子写入（先写临时文件、校验通过再 rename 到目标名）是
--   不可省的；而临时文件名必须**可识别**，否则中断留下的残骸和真人文件无法区分，
--   你既没法用一条 ignore 规则排除它，也没法用一条 find 手工清掉它。
--
--   **清理约定**：只要进程还能执行代码（Ctrl-C、SIGTERM、SIGHUP / ssh 断线），
--   本进程创建的临时文件就会被清掉。做法不是在每个写入点手写清理 ——
--   异步异常会从任意一行穿出去，逐个包 'bracket' 总会漏 —— 而是：
--
--   * 'createTemp' 创建即登记（记下文件名）；
--   * 正常提交（rename）或放弃（删除）时注销；
--   * 顶层异常处理（Main.topLevelCleanup）调用 'cleanupTemps' 把剩下的删掉。
--
--   传输是串行的（'Exe' 里同一时刻只有一个文件在传），登记表里通常只有 0 或 1 个
--   名字。只清**本进程登记的**文件，绝不按通配符扫目录，所以同一目录里另一个
--   hsbisync 正在写的文件不会被误删。
--
--   @kill -9@ / 断电仍然无法清理 —— 那种残骸还是手工清：
--         find <root> -name '.hsbisync-tmp*' -delete
--
--   生成的名字形如 @.hsbisync-tmp\<pid\>-\<n\>.tmp@：隐藏文件、固定前缀、
--   pid 与序号由 'openTempFile' 填（天然唯一，多进程并发写同一目录也不会撞名）。
module Tmp
    ( createTemp
    , unregisterTemp
    , cleanupTemps
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (IOException, mask_, try)
import Control.Monad (filterM)
import System.Directory (removeFile)
import System.IO (Handle, hSetBinaryMode, openTempFile)
import System.IO.Unsafe (unsafePerformIO)

-- | 公共前缀（隐藏文件，不会跟真人文件撞名）
tmpPrefix :: String
tmpPrefix = ".hsbisync-tmp"

-- | 后缀
tmpSuffix :: String
tmpSuffix = ".tmp"

-- | 交给 'openTempFile' 的模板：生成名 = @前缀 ++ \<本进程 pid\> ++ "-" ++ \<序号\> ++ 后缀@
tmpTemplate :: String
tmpTemplate = tmpPrefix ++ tmpSuffix

-- ============================================================================
-- 在飞登记表
--
--   进程级状态，跨线程可读（第 4 步会并发读两端状态），MVar 保证安全。
--   不登记 handle：退出前只需让文件名消失；未关闭的句柄随进程退出由内核收掉。
-- ============================================================================

-- | 还没提交的临时文件（通常 0 或 1 个）
inflight :: MVar [FilePath]
inflight = unsafePerformIO (newMVar [])
{-# NOINLINE inflight #-}

-- | 原子创建临时文件（@O_EXCL@：同名已存在时 openTempFile 会自己换名字重试），
--   并立即登记。属性（mode/mtime）由调用方在 rename 之前设好。
--
--   'mask_' 保证“创建成功”与“登记完成”之间不会被异步异常切开。
createTemp :: FilePath -> IO (FilePath, Handle)
createTemp dir = mask_ $ do
    (path, h) <- openTempFile dir tmpTemplate
    hSetBinaryMode h True
    modifyMVar_ inflight (return . (path :))
    return (path, h)

-- | 注销一个临时文件：已经提交（rename）或已经删掉时调用。
--   注销不存在的条目是无操作，重复调用安全。
unregisterTemp :: FilePath -> IO ()
unregisterTemp path =
    modifyMVar_ inflight (return . filter (/= path))

-- | 清掉所有还没提交的临时文件，返回**实际删掉**的个数。
--
--   调用点只有一个：'Main.topLevelCleanup'（任何异常逃到顶层时）。
cleanupTemps :: IO Int
cleanupTemps = mask_ $ do
    paths <- modifyMVar inflight $ \ps -> return ([], ps)
    deleted <- filterM removeIfExists paths
    return (length deleted)

-- | 删除一个文件，成功返回 True；不存在/失败返回 False（清理路径不该再抛）
removeIfExists :: FilePath -> IO Bool
removeIfExists p = do
    r <- try (removeFile p)
    return $ case (r :: Either IOException ()) of
        Right () -> True
        Left _   -> False
