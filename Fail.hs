module Fail (fatal) where

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | 致命错误：打一行可读信息到 stderr，然后以非零码退出。
--
--   替代裸 'error' —— 后者会附带 @HasCallStack backtrace@，对一个命令行工具
--   来说纯属噪音（用户只想知道"哪里错了"，不想看内部调用栈）。
--
--   适用面：**程序无法继续**的场合（状态文件损坏、协议失配、远端命令失败）。
--   能被调用方处理并继续的错误应当返回 @Left@，不要用这个。
--
--   注意：本函数**不做异常**，所以 'Control.Exception.try' 抓不到它。
--   需要"捕获后降级处理"的地方（例如 repo 写失败只提示不中断）必须继续
--   使用 'error'/'throwIO'。
fatal :: String -> IO a
fatal msg = do
    hPutStrLn stderr ("Error: " ++ msg)
    exitFailure
