# 扫描性能：下一步（getdents64 + d_type）

状态：**未实现**。本文档记录已完成的部分、剩余瓶颈、以及下一步的设计。
写于 0.4.2，给后续接手的人（或未来的自己）用。

## 已经做完的（0.4.2）

扫描一个文件原本要两次内核调用：

```haskell
-- classifyEntry（旧）
lst <- getSymbolicLinkStatus path   -- 第 1 次 lstat，拿到 FileStatus
| otherwise -> return FileEntry     -- st 里有 size/mtime，被丢掉

-- currentStateWith（旧）
sts <- mapM (statRel root) ...      -- 第 2 次，逐条重查
```

现在 `classifyEntry :: Int -> FilePath -> IO (EntryKind, Maybe FileStatus)`
把已取到的 stat 一并返回，`ScanResult.srFiles` 改成
`[(FilePath, FileStatus)]`，`currentStateWith` 直接构造 `FileState`。
**每个文件省掉一次 lstat。**

同时 `makeRelative` 的调用从每条目 2 次降到 1 次（复用 `relPaths`）。

## 剩余瓶颈：每个条目仍要一次 lstat

`listDirectory`（`System.Directory`）只返回文件名，不带类型。所以要判断
是文件、目录、还是链接，必须对**每个条目**调 `lstat`。树里 2 万个条目
就是 2 万次系统调用——这是当前扫描的主要成本。

## 为什么 FFI 有收益，而 C 重写 lstat 没有

- `System.Posix.Files.getFileStatus` / `getSymbolicLinkStatus` 已经是
  `unsafe` FFI 对 `stat`/`lstat` 的薄包装，自己写 C 再包一层不会更快。
- 真正的收益在 **`getdents64` 的 `d_type` 字段**：Linux 的目录项结构里
  自带类型（`DT_REG` / `DT_DIR` / `DT_LNK` / `DT_UNKNOWN`），读目录时
  就能拿到，**不需要 lstat**。

方向：自己调 `getdents64` 遍历目录，靠 `d_type` 分类；只有 `DT_UNKNOWN`
（少见，出现在某些文件系统上）才回退 lstat。

## 设计要点（如果要做）

### 1. 需要的 C 侧

```c
// 不是自己实现 opendir/readdir，直接用 syscall 层的 getdents64
struct linux_dirent64 {
    ino64_t        d_ino;
    off64_t        d_off;
    unsigned short d_reclen;
    unsigned char  d_type;
    char           d_name[];
};
```

FFI 声明大致：

```haskell
foreign import ccall unsafe "getdents64"
    c_getdents64 :: CInt -> Ptr Word8 -> CSize -> IO CSsize
```

目录仍需 `open(2)` 拿 fd（`O_RDONLY | O_DIRECTORY | O_CLOEXEC`）。

### 2. 必须处理的坑

- **缓冲区解析**：`getdents64` 返回的是变长记录，要按 `d_reclen` 逐条
  前进；`d_name` 是 NUL 结尾变长字段。越界读会崩溃，必须严格校验
  `d_reclen` 与剩余长度。
- **`d_type == DT_UNKNOWN`**：回退 lstat，不能当成错误。
- **文件名编码**：项目用 `System.OsPath`（`encodeFS`/`decodeFS`）。
  从 C 缓冲区拿到的原始字节要按当前 `FilePath` 编码解码，不能假设 UTF-8。
  见 `State.hs` 里现有的 `encodeFS` 用法。
- **`.` 与 `..`**：必须跳过。
- **原子性**：`getdents64` 遍历期间目录变化（条目增删）是正常现象，
  现有代码已经有 `SkipEntry`（扫描期间消失）的处理，要保持一致。
- **缓冲区大小**：太小会频繁系统调用，太大浪费内存。常见做法 32KB。

### 3. 与现有结构的接口

`scanRelFrom` 目前是：

```haskell
entries <- listDirectory dir
let fullPaths = [dir </> e | e <- visible]
kinds <- mapM (classifyEntry (depth + 1)) fullPaths
```

替换成一次 `readDirTyped :: FilePath -> IO [(FileName, Maybe EntryType)]`，
返回 `Nothing` 表示 `DT_UNKNOWN` 需要 lstat 补齐。这样 `classifyEntry`
只在必要时被调用。

### 4. 保留纯 Haskell 回退

跨平台（macOS 用 `getdirentries`，接口不同）和陌生文件系统上都可能
出问题。建议：

- 用一个模块 `FastDir` 封装，导出和原来的调用形态一致的 API
- 默认走 `getdents64`，通过环境变量或编译期 flag 可以关掉
- 关掉时退回现在的 `listDirectory` + `classifyEntry` 路径

## 验证方法

改动前后各扫一次同一棵大树，比较：

1. `strace -c -f ./hsbisync sync p A B` 里的 `lstat`/`newfstatat` 次数
   —— 这是最直接的指标，应当接近 0
2. 总耗时
3. 结果必须逐字节一致：两次的 `state` 文件 diff 为空

现有的回归脚本（`/tmp/rg_all.sh`、`/tmp/v_depth.sh`，如果还在）覆盖
polyrepo 展开、内层链接保留、`added`/`link_added` 不交叉等行为，
FFI 改完必须全过。

## 优先级判断

如果实际使用中扫描不是瓶颈（比如网络传输占大头），这项可以不急。
真正的收益只有在"大目录树 + 本地快盘 + 频繁增量扫描"时才明显。

建议先量一次：在一棵 5 万文件的树上跑 `sync`，看 [4/6] Reading states
这一步占总时间的比例。**低于 20% 就别做 FFI**——引入 C 绑定带来的
维护成本（跨平台、内存安全、编码）不划算。
