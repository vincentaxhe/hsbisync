# 软链接同步的设计约定

这份文档记录 hsbisync 处理软链接的三条核心约定。改动同步逻辑前请先读它：
过去几版（0.4.0~0.4.2）正是在这里跑偏，导致「磁盘上明明是链接，却反复要求传输、
执行时又覆盖不了」的故障。

## 总览：两个阶段，各管各的

同步分两段，**不要混为一谈**：

```
[3/6] Syncing symlinks ...   链接阶段：只同步「链接」这条目录项本身
[4/6] Reading states ...     文件阶段：路径对链接透明，把内容当普通文件同步
```

两者不冲突，因为作用对象不同：

- 链接阶段改的是**链接名**（`unlink` + `symlink`）；
- 文件阶段写的是**链接指向的文件**（经 `resolveLeafLink` 解析后落盘）。

链接下的内容从来不由链接阶段负责，链接本身也从来不由文件阶段负责。

## 一、链接阶段：链接就是一个条目

链接阶段把每条软链接当成「内容 = 指向字符串」的条目，和文件走**完全相同**的
diff / 冲突消解 / 传输算法：

- 比较键：`size = st_size`（指向字符串长度）+ 链接自身 mtime，用 `lstat`，不跟随。
- **不分深度**：第一层、深层一视同仁，都记一条（`State.scanLinksWith`）。
- 目录链接**不递归进去**：链接下的内容不归它管。
- 落地：一次 `createSymbolicLink`，**不用临时文件 + rename**
  （`Write.writeLinkVerified`）。原因是链接没有「写了一半」的中间状态，
  `rename` 换不到原子性好处，而 `rename` 覆盖非空目录还会失败。
- **不预判路径上是什么**：只有「已经是链接」才先 `unlink`（那是换指向）。
  路径上是真实文件/目录时不预清，让 `symlink(2)` 自己撞 `EEXIST`，转成错误上报。
- 失败即失败：链接没同步上就返回 `False`，**闸门关闭，不进入文件阶段**。

被否决的做法（不要再引入）：把「另一端路径上有东西」当成「链接被真实内容替换」
去还原。那个判据分不清「真实占位」和「对端同款链接」，会让已同步的链接每轮都被
要求传输。

## 二、文件阶段扫描：链接对路径透明

文件阶段**完全不关心盘上是链接还是真实节点**，只看路径上的内容：

- `State.classifyEntry` 用 `getFileStatus`（**stat 跟随**）分类：
  - 指向目录的链接 → 当目录，递归进去；
  - 指向文件的链接 → 当普通文件，size/mtime 取自目标；
  - 悬空链接（目标不存在）→ 跳过，没有内容可比。
- 进入链接后得到的一切都当**普通文件原样复制**，不检查指向是否破坏。
- 扫描出的路径不会穿过任何链接做特殊标记，读、写、删都走同一套路径解析。

这意味着：两端各自链接指向哪里不重要，文件阶段只按「相对路径 + 内容」收敛。
两个链接指向不同的目录时，链接阶段判它们已同步（size/mtime 相同），文件阶段
把各自目标里的内容按路径同步过去 —— 这是预期行为，不是 bug。

被否决的做法：按相对深度分治（第一层展开、深层保留为链接）。它让文件阶段去
判断「是不是链接」，结果链接被当成真实内容要求传输，而落地又被链接阶段拒绝，
来回拉扯。

## 三、路径透明：读写删都穿透，但保留链接本身

路径解析集中在 `Write.resolveLeafLink`：只解析**末端**链接，父目录不动。

| 操作 | 行为 |
| --- | --- |
| 读内容 | `State.statRel` 走 `getFileStatus`（跟随） |
| 写文件 | `openTargetTemp` 先 `resolveLeafLink`，写到目标，**保留链接本身** |
| 删文件 | `removeFileSafe` 先 `resolveLeafLink`，删目标是链接指向的真实文件 |
| 建目录 | `ensureDirChain` 遇到悬空链接时，把它指向的目录建出来 |

关键点：写文件用临时文件 + `rename` 提交时，临时文件必须建在**解析后目标**的
目录里，`rename` 的目标是解析后的真实路径。若直接 `rename` 到链接名，
`rename(2)` 会把链接本身替换成真实文件 —— 链接就丢了。

## 四、守住的不变量

1. 文件阶段扫出的集合里**不含**「链接」这条目录项；链接阶段扫出的集合里
   **不含**链接下的内容。
2. 链接阶段的任何动作失败，都不能进入文件阶段；文件阶段不设闸门（它是最后一步）。
3. 写文件永远不破坏末端链接；改链接永远只动链接名。
4. 新旧基线迁移时，若旧基线里有「链接展开产物」的条目，要作废而不是传播删除
   （见 `Exe.discardLocal`）。
5. **条目名一律用严格 `ByteString`，不要用 `FilePath`（= String）当键**。
   `FileState.filename` 就是 `ByteString`。Map/Set 的键比较因此是 memcmp；
   换回 String 会让同步计算慢一个量级（实测 115 万条基线：ByteString 8.5 秒，
   String 150 秒）。
   只在**边界**转回路径：读写文件、拼路径、打印给用户时，用
   `State.filenamePath` / `State.nameToPath`；反向用 `State.pathToName`。
   不要在热路径上 `T.unpack` / `T.pack` 往返。

## 代码索引

- 名字与路径互转：`State.pathToName`（构建时）、`State.nameToPath`（使用时）、
  `State.filenamePath`（从 `FileState` 取路径）

- 分类与扫描：`State.classifyEntry`、`State.scanRelFrom`、`State.scanLinksWith`
- 链接条目元信息：`State.statLinkRel`（lstat）
- 文件条目元信息：`State.statRel`（stat 跟随）
- 链接落地：`Write.writeLinkVerified`、`Write.prepareLinkSlot`
- 路径解析：`Write.resolveLeafLink`、`Write.openTargetTemp`、`Write.removeFileSafe`、
  `Write.ensureDirChain`
- 闸门：`Exe.syncLinkPhase`、`Exe.runSync` 阶段 3
