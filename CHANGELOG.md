# 变更日志

> 各版本的**破坏性变更**与**迁移方法**，按版本倒序排列。
> 开发过程与逐条任务记录见 [task.md](task.md)，发布核对见其末尾的「发布结果」。

## 0.9.4

**词法器三处修复，无 API 变更。**

- 非法 Rune 不再让词法器零进度：`nextToken()` 末级分派对未认领字符零消费，
  `tokenize()` 永不 EOF —— 输入一个 `|` 会直接挂住
- 空白按 Unicode White_Space 判定：全角空格 U+3000、NBSP U+00A0、U+2028 / U+2029、
  U+0085 不再被当成「非法字符」；非法字符的报错补上码点（`U+007C`）
- 插值字符串以转义开头（`#"\n"`）不再抛 `index: -1`

## 0.9.3

**词法器支持科学计数法**（`1e-3` / `1.5E+2`），无 API 变更。带指数的一律按浮点解析。

## 0.9.2

**修 `CapabilityContext.invoke` 的配置快照过期**：域里回调的 Lisp 代码用的是装配时
快照的宿主配置，`withCsv()` 排在 `withBytecodeCompiler()` 之前时 `decompiler` 还是
`None`，回调在字节码后端永远调不动。改成每次调用前刷新。无 API 变更。

## 0.9.1

**修一个 0.9.0 的缺陷，无 API 变更。**

字节码后端不支持外部值参与算术：AST 侧 `+ - * /` 走 `NativeFunc`、能按
`LispExternalArithmetic` 分派，但字节码把它们编成 `OP_ADD` / `OP_SUB` / `OP_MUL` /
`OP_DIV` 指令，VM 里这些指令只认 `Int` / `Float`，于是同一段 `(+ arr arr)` 在
AST 下能算、在字节码下报 `+: expected a number`。

VM 的四个算术操作码现在遇到非数值组合时回退到 `BuiltinFunctions.dispatchArith`，
与 AST 共用同一份分派逻辑。

**教训**：外部值分派横跨 AST / 字节码 / JIT 三条路径，0.9.0 的分派测试只在 AST 上跑，
漏掉了另外两条。已补 `ExternalDispatchAllBackendsTest`（三后端各跑一遍算术、归约、
逐元素分派）。

## 0.9.0

**无破坏性变更**（只增不改），但有一处**行为收紧**值得注意：

- **标量数学函数补齐**：`sin` / `cos` / `tan` / `asin` / `acos` / `atan` / `exp` /
  `log` / `log10` / `sqrt` / `cbrt` / `pow` / `hypot` 十三个，外加 `abs` / `floor` /
  `ceil` / `sign`。此前 `arithmetic` 域只有 `+ - * / mod round min max sum product`
- **外部值分派协议扩到 8 个接口**：新增 `LispExternalArithmetic`（`+ - * /`）、
  `LispExternalReducible`（`sum/product/max/min`）、`LispExternalElementwise`
  （一元数学函数）。外部模块（如 NDArray）实现哪个接口就自动获得哪档内建支持

行为收紧的两处：

- **`(- x)` 对非数值不再静默返回 `nil`**，改为报 `TypeError`。此前 `(- "abc")`
  会安静地得到一个 `nil`，看起来像算成功了
- **`sum` / `product` / `max` / `min` 遇到外部值若实现方拒绝归约（如空数组求 `max`），
  报 `TypeError` 而不是返回 `nil` 或 `0`**

数学函数的两个约定：

- **结果恒为浮点**（整型入参先转 `Float64`），除了 `abs` / `floor` / `ceil` / `sign`
  保留入参量纲 —— `(floor 3.7)` 返回整数 `3`，好让它能直接当下标用
- **定义域外不抛异常**，返回 `nan` / `-inf` 让它在算式里传播：`(log 0)` => `-inf`，
  `(sqrt -1)` => `nan`

## 0.8.0

新增两个能力，**无破坏性变更**（API 只增不改）：

- **HTTP 服务端**（新模块 `ystyle::xisp_httpd`）：`httpd-listen` 等四个符号，基于
  [tachyon](https://atomgit.com/ystyle/tachyon)（**零 stdx**，宿主只要加个依赖）
- **JSON 序列化**：`ystyle::xisp_json` 新增 `cangjie::json-dump`

顺带修了三个既有缺陷（都在扩展域/并发这条线上）：

- **编译闭包跨求值器调不通** —— 字节码后端下 `Closure` 存的是 VM 内部函数 id，
  子线程/子求值器调用会报 `AST: closure without bytecode backend`。`spawn` 原先也会撞
- **扩展域拿不到「继承配置」的求值器** —— 域里回调的 Lisp 代码会绕过宿主的沙箱策略
- **域装配的配置快照会过期** —— `withHttpd()` 排在 `withBytecodeCompiler()` 之前时，
  子求值器永久缺后端

## 0.7.0

新增并发、JSON、HTTP 三个能力。**升级到 0.7.0 要改两处**：

| 变更 | 影响 | 怎么改 |
|---|---|---|
| `ErrorType` 新增 `NetworkError` | 宿主侧对 `ErrorType` 的 `match` 变为非穷尽 | 补 `case NetworkError =>`。编译器逐处报 `non-exhaustive patterns`；`repl` 里那份手写映射已改用 `ErrorType.name()` |
| 新增能力域 `async` | 域数 13 → 14 | 用 `presetFull()` / `presetPure()` 的宿主**无需改动**（`async` 属 `hostPolicy`，被 `presetPure` 排除） |

新增能力：

- **并发**（核心内置，零外部依赖）：`spawn` + `Future`，共享环境、协作式取消
- **JSON**（可选模块 `ystyle::xisp_json`）：`cangjie::json-get` 等四个符号
- **HTTP**（可选模块 `ystyle::xisp_net`）：`cangjie::http-get` 等八个符号，域名白名单沙箱

## 0.6.0

把语言核心收敛到「**R5RS 级符号分层**」：每个符号现在都明确属于四层之一，
并且除语言原语与求值器必须拦截的那几个形式外，**都可以被宿主或用户顶掉**。

| 变更 | 影响 | 怎么改 |
|---|---|---|
| `LispValue` 新增 `External(LispExternal)` 变体 | 宿主侧对 `LispValue` 的 `match` 变为非穷尽 | 补 `case External(_) => …`。**编译器会逐处报 `non-exhaustive patterns`**，不会漏；不实现能力接口时它会退化为"不支持"，不会静默成功 |
| **错误一律中止求值链** | 此前多处会**静默吞掉**错误值（`begin` / `define` / `set!` / `let` / `match` / 算术 / 函数头位置…），现在一律中止 | 依赖"出错后继续"的脚本要显式处理。绑定初值出错**不再建立绑定** |
| 内置域重新划分 | `print` 域拆成 `string`（纯计算）与 `print`（`hostPolicy`）；`logic` 拆成 `logic` 与 `predicates`；新增 `aliases` 域 | 只用 `LispInterpreter([...])` 默认装配或 `presetFull()` / `presetPure()` 的宿主**无需改动**；手写域列表的要看 `docs-site/integration/options.md` 的域表 |

## 0.6.0 新增能力

- **装配档位**：`withLevel(XispLevel.Expr | Pure | Script)` —— 选一档而不是逐个挑域
  （`Expr` 纯计算无宏无输出、`Pure` 加宏包、`Script` 全量 + 标准库）
- **能力域装配**：`LispCapability` + `CapabilityContext`（`register` / `registerType` /
  `invoke` / `evalSource` / `isInterrupted`）、`withDomains` / `withPreset`
- **外部值接缝**：`LispValue.External` + 5 个能力接口（`LispExternal` /
  `…Equatable` / `…Indexable` / `…Comparable` / `…Callable`），`length` / `nth` / `=` /
  `<` / `str` / `type-of` / 调用形式全部按能力接口分派
- **新内建**：`gensym`（非卫生宏的唯一符号来源）、`nth`、`string-length`、
  `external?`、`external-type`
- **②类符号成为一等值**：`(procedure? map)` / `filter` / `reduce` / `apply` / `eval` /
  `->` / `for-each` 均为 `true`，且既可在调用位置走求值器快速路径，也可作为值传递
- **可替换**：`(define map (lambda (f l) 'mine))` 之后调用走用户实现（②类也能被顶掉）
