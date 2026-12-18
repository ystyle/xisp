# Xisp 任务清单

> 仓颉嵌入式 Lisp 脚本语言 - 开发进度管理

---

## 📊 总体进度

- ✅ M1: 核心 Lisp 解释器 (MVP)
- ✅ M2: 仓颉互操作桥接
- ✅ M3: 现代化语法扩展
- ✅ M3.5: 模块系统基础
- 🚧 M4: 高级特性和完善
- ✅ M4.9: ModuleSource 模块数据源抽象
- ✅ M5: 工作区化拆分（阶段 1）
- ✅ M6: 字节码后端拆分（阶段 2）
- ✅ M14: 桥接反向调用与命名空间统一
- ✅ M15: 设计文档拆分（工作区化 / 能力域 / 科学计算族）
- ✅ M16: 符号分层实测 + 两级装配模型
- ✅ M17: 分层目标澄清 —— 可替换
- ✅ M18: 能力域文档按「可替换」重构
- ✅ M19: R5RS 级符号分层重构（gensym / 编译前宏展开 / ①收敛 / 域装配 / 宏包）
- ✅ M20: 兼容性修复 + 接缝 0e / 3 / 4
- ✅ M21: 错误传播语义统一 + 三后端差分闸门
- ✅ M22: 收尾审计（5 个「看起来在跑、实际没跑」的东西）
- ✅ M23: 域装配 5 处缺陷订正 + 两档装配收敛
- ✅ M24: 装配档位 XispLevel（Expr / Pure / Script）
- ✅ M26: 三份设计文档（JSON / 异步 / 网络）
- ✅ M27: JSON 能力落地（新成员 xisp_json）
- ✅ M28: 异步能力落地（spawn + Future）
- ✅ M29: 网络能力落地（新成员 xisp_net）
- ✅ M30: 发版 0.7.0（并发 / JSON / HTTP 客户端）
- ✅ M31: HTTP 服务端（新成员 xisp_httpd，基于 tachyon）
- ✅ M32: JSON 序列化（json-dump）
- ✅ M33: 发版 0.8.0（HTTP 服务端 + JSON 序列化）
- ✅ M39: 错误恢复（`attempt` / `attempt-or`）+ 补齐 core 域 `ctx.invoke` 的 provider
- ✅ M40: 循环形式 `while` / `dotimes` + 高阶函数支持 `LispExternalIndexable`
- ✅ M41: 发版 0.9.5 + GitHub Release 工作流（分发 CLI 二进制）
- ✅ M42: Windows 构建链路（交叉编译脚本 + 三平台 CI + 文档）
- ✅ M43: Windows 输入编码修复（GBK 输入不再崩 REPL）
- ✅ M44: POSIX readKey 跨 64 字节缓冲边界的 UTF-8 拆字修复
- ✅ M45: POSIX readKey 独立 Esc 被阻塞吞掉（Esc 退不出 TUI / 与后续键拼成 Alt+x）修复

---

## M1: 核心 Lisp 解释器 (MVP) ✅

- [x] 解析和求值 S-表达式
- [x] 核心特殊形式（define, lambda, if, quote, let）
- [x] 闭包和词法作用域
- [x] REPL 交互
- [x] 核心测试套件（183个测试全部通过）

**完成时间**: 2026-01-21

---

## M2: 仓颉互操作桥接 ✅

- [x] Lisp → 仓颉函数调用
- [x] 仓颉 → Lisp 函数调用 ✅ 已完成 (2026-01-28)
- [x] std.io 桥接
- [x] std.fs 桥接
- [x] LispInterpreter API
- [x] 桥接层文档

**完成时间**: 2026-01-28

---

## M3: 现代化语法扩展 ✅

- [x] 解构绑定
- [x] 管道操作符 (->)
- [x] 向量字面量 []
- [x] 哈希映射字面量 {}
- [x] 哈希集合字面量 #{}
- [x] 字符串插值 #"{}"
- [x] 高阶函数 (map/filter/reduce)

**完成时间**: 2026-01-22

---

## M3.5: 模块系统 ✅

- [x] 模块命名空间 (组织名::包名)
- [x] 模块元数据 (module.lisp)
- [x] 模块加载和注册
- [x] 依赖解析
- [x] 相对路径导入 (./local.lisp)
- [x] 绝对路径导入 (org::module)
- [x] 符号导出 (export)
- [x] 模块系统测试（183个测试通过）

**完成时间**: 2026-01-24

---

## M4: 高级特性和完善 🚧

### 4.1 可变参数和宏系统 ✅
- [x] lambda 可变参数 (. rest 和 &rest rest)
- [x] define 函数可变参数
- [x] ,@ (comma-at) 拼接功能
- [x] eval 特殊形式
- [x] macroexpand 返回语法树
- [x] 宏的纯可变参数 bug（bindMacroParams 修复） ✅ 已修复 (2026-01-27)

### 4.2 文件和脚本支持 ✅
- [x] evalFile 实现（通过 runScript + evalMultiple）
- [x] CLI 脚本运行参数（-c 执行代码、直接运行 .lisp 文件）
- [x] shebang 支持（Lexer 忽略 #! 行）

### 4.3 HashMap 解构和模式匹配 ✅
- [x] HashMap 解构：`(let [{:key1 var1 :key2 var2} hashmap-value] ...)`
- [x] match HashMap 模式匹配：`(match value {:key1 var1 :key2 var2} result)`

### 4.4 模块系统（已完成）

> 当前模块系统设计已完善：
> ✅ 绝对导入 `(import org::module)`
> ✅ 相对导入 `(import "./file.lisp")` `(import "./package")`
> ✅ 模块元数据 `module.lisp`
> ✅ 符号导出 `(export ...)`
> ✅ 依赖管理 `(dependencies ...)`
> ✅ 搜索路径 `XISP_PATH`
> ✅ 版本管理（精确版本 + @版本号 目录）
> ✅ 目录版本管理 `org/module@0.1.0/`
>
> 版本管理说明：
> - 采用精确版本匹配，避免复杂依赖解析
> - 通过 @版本号 目录实现多版本共存
> - 使用 latest 标记获取默认版本
> - 不支持版本范围语法（^, ~, >=, <=），保持简单

### 4.5 异步支持 ✅
> 设计 → [`docs/plans/2026-11-17-async-design.md`](docs/plans/2026-11-17-async-design.md)（已实施，见 M28）

**前置改造（已完成）**
- [x] `ArithVersionCell` 原子化（`AtomicInt64` + `bump()`，不提供 setter —— 唯一修改入口就是原子的）
- [x] `Environment.bindings` 懒分配读写锁（`shareAcrossThreads()`；未 spawn 时零开销）
- [x] 子线程禁用 JIT **与 BC**（`BytecodeVM` 有 3 个类级 static，且 `Closure` 里存 VM 内部 id，跨线程不成立）

**功能（已完成）**
- [x] `spawn` 特殊形式（②类求值器拦截，实参在新线程求值）
- [x] Future 操作：`future-get` / 带超时 / `future-try-get` / `future-done?` / `future-pending?` / `future-cancel` / `future-ok?` / `future-error` / `future-cancel`
- [x] 线程工具（经 `Thread.currentThread.hasPendingCancellation` 接入既有协作式中断）
- [x] `spawn` 在字节码后端回退 AST（**不需要特化** —— 见 M28 的订正）

> 设计说明：
> - 使用仓颉的 spawn + Future<T> 模型（非 async/await 语法）
> - `Future` 用 `LispValue.External` 承载（0.6.0 的接缝）
> - 环境语义：**共享环境树 + 写入加锁**（`set!` 对父环境可见）
> - 错误：spawn 体内出错 → Future 持有 Error，`future-get` **返回该 Error 值**（不中止调用方）
> - 取消：仓颉 `Future.cancel()` 只发请求 → 接进既有的 `isInterrupted` 协作式中断（4 处检查点自动生效）
> - **`docs/design.md` §5 的 `(future.get)` 方法调用语法不成立**（xisp 无成员访问），已订正为一等函数

### 4.6 宏系统增强
- [x] 宏展开调试工具 ✅ 已有（`macroexpand` / `macroexpand-all` 特殊形式）
- [ ] 宏卫生性检查
- [ ] compile-time 计算

### 4.7 错误处理和调试
- [x] 错误类型系统 ✅ 已完成 (2026-01-27)
- [x] 调用栈追踪 ✅ 已完成
- [ ] 调试器 (debugger)
- [ ] 性能分析

### 4.8 文档和工具
- [x] API 文档生成 ✅ 已完成 (2026-08-02)
  - `docs-site/api/` 下 8 个 VitePress 页面（概览、算术与比较、列表、哈希映射、谓词、逻辑、字符串、流程控制）
  - 覆盖 109 个内置符号，全部示例经 CLI 实测验证
- [ ] 包管理器 (cjlpm)
- [ ] 测试覆盖率报告
- [x] REPL 补全（Completer）✅ 已完成 (2026-07-18)
  - Completer 类：前缀匹配、大小写不敏感、环境符号 + 内置关键字
  - getCommonPrefix 最长公共前缀计算
  - cycleIndex Tab 循环索引支持
  - 8 个单元测试全部通过

### 4.9 ModuleSource 模块数据源抽象 ✅
- [x] `ModuleSource` 接口定义（getMetadata/listFiles/readFile）
- [x] `MemorySource` 内存数据源实现
- [x] `FileSystemSource` 文件系统数据源实现
- [x] `ModuleData` 批量注册数据结构
- [x] `ModuleLoader.setSource()` / `hasCustomSource()` / `loadModule()` 分发机制
- [x] `LispInterpreter.setModuleSource()` 集成
- [x] `withModuleSource()` 解释器选项
- [x] 单元测试（12 个测试用例，240 测试全部通过）

**完成时间**: 2026-07-07

---

## 📝 待修复问题

### 高优先级
- [x] ~~修复代码中反斜杠导致的内存溢出 bug~~ ✅ 已修复 (2026-01-27)
  - 问题：在代码中使用 `\n` 等转义字符导致内存溢出
  - 修复位置：`src/parser/lexer.cj`, `src/parser/token.cj`, `src/parser/parser.cj`
  - 影响：现在正确报告语法错误，不再崩溃

- [x] ~~修复宏的纯可变参数 bug（bindMacroParams）~~ ✅ 已修复 (2026-01-27)
  - 问题：`(. args)` 只绑定第一个参数
  - 修复位置：`src/parser/parser.cj`, `src/core/eval_core.cj`
  - 影响：现在可以正常使用宏的纯可变参数

### 中优先级
- [x] ~~实现命名参数和默认值~~ ✅ 已完成 (2026-01-27)
  - 功能：`&key` 参数和 `(x default)` 语法
  - 复杂度：中
  - 实现：
    - 扩展 `ParamInfo` 类支持 `isKey` 和 `defaultValue` 字段
    - 添加 `ProcedureFromParams` 和 `MacroFromParams` 类型
    - 修改 `extractParamsWithRest` 识别 `&key` 标记和 `(param default)` 语法
    - 修改 `applyProcedure` 实现三阶段参数绑定（位置→命名→可变）
    - 修改 `evalArguments` 不求值 `:keyword` 符号
    - 更新 `evalFunctionCall` 使用模式匹配支持新旧类型
  - 文档：添加 `docs/syntax/01-basics.md` 高级参数特性章节
  - 示例：创建 `examples/02-intermediate/06_keyword_args.lisp`
  - 测试：213 个单元测试全部通过（新增 `testKeywordParameters`）

### 低优先级
(无)

---

## 🔧 代码 TODO

(无)

---

## 📅 更新记录

- 2026-01-28: **仓颉反向调用 Lisp 函数** ✅
  - 实现 `LispDeserializable<T>` 接口（Lisp → 仓颉类型转换）
  - 为 Int64、Float64、String、Bool 实现 LispDeserializable
  - 实现 `ExtendLispValue` 接口定义类型转换契约
  - 在 bridge 包中通过接口扩展为 LispValue 添加转换方法：
    - `asInt(): ?Int64` - 支持从 Int 和 Float 转换
    - `asFloat(): ?Float64` - 支持从 Float 和 Int 转换
    - `asString(): ?String` - 支持从 Str 和 Symbol 转换
    - `asBool(): ?Bool` - 支持从 Boolean 转换
    - `asCjValue<T>(): ?T` - 泛型转换方法，使用 LispDeserializable 接口
  - 在 `LispInterpreter` 中实现 `call<T>(funcName, args)` 方法
    - 支持变长参数：`Array<T>` 其中 `T <: LispConvertible`
    - 自动将仓颉类型转换为 LispValue
    - 构造函数调用表达式并求值
  - 创建完整测试套件（12个测试用例）：
    - testCallWithInt - 整数类型转换
    - testCallWithFloat - 浮点类型转换
    - testCallWithString - 字符串类型转换
    - testCallWithBool - 布尔类型转换
    - testCallWithMultipleArgs - 多参数调用
    - testCallNoArgs - 无参数调用
    - testTypeMismatch - 类型不匹配处理
    - testDirectFromLisp - 直接使用 fromLisp 静态方法
    - testIntFromFloat - Float 转 Int
    - testFloatFromInt - Int 转 Float
    - testStringFromSymbol - Symbol 转 String
    - testComplexScenario - 复杂场景综合测试
  - 测试覆盖：所有 228 个测试通过（新增 12 个）
  - 代码文件：
    - `src/bridge/lisp_deserializable.cj` - 接口定义和实现
    - `src/interpreter.cj` - call 方法实现
    - `src/reverse_call_test.cj` - 测试套件
  - 设计要点：
    - 使用接口扩展而非直接扩展，确保跨包可见性
    - 接口定义在 bridge 包，扩展也在 bridge 包
    - 通过 `<: ExtendLispValue` 实现接口扩展
    - 类型转换支持自动类型提升（Int ↔ Float）

- 2026-01-27: **实现 evalFile 公共 API** ✅
  - 在 interpreter.cj 中实现 evalFile(filePath) 方法
  - main.cj 的 runScript() 改为调用 interpreter.evalFile()
  - 提供公共 API 供仓颉代码直接调用解释器执行文件
  - 添加单元测试 testEvalFile()
  - 测试覆盖：所有 216 个测试通过（新增 1 个）
  - 代码复用：删除 main.cj 中重复的文件读取逻辑

- 2026-01-27: **错误类型系统实现** ✅
  - 将错误从字符串改为专门的 `LispValue.Error` 类型
  - 修改 `src/types/types.cj`:
    - 添加 `ErrorType` 枚举（8 种错误类型）
    - 创建 `XispError` 类（实现 `ToString` 接口）
    - 在 `LispValue` 中添加 `Error(XispError)` 变体
    - 实现 `operator func ==` 支持 ErrorType 比较
  - 修改 `Environment`:
    - `lookup()` 对未定义变量返回 `Error` 而不是 `Nil`
    - 添加 `has()` 方法检查变量是否存在
  - 修改 `src/core/eval_core.cj`:
    - `eval()` 的 Symbol 处理传播错误
    - `evalFunctionCall()` 区分变量和函数错误
    - `evalCons()` 处理宏查找错误
  - 错误迁移（54 处）:
    - `eval_special_forms.cj`: 6 处
    - `eval_pattern_match.cj`: 2 处
    - `eval_macro.cj`: 11 处
    - `eval_module.cj`: 20 处
    - `eval_higher_order.cj`: 2 处
    - `builtin_arithmetic.cj`: 2 处
    - `bridge.cj`: 15 处
  - 测试更新：更新 214 个测试用例以支持新的错误类型
  - 测试覆盖：所有 214 个测试通过
  - 影响：错误成为一等公民，可编程处理，类型安全

- 2026-01-27: **修复代码中反斜杠导致的内存溢出 bug** ✅
  - 问题：在代码中使用 `\n` 等转义字符导致内存溢出
  - 根本原因：lexer 没有处理 `\` 字符，导致 parser 无限循环
  - 修改 `src/parser/lexer.cj`:
    - 在 `nextToken()` 中添加 `\` 字符处理
    - 返回 `Token.Error("Syntax error: escape character '\' outside string literal")`
  - 修改 `src/parser/token.cj`:
    - 添加 `Error(String)` token 类型
    - 更新 `operator func ==` 处理 Error 比较
    - 更新 `toString()` 返回错误信息
  - 修改 `src/parser/parser.cj`:
    - 在 `parseExpression()` 中处理 Error token
    - 转换为 `LispValue.Error(XispError(SyntaxError, message))`
  - 修改 `src/interpreter.cj`:
    - `evalMultiple()` 在每个表达式求值后检查并打印错误
  - 修改 `src/cli/main.cj`:
    - 简化 `runScript()` 错误处理（避免重复打印）
  - 添加单元测试：`src/parser/parser_test.cj:testEscapeCharOutsideString`
  - 测试覆盖：所有 215 个测试通过（新增 1 个）
  - 影响示例：`(f 1 2)\n(print x)` 现在正确报告 4 个错误，不再崩溃

- 2026-01-27: **命名参数和默认值实现** ✅
  - 实现 Common Lisp 风格的命名参数（&key）和默认值功能
  - 修改 `src/types/types.cj`:
    - 将 `ParamInfo` 类移到 types.cj（LispValue enum 之前）
    - 添加 `isKey: Bool` 和 `defaultValue: ?LispValue` 字段
    - 添加 `ProcedureFromParams` 和 `MacroFromParams` 枚举变体
    - 更新 `cloneValue`, `isProcedure`, `isMacro`, `toString` 方法
  - 修改 `src/core/eval_macro.cj`:
    - 移除 `ParamInfo` 定义（移到 types.cj）
    - 修改 `extractParamsWithRest` 支持：
      - 纯可变参数（Symbol 处理 `(func . args)`）
      - `&key` 标记进入命名参数区域
      - `(param default)` 语法解析默认值
    - 添加 `hasKeyOrDefaultParams` 辅助函数
    - 更新 `evalDefmacro` 支持命名参数
  - 修改 `src/core/eval_special_forms.cj`:
    - 添加 `hasKeyOrDefaultParams` 辅助函数
    - 修改 `evalLambda` 使用 `extractParamsWithRest` 并求值默认值
    - 修改 `evalDefine` 支持命名参数
  - 修改 `src/core/eval_higher_order.cj`:
    - 修改 `evalArguments` 不求值 `:keyword` 符号
    - 实现 `ProcedureFromParams` 的完整参数绑定逻辑（三阶段）
    - 移除调试 println 语句
  - 修改 `src/core/eval_core.cj`:
    - 更新 `evalFunctionCall` 使用模式匹配处理新旧类型
  - 添加单元测试：`src/modern_test.cj:testKeywordParameters`（6个测试用例）
  - 文档更新：`docs/syntax/01-basics.md` 添加"高级参数特性"章节
  - 示例文件：`examples/02-intermediate/06_keyword_args.lisp`
  - 测试覆盖：213 个单元测试全部通过（新增 1 个测试）
  - 向后兼容：保留旧的 `Procedure` 和 `Macro` 类型

- 2026-01-27: **match HashMap 模式匹配实现** ✅
  - 实现 match 表达式中的 HashMap 模式匹配功能
  - 修改 `src/core/eval_pattern_match.cj`:
    - `evalMatch()` - HashMap 模式路由（lines 100-107）
    - `matchPattern()` - HashMap 模式检测（lines 369-381）
    - `matchHashMapPattern()` - HashMap 模式匹配实现（lines 526-598）
  - 修改 `src/core/eval_helpers.cj`:
    - `extractHashMapBindings()` - 返回类型改为 `ArrayList<(String, LispValue)>` 以支持常量匹配
  - 添加单元测试：`src/modern_test.cj:testMatchHashMapPattern` (7个测试用例)
  - 集成测试：`lisp-tests/match_hashmap_test.lisp`
  - 关键修复：将 HashMap 模式的 `areAllPatterns` 从 `false` 改为 `true`
  - 测试覆盖：210 个单元测试全部通过（新增 1 个测试）
  - 更新 UNSUPPORTED_FEATURES.md：match HashMap 模式从不支持移到已实现
  - 不支持功能从 2 个减少到 1 个

- 2026-01-27: **HashMap 解构实现** ✅
  - 实现 let 表达式中的 HashMap 解构：`(let [{:key1 var1 :key2 var2} hashmap-value] ...)`
  - 修改 `src/core/eval_helpers.cj`:
    - `isHashMapDestructurePattern()` - 检测 `(hashmap (quote :key) var)` 格式
    - `extractHashMapBindings()` - 从解析后的 HashMap 模式中提取键值对
    - `processHashMapDestructure()` - 从 HashMap 值中获取并绑定变量
  - 添加单元测试：`src/modern_test.cj:testHashMapDestructuring` (8个测试用例)
  - 集成测试：`lisp-tests/hashmap_destruct_test.lisp`
  - 代码优化：减少 match 嵌套层级（从 11 层降到 6-8 层）
  - 测试覆盖：209 个单元测试全部通过（新增 1 个测试）
  - 更新 UNSUPPORTED_FEATURES.md：HashMap 解构从不支持移到已实现
  - 不支持功能从 3 个减少到 2 个

- 2026-01-27: **shebang 支持** ✅
  - 实现 Lexer.skipShebang() 方法，跳过 #! 开头的行
  - 支持可执行的 .lisp 脚本文件
  - 添加 4 个 shebang 单元测试（通过率 100%）
  - 测试脚本：lisp-tests/test_shebang.lisp
  - 更新 task.md：标记 shebang 支持已完成
  - 学习仓颉多行字符串字面量语法（cangjie-mem 记忆 ID: 175）

- 2026-01-27: **宏的纯可变参数 Bug 修复** ✅
  - 修复解析器：`src/parser/parser.cj:93` - 正确解析点号
  - 修复求值器：`src/core/eval_core.cj:169-172` - 正确处理宏调用
  - 添加单元测试：`src/modern_test.cj:testMacroRestParameters` (5个测试用例)
  - 优化测试：将不严谨的 `.contains()` 断言改为精确匹配
  - 测试覆盖：208 个单元测试全部通过
  - 更新 UNSUPPORTED_FEATURES.md：
    - 宏的纯可变参数从不支持列表移到已实现列表
    - 添加修复历史记录
    - 不支持功能从 4 个减少到 3 个

- 2026-01-27: **可变参数和宏系统** ✅
  - 实现 lambda 可变参数（. rest 和 &rest rest）
  - 实现 define 函数可变参数
  - 实现 ,@ (comma-at) 拼接功能
  - 实现 eval 特殊形式
  - 修复 macroexpand 返回语法树
  - 测试覆盖：207 个单元测试全部通过
  - 发现宏的纯可变参数 bug（待修复）
  - 更新 UNSUPPORTED_FEATURES.md（4 个不支持功能 + 1 个设计限制）
  - 记录命名参数和默认参数特性到项目记忆

- 2026-07-07: **Git 工作流改为 Feature Branch + Squash Merge** ✅
  - 新功能开发在 feat/ 分支进行
  - 合并到 master 使用 squash merge
  - 提交信息遵循 Conventional Commits
  - CLAUDE.md 转换为 AGENTS.md（opencode 格式）
  - 为函数添加 :Unit 返回类型注解以兼容新版仓颉编译器

- 2026-01-24: 更新异步支持为 spawn + Future<T> 模型
- 2026-01-24: 删除 std.collection 模块（Lisp Cons 已够用）
- 2026-01-24: 添加异步支持任务（await/await-all）
- 2026-01-24: 模块系统基础完成，采用精确版本管理
- 2026-01-24: 移除版本范围语法，保持设计简单
- 2026-01-23: 模块系统测试全部通过
- 2026-01-22: 现代化语法和桥接层完成
- 2026-01-21: 核心 MVP 完成

## M9: 字节码调用链修复 + 性能验证 ✅

- [x] 定位性能瓶颈：直接函数调用不经 VM 帧切换（Str(name)→env.lookup→Closure→AST 解释）
- [x] 帧切换接入 callFunction：Str(name) 预解析 + Closure 统一帧切换
- [x] 帧布局重构：局部槽区与栈区分离（CompiledFunction.localSlots/globalSlots），
      消除栈/槽重叠导致的寄存器污染
- [x] 调用结果槽修复：函数调用结果落在调用点函数槽，保证 (f a)(g b) 等操作数毗邻
- [x] savedFrames 保存/恢复 currentEnv + 调用点槽（嵌套返回环境正确）
- [x] 子求值器继承 compiler/vm（宏展开/回退 AST 的子树可再编译进 VM）
- [x] 嵌套 VM 执行安全化（executeFunc 状态保存/恢复）
- [x] 正确性修复：命名 let 不再静默编译（回退 AST）、set! 回退 AST（保持修改语义）、
      多参数算术左折叠、globalRefs 实时解析（set!/重新定义可见）、宏槽保留名字
- [x] 新增单元测试：src/bytecode_test.cj（11 用例，覆盖直接/间接调用/宏/嵌套/named let）
- [x] 重写 lisp-tests/benchmark.lisp（旧的 define-macro/命名 let/current-time-millis 全部不可用）
- [x] 全量 325 单元测试通过
- [x] 性能：AST 2038ms → 字节码 109ms（~18.7x）

**完成**: 2026-08-25
**分支**: feat/bytecode-compiler

## M7: AST 求值器性能优化（拆箱快速路径） ✅

- [x] 算术特殊形式化：`+ - * / < > =` 从函数调用提升为特殊形式
  - 跳过 env.lookup / funcChecker / pushFrame / NativeFunc 分派 / evalArguments
- [x] 二元 Int 快速路径：`(+ a b)` 两参均为 Int 时直接 Int64 计算，零中间分配
- [x] `isNativeArith` 守卫：用户重定义操作符时回退普通函数调用
- [x] 特殊形式分派重排：算术操作符移到 match 最前，减少字符串比较
- [x] evalCons 去冗余：宏检查移到特殊形式分派之后（特殊形式零 env.lookup）
- [x] eval 直接调 doEvalList（去掉中间层）
- [x] 消除重复函数 lookup（evalFunctionCallWithValue 复用已解析值）
- [x] evalBegin 单表达式快速路径
- [x] Environment 惰性初始化 keywordAliases/exportedSymbols（减少 createChild 分配）

**性能**: fib(30)+fact(20)+sum-to(500000) 22.3s → ~10.6s (~52%)
**测试**: 314 单元测试 + 全部 Lisp 集成测试通过
**分支**: feat/unboxed-stack（从 master 切出）
**待合并**: master

## M8: 求值器细节优化（match/别名/守卫） ✅

- [x] CLI 支持 `--stack-depth <N>` 参数 + `XISP_MAX_STACK_DEPTH` 环境变量
  - 栈深优先级: 命令行 > 环境变量 > 默认 1000
- [x] evalMatch 子句跳过去深克隆（getNextAndSkip）
  - 复用原链表只读遍历，避免 O(N²) 深克隆
- [x] evalListInternal 特殊形式免查别名链（trySpecialForm）
  - 先以原始符号匹配特殊形式，非特殊形式才 lookupKeyword
- [x] Environment 关键字别名链短路标志（hasKeywordAliasInChain）
- [x] evalMatch 变量绑定隔离到分支环境，消除泄漏 bug
  - 列表模式/HashMap 模式绑定不再污染外层作用域
- [x] 算术操作符守卫缓存（ArithVersionCell 共享版本号）
  - 对 + - * / < > = 的 define/set 递增版本，守卫 O(1) 缓存

**性能**:
- match 常量基准: 4.56s → ~3.0s (~34%)
- match symbol 专项: 6.57s → ~2.7s (~58%)
- fib(30): 1.98s → ~1.85s (~6%)
- benchmark 综合: ~1.92-1.96s → ~1.82-1.87s (~5%)

**修复 bug**: match 列表模式/HashMap 模式变量绑定泄漏到外层作用域
**测试**: 318 单元测试（+4 新增）+ 全部 Lisp 集成测试通过
**分支**: feat/perf-detail-opt（从 master 切出）
**待合并**: master

## M10: 字节码全语法编译 + examples 双模式验证 ✅

- [x] lambda 编译（子函数 + 变长 MAKE_CLOSURE + 单层闭包捕获）
  - 捕获环境：child of 定义环境 + 复制外层帧槽值（set! 穿透捕获环境，counter 语义正确）
  - 跨层捕获（祖父槽）编译回退 AST（运行时槽号不可达，语义保真）
- [x] set! 编译（OP_SET_GLOBAL 环境链修改 + 帧槽快照；局部直接写槽）
- [x] quasiquote 编译（OP_CONS/OP_CONCAT 段式拼接，unquote/unquote-splicing）
- [x] `->` 编译（编译期展开，map/filter/reduce/apply 特殊顺序与 AST 一致）
- [x] apply 编译（OP_APPLY 列表解包）
- [x] if-let / when-let* 编译（两者与 AST 语义对齐）
- [x] 真值语义统一：JUMP_IF_FALSE 改用 isTruthy（0 为假，与 AST 一致）
- [x] 编译纪律：只有顶层表达式尝试编译；编译失败/宏调用/回退树内禁用再编译
  （AST 局部变量不在编译帧槽中，解决 UnboundVariable 语义问题）
- [x] match 重构：Symbol 模式绑定帧槽、字面量回填修复、guard/列表模式回退 AST
- [x] 参数语义修复：&rest/&key/默认值编译回退 AST（原静默错误编译）；多参数算术左折叠
- [x] 宏调用参数 quote 化（编译路径已求值 → 恢复"值作为字面"宏语义）
- [x] 高阶回调支持 Closure（map/filter/reduce 回调编译函数）
- [x] 新增 17 个 BytecodeTest 用例；全量 347 单元测试通过
- [x] 子 agent 双模式跑全部 26 个 examples：22 个完全一致，
      4 个修复（closures/thread_macro/macro_basics/macro_advanced），
      剩余差异均为示例自身环境项（模块元数据/中文模式/桥接字符串插值示例）

**完成**: 2026-08-25
**分支**: feat/bytecode-compiler

## M11: 发版 v0.3.0 - 字节码编译器 ✅

- [x] 字节码编译器 + 寄存器栈 VM（--with-bytecode-compiler）
- [x] 全语法编译（lambda/闭包/set!/quasiquote/->/apply/if-let/when-let*/match）
- [x] 混合执行：语义边界（高阶回调/宏/&rest）回退 AST 保真
- [x] 性能：fib 14.0x vs AST（5 轮优化：match 分派/缓存/超指令/组合指令/家族化）
- [x] JIT 通路验证（fib 模板 2.5ms = 13x BC / 176x AST）
- [x] 347 单元测试 + 30 examples 双模式一致
- [x] 性能文档/基准套件/设计文档

## M12: 优化收尾 - 高阶回调进 VM ✅

- [x] 高阶回调直接进 VM：applyProcedure Closure 分支按 vm 分派 vm.callClosure
- [x] callClosure 帧切换式执行（bp=1000 布局、参数/全局引用入槽、嵌套安全）
- [x] 回调体 ~14x（fib 回调实测）；高阶循环 AST 侧为瓶颈 → 整管线 ~1.0x（性能边界已记录）
- [ ] 待办：&rest/&key 参数编译（C）| JIT 正式工程（大）

## M13: JIT 正式工程 - 设计中 ✅（J0 完成，J1 启动）

- [x] 设计草案 docs/plans/2026-08-25-jit-engineering.md（评审通过）
- [x] J0 风险验证（temp-match-bench 实测）：@C helper 取址/调用/全局访问/参数传递 ✅；异常穿越机器码帧 ✅ catch 成功；栈错位必崩（16B 对齐硬约束）；callee-saved 不得入 JIT 持久帧
- [x] 设计修正：JIT 内部 (tag,payload) 双字表示（LispValue 布局风险消除）；慢路径 = deopt 到解释器（单一路径）
- [x] J1 翻译器 + 直接调用（7367cb8）：fib(30) 27ms = 8.3x BC；6/6 JitTest + 355/355 + 26 examples 一致
- [x] J2 增量（c972978）：全局解析 helper（自调用 FLAG 复制 / 跨函数 helper 解析）+ 入口表基建
      - 跨函数单程 JIT 正确（503/4/16）；互递归 ping-pong bug → 暂 deopt 保正确
      - 357/357 测试（+2 JitTest）；26 examples 一致；fib 27ms 保持
  - [x] J4 整数特化（INT-spec）：fib 30：27→15ms（~1.8x，资格=纯自递归 INT 函数）；357/357 + 26 examples 一致
- [x] J3 闭包共享可变捕获（7413fb1）：env-scope 61/62 + 共享扫描器；三模式 500 ✓；359/359 + examples 8→7（改前已知差异）
- [x] J5 R 形式（寄存器级，9d3a624）：fib(30) **进程内 3ms**（≤4ms 达标；BC ~400ms ≈ 140x）；fib-direct 基准 63x；370/370；examples 22/22 三模式一致
      - R 形式根因：pushReg r8-r15 编码错（0x50+12=pop 编码域）/ BIN_LC kind4-6 丢 cmp / imul 缺 REX.RB / 自调用 arity 缺参（v1 同修）/ 固定值池映射替代动态 allocVal / 纯 rax ABI
- [x] J6 收尾（748774c + 本轮）：J2b 互递归交叉调用 + R 形式 k≥2
  - [x] J2b 互递归（入口表直连 + 冷启动 deopt）：f↔g 深度互递归全机器码（deopt 计数 ≤2）；376/376；examples 22/22；fib 60.7x 未回退
        - 根因归档：movR11R9 方向反（4D 89 D9=mov r9,r11，call r11 用陈旧 site id → pc=0x3）/ deopt-bail 握手（test rax,rax 漏检非零 id → 改 cmp rax,1024; jb bail + 独立 bail 桩）/ v1 桥缺 arg 类型守卫（Float 静默垃圾值）
  - [x] R 形式 k≥2（rbx 入池容量 5-k + phantom 函数值）：sum-to/gcd2 类 k=2 尾递归累加器 R 形式正确；k=3 池=2 < 需求 3 恒不可行（文档化）
  - [x] 深机器码递归宿主栈限制修复（栈守卫：per-invoke rsp 预算单元 + R bail 标志旁路 + rsp 探针桩）：
        - 机器码调用点前 cmp rsp,[预算单元]; jb deopt/bail；预算=桥实测 rsp-48KB（~125KB 可用留 ~77KB 安全）
        - R 返回裸 Int 不能用 <1024 级联（合法小值误判）→ mmap bail 标志旁路；generic/v1 走既有级联
        - 实测 sum-to(5000)/互递归 f(3000) 从 SIGSEGV/StackOverflow → 优雅 deopt 正确结果；fib(30) 3ms 无回退
        - 取舍：深递归 deopt 后 VM 顶层重解释 → O(n×预算) 重算（正确，浅递归 0 bail 不受影响）
  - [x] 语义审计（unbox 绑定模式坑 + 大常量 imm32 + R/v1 返回类型，8ff10be + 本轮）：380/380；examples 22/22；perf fib 61.7x 未回退
  - [x] 三模式性能对比文档（§0）+ JIT 条件编译限定 + terminal Windows 移植修复（本轮）：
        - 文档：AST/BC/JIT 对比（fib(30) 2.75s/0.40s/3ms；15 场景基准表）
        - JIT 用 @When[os=="Linux" && arch=="x86_64"] 限定：非 x86 编译 stub（mmap/@C/机器码执行排除），--with-jit 自动降级
        - 交叉编译验证：cjpm build --target x86_64-pc-windows-gnu 全项目成功（JIT stub 生效、mmap 缺席）
        - terminal 包 Windows 修复：CPointer(0) 构造 / foreign 调用缺 unsafe / 位运算优先级(a&b)!=0 / while(true) 尾部补 None
        - unbox 用 match{case JIT_TAG_* =>} 恒走第一分支（Cangjie 绑定模式）→ 非 INT 结果错解为 Int → 改 if/else；暴露 generic arity 守卫缺失（checkSupported 保守拒绝 + emitCall deopt 兜底）
        - mov r64,imm32 符号扩展：|常量|>2^31-1 静默错值（3000000000→-1294967296）→ 三形式资格拒绝超范围常量
        - R/v1 返回 Boolean/Nil 被错解为 Int（三模式不一致）→ returnsNonInt CFG 类型跟踪拒绝非 Int 返回，落 generic 保类型

---

## M5: 工作区化拆分（阶段 1）✅

把单模块包拆成 6 个 cjpm 工作区成员，让嵌入式宿主不再被 REPL / CLI / 示例拖累。

| 目录 | 模块 | 包 | 发布 |
|---|---|---|---|
| `core/` | `xisp` | `ystyle::xisp.*`（**不变**） | ✅ |
| `terminal/` | `xisp_terminal` | `ystyle::xisp_terminal` | ✅ |
| `repl/` | `xisp_repl` | `ystyle::xisp_repl` | ✅ |
| `cli/` | `xisp_cli` | `ystyle::xisp_cli` | ❌ 可执行包 |
| `xisp_examples/` | `xisp_examples` | `ystyle::xisp_examples.*` | ❌ |
| `xisp_tests/` | `xisp_tests` | `ystyle::xisp_tests` | ❌ |

**要点**

- [x] core 模块名保持 `xisp` → `ystyle::xisp.*` 包名不变，下游消费者的 import 几乎零改动
- [x] `runREPL` / `runSimpleREPL` 从 `LispInterpreter` 移出，改由 `xisp_repl` 提供 `runRepl` / `runSimpleRepl`
- [x] **core 变成零外部依赖**：`XISP_VERSION` 与 banner 一并移到 `xisp_repl`
      （`cjpminfo` 需 ≥1.2.1：1.2.0 在工作区下从 PWD 定位清单，命中根的 `[workspace]` → `@ModuleVer` 展开成空串）
- [x] 测试两层：包内白盒测试跟源码目录（可测该包 `internal`）；16 个 root 包测试迁入 `xisp_tests`（只用 public API）
- [x] cjpm-ws 接入：`workspace.toml`（产品版本 0.5.0，`xisp_cli` 排除发布），`cjpm ws check` 通过
- [x] 构建 CI：`.github/workflows/ci.yml`（cjpm-ws 闸门 + build + test）

**验证**：`cjpm build` 通过；`cjpm test` **427 / 427**；产物 `ystyle::xisp_cli` + 10 个 examples 可执行件；
冒烟 `(println (+ 1 2))` → `3`；CLI / REPL banner 版本号显示 0.5.0。

**设计**：`docs/plans/2026-09-27-workspace-modularization.md`（**已实施并随 0.5.0 发布，现冻结为记录**）
`xisp_bc` 的落地见该文档 §3.2；通用 kit（`bytecode_kit`）的演进路径见 §3.3 与 `2026-08-25-bytecode-fw-design.md`。

**待收口**：跨仓 `atelier/cli` 的 4 处 `ystyle::xisp.terminal.*` → `ystyle::xisp_terminal.*`（并升 0.5.0）；
`cordis_xisp` 仅升版本。

**完成时间**: 2026-09-28

---

## M6: 字节码后端拆分（阶段 2）✅

把字节码编译器 / 寄存器栈 VM / JIT 从核心拆成**可选后端模块**：宿主不依赖它，就不会引入这部分代码。

**形态**：新成员 `xisp_bc`（依赖核心）；**IR 留在核心**（`CompiledCode` / `CompiledFunction` / `OP_*`）
作为核心与后端之间的协议；核心定义 `ExecutionBackend` 接口，后端实现并注入。

**要点**

- [x] 接缝 `ExecutionBackend`（`compile` / `execute` / `callClosure` / `setInterruptChecker`）：核心侧仅 **6 处**引用点
- [x] 注入点 `LispInterpreter.setExecutionBackend`；`withBytecodeCompiler()` / `withJit()` 移入 `xisp_bc`
- [x] JIT 与 VM **同模块** → 不需要跨模块执行钩子（`JitRuntime.shared` / `functionTable` 均为模块内访问）
- [x] `OP_*` 常量加 `public`（IR 是协议）；`Evaluator.evalBegin` 加 `public`（VM 回退 AST 时按 begin 语义求值）
- [x] 破坏性变更：`setCompiler` / `setVM` → `setExecutionBackend`；两个选项的 import 来源变为 `ystyle::xisp_bc`
- [x] 通用 kit（`bytecode_kit`）留作演进：需 IR 泛型化 + VM 指令语义外置（139 条指令 / ~470 行值语义方法）

**验证**：`cjpm build` 通过；`cjpm test` **427/427**；`cjpm ws check` 通过（拓扑序 `xisp → xisp_bc → …`）；
只依赖 `ystyle::xisp` 的探针产物中 `Bytecode:` / JIT 字面量均为 **0**（CLI 对照 1 / 5）。

**完成时间**: 2026-09-28

---

## M14: 桥接反向调用与命名空间统一 ✅

修掉桥接层三处长期存在的问题：反向调用的集合实参、命名空间两套拼写、文档与代码不一致。

**1. 反向调用 `call` 的集合实参（真 bug）**

- 现象：`call("sum-list", [ArrayList<Int64>([1,2,3,4])])` → `[TypeError] Attempt to call a non-function value: 1`
- 根因：`call` 把 `toLisp()` 产出的实参直接拼进调用式再交给求值器；列表值（`Cons`）落在**代码位置**上被二次求值
  （`(sum-list (1 2 3 4))` 试图调用 `1`）。不是"实参被展开成多个"。
- 修法：实参**按值注入** —— 列表值包成 `(quote value)`，与 `thread-first` 既有做法一致；
  该做法在 VM / JIT 下同样成立（`compileQuote` 走 `OP_PUSH_CONSTANT`），已有字节码模式回归用例
- 配套：`extend LispValue <: LispConvertible`（恒等转换）。`call` 的实参是 `Array<T>`（同构），
  没有它就无法表达「一个列表 + 一个标量」的异构实参

**2. 命名空间分隔符统一为 `::`**

- 根因：**一次漏改**，不是两次决策。init 时 `Bridge.registerFuncWithNS` 与 `BridgeManager.registerWithNS`
  都是单冒号；`2ee656e`（统一命名空间为 `cangjie::`）只改了前者，后者当时嵌在 `interpreter.cj` 里被漏掉，
  文档却同步改成了 `::` —— 从此文档与代码分叉。`bf49919` 把 `BridgeManager` 原样搬出，单冒号一并带走。
  两处均**零测试覆盖**，所以当时"155 个测试通过"没能拦住。
- 修法：`BridgeManager.register` / `registerWithNS` 直接委托 `Bridge.registerFunc` / `registerFuncWithNS`
  —— 消除重复实现，顺带获得命名空间校验。`ns::name` 与标准库桥接（`cangjie::read-file`）同一约定
- 破坏性：已发布的 `ns:name` 行为改变（0.5.0 未发布，无外部影响）

**3. 文档与代码一致性**

- `ErrorType.TypeMismatch` 不存在（`ErrorType` 是 8 成员封闭枚举），文档 4 处 → `TypeError`
- 文档示例的 import 不完整（`LispValue` 在 `ystyle::xisp.types`，`asInt()` 在 `ystyle::xisp.bridge`
  的 `ExtendLispValue` 上）——**这些示例从未编译过**，正是错名能存活的原因
- 新增**可编译示例** `xisp_examples/src/bridge_demo/main.cj`，与文档「完整示例」逐行对应：
  文档里的 API 名字从此受编译校验保护

**测试**：新增 11 个用例（反向调用 7：ArrayList / Array / HashSet / 空列表 / 嵌套列表 / 异构实参 / 返回列表；
命名空间 3 + 字节码模式回归 1）。全量 `cjpm test` 通过。

**完成时间**: 2026-09-28

---

## M15: 设计文档拆分 —— 工作区化 / 能力域 / 科学计算族 📄

`2026-09-27-workspace-modularization.md` 原为一份 871 行的三合一文档（模块划分 + 运行期能力域 +
科学计算族）。模块化那部分已实施并随 **0.5.0 发布**，故按"已实施 / 未实施"拆开，各自独立演进。

| 文档 | 内容 | 状态 |
|---|---|---|
| `docs/plans/2026-09-27-workspace-modularization.md` | 仓颉侧模块划分（原 §1–§3、§5–§9） | **冻结**（0.5.0 已发布，仅作记录） |
| `docs/plans/2026-10-11-capability-domains-design.md` | 符号四层模型、可替换性、域装配、register 收敛、`External` 接缝 | **未实施** |
| `docs/plans/2026-10-11-sci-family-design.md` | 科学计算族的依赖分层、C 库、数组归属比选 | **规划中**（排很后面） |

- [x] 拆分两份新文档；原文档裁剪 871 → 438 行，§4 / §10 留为占位节
- [x] **保留原节号**：外部有 5 处引用 `§3.2` / `§3.3` / `§5.2`（CI、docs-site、两个 README、08-25 文档），改号会断链
- [x] 原文档内指向已迁出内容的引用（`§4.4` / `§4.5` / `Q4` / `Q5` / `R4` / `R5`）改为跨文档指针
- [x] 顺带纠正过期事实：0.5.0 **已发布**（原文多处仍写"建议并入 0.5.0"）、`xisp_cli` 已纳入发布（Q2）、core 去 `cjpminfo` 已完成（Q3）、消费者版本 0.4.1 → 0.5.0
- [x] 新补 `register 分层` 一节（能力域文档 §3）：三条注册路径的粒度与缺口、`registerAll` 与 `registerPure` 两份平行清单的实测差异、"能力 + 可逃逸性"主轴、`registerPure` 归宿待定
- [x] 更新 6 处仓库内引用（`AGENTS.md` / `CLAUDE.md` / `core/README.md` / `xisp_bc/README.md` / `task.md` / 08-25 文档）

**完成时间**: 2026-10-11

---

## M16: 符号分层实测 + 两级装配模型（能力域设计推进）🔍

评审"lisp 必需符号的划分是否正确"时，逐个符号实测默认环境行为，得出对能力域设计的**结构性修正**。

**实测结论**：现有三个真值来源互不一致（`docs/core.md` 清单 / `trySpecialForm` 33 条硬编码 / `registerXxx` 注册表）。
符号实为**三类**，而「不注册表达禁止」只对第三类成立：

| 类 | 符号 | 注册为值 | 一等值 | 「不注册」能否禁止 |
|---|---|---|---|---|
| ① 求值器原语 | `if` `quote` `define` `lambda` `let` `begin` `set!` `defmacro` `match` `import` `export`… | ❌ | ❌ | ❌ 从未注册，由其提供 |
| ② 控制流原语 | `and` `or` `apply` `eval` `map` `filter` `reduce` `for-each` `->`、`+ - * / < > =` | ✅/部分 | ❌/✅ 混合 | ❌ 注册了也关不掉（硬编码优先） |
| ③ 纯函数 | `cons` `car` `length` `not` `eq?` `str` `print`… | ✅ | ✅ | ✅ |

**暴露的实现问题**（已记入 `docs/bugs/symbol-layering-findings.md`，本次不改代码）：
- [ ] `funcChecker` 对①②类失效 → `withSandbox()` 的 `blockFunctions(["eval","apply"])` **实测拦不住**
- [ ] `and`/`or` 在 AST 求值器下**不短路**（注册成普通 `NativeFunc`）
- [ ] **两后端语义不一致**：BC 把 `and`/`or` 当真特殊形式（短路）；`(apply 42 …)` AST `nil` / BC 报错；
      **BC 下拉黑 `length` 仍返回 2**（VM 不查 `funcChecker` → 沙箱绕过）
- [ ] 静默吞错：`(apply 42 '(1 2))` → `nil`、`(map 非函数 …)` → `(nil nil)`

**设计推进**（已写入能力域文档）：
- [x] §3.5 修正 §3.4 的硬约束（"注册集合"只覆盖 1/3 符号）
- [x] §3.6 符号归类（①语言原语 / ②控制流原语 / ③纯函数），明确①②**不可移除但可携带宿主策略**
      —— 既有先例：`import` 是①类，但已接 `moduleLoadChecker`，`withNoModuleLoad()` 实测能拦
- [x] §3.7 **两级装配模型**：`LispCapability` 是 L1（core 内置域）与 L2（宿主自定义域）共用的同一抽象；
      `registerAll`/`registerPure` 重新表述为**预置组合** `PRESET_FULL`/`PRESET_PURE`；
      域新增 `escapable` / `hostPolicy` / `after` 属性，`PRESET_PURE` 由属性**推导**而非手写清单
- [x] §5.1 域模型从三要素扩为五要素；`install(interp)` → `install(ctx: CapabilityContext)`
- [x] §9 实施顺序新增**接缝 0：符号归类收敛**，排在最前（不做它，域装配只能管住纯函数）
- [x] 风险表新增 C11（②类收敛形态待定）、C12（`PRESET_PURE` 减法 vs 显式列表）

**完成时间**: 2026-10-11

---

## M17: 分层目标澄清 —— 可替换（不只是可裁剪）🔄

用户澄清分层要解决的真问题：**"除了最基本的，所有其它的都可以不要，而且同能力（或符号）core 带了，
别人可以不要，直接用宏自行做一个"** —— 即 **可替换**，对应"lisp 实现 lisp 所有"。

**可裁剪 vs 可替换**：判据不同。可裁剪只看"不注册是否生效"；**可替换还要看"core 的实现会不会被顶掉"**。

**实测（2026-10-11）**：可替换性极不均匀

| 符号 | 层 | 用户重定义后 | 可替换 |
|---|---|---|---|
| `car` `length` `not` `+` `<` | ③ | 用户实现生效 | ✅ |
| `when`（宏） | ④ | 用户宏生效 | ✅ |
| `and` | ②（伪） | 用户实现生效 —— 空环境里它 `[UndefinedFunction]`，非真特殊形式 | ✅ |
| `map` `filter` `reduce` | ② | `define` 成功但**调用仍走 core** | ❌ 顶不掉 |
| `let` `if` `quote` `begin` | ① | 完全无效 | ❌ |

**决定性事实**：`for-each` 是③类纯注册函数，却**只认 `NativeFunc` 回调**
（`builtin.cj:113`）→ 实测 `(for-each (lambda (x) x) '(1 2 3))` 返回 `nil`，**静默失败、无报错**。
而 `map`（求值器实现）能正常调闭包。**这是"用宏自行实现"的硬门槛**：
Lisp 层要复刻 `map`/`for-each`，必须能从注册函数调用任意 Lisp 函数值，
而 `applyProcedure` 是 `internal`（`higher_order.cj:323`）。
（注：纯 Lisp 自己实现 `my-map` **可行**，实测行为与 core 一致——门槛只卡在"仓颉注册的同能力函数"上。）

**设计推进（能力域文档 §3.8 新增）**：
- [x] §3.8 可替换性实测 + 四层 × 可替换性矩阵（①不可替换，②③④应可替换）
- [x] 新增两道接缝：**0a** Lisp 函数值调用入口（`ctx.invoke`，同时修 `for-each` 静默失败）、
      **0b** ②类符号"让位"机制（已由用户定义则不走硬编码快速路径）
- [x] §3.8.5 **宏包即域**：域的 `install` 两种形态 —— `register`（仓颉实现）/ `evalSource`（Lisp 源码）
- [x] `CapabilityContext` 补 `invoke` 与 `evalSource`
- [x] 风险表新增 C13（可替换的边界：静默 vs 显式声明）、C14（②类让位对热路径性能的影响）、
      C15（`evalSource` 与沙箱 eval 禁令的关系：安装期 vs 运行期）
- [x] `docs/bugs/symbol-layering-findings.md` 补 §4.5 可替换性实测与 `for-each` 问题

**完成时间**: 2026-10-11

---

## M18: 能力域文档按「可替换」首要目标重构 📐

按首要目标（**可替换**，而非可裁剪）重排 `2026-10-11-capability-domains-design.md`，765 → ~690 行。

**重构前的问题**：
- 首要目标埋在 §3.8（文档接近尾声），读者要从"register 分层"读起才知道要解决什么
- **三套重叠分类法并存**：§3.5 的 A/B/C、§3.6 的 ①②③、§3.8.4 的四层 —— 同一批符号三套叫法
- **存在自相矛盾**：§3.5 写"`funcChecker` 对 A/B 类失效"，但 §3.8.1 的复测已证明算术符号有效

**重构后结构**：
- **§1 首要目标：可替换** —— 目标阶梯（可不要 / 可替换）、可替换性实测、空环境判别法、两个缺口
- **§2 四层模型** —— **全文唯一的符号分类法**（①语言原语 / ②求值器拦截 / ③注册函数 / ④Lisp 层宏），
  含"①的边界就是 lisp 实现 lisp 的边界"、"①也可携带宿主策略"、目标态
- **§3 接缝设计** —— A（函数值调用入口）/ B（②类让位）/ C（CapabilityContext）
- **§4 域装配模型** —— 五要素、install 两形态、preset、属性推导、域清单、命名冲突
- **§5 register 收敛** —— 三路径现状、两份清单差异、**硬约束及其边界**（只对③类有效）、funcChecker 缺口
- **§6 外部依赖域 / §7 外部值接缝** —— 与首要目标正交，降为后半
- **§8 接缝清单与实施顺序** —— 接缝重新编号 0/0a/0b/1/2/3/4/5，实施顺序以可替换优先
- **§9 风险** —— 按主题分三组（首要目标 / 域装配 / 外部依赖）

**同步**：
- [x] 消除三套分类法，统一为四层；删除矛盾表述
- [x] 修正 09-27 冻结文档与 sci 文档里指向本文旧 §号的引用（§3–§5 → §2/§4/§5；§5→§4；§5.2→§4.6；§6→§6.1；§7、§8 → §7 + §2/§3.3/§4）
- [x] 修正 `docs/bugs/symbol-layering-findings.md` 的引用（§3.4 → §5.3；§3.6 → §2/§8；§9 → §8/§9）
- [x] 补回重写时遗漏的 §4.7 命名与符号冲突（`xisp-net` 连字符、`symbols` 冲突检测）
- [x] 内部 §引用 0 处失效；跨文档引用逐条核对通过；文档链接 0 坏链
- [x] 内容完整性核对 33 项关键结论/数据/代码片段，无丢失

**完成时间**: 2026-10-11

---

## M19: R5RS 级符号分层重构 ✅

**目标**：让"除了最基本的，所有其它都可以不要，且同能力 core 带了也能被用户用宏自行替换"
（即 **可替换**，对应"lisp 实现 lisp 所有"）。

**独立工作树**：`../xisp-r5rs`（分支 `feat/r5rs-symbol-layering`），主工作树保持可用可发布。
**不做**：不 bump 版本、不 publish（原"中间发布无意义"的判断）。

### 完成情况

| 步 | 内容 | 提交 | 验证 |
|---|---|---|---|
| 1 | **`gensym`** —— 非卫生宏的唯一符号来源 | `c70b15f` | 9 个用例；200 次无重复 |
| 2 | **宏改为编译前展开** —— 消除运行时反复展开与语义偏差 | `054aa9a` | 含宏递归 **10767us → 971us**；展开次数不再随调用增长；AST/BC 8/8 一致 |
| 3 | **①收敛** —— `and`/`or`/`condb`/`if-let`/`let*`/`when-let*` 降为宏 | `978521c` `93e4aa1` | ① 由 33 条 → **10 条**；`and`/`or` 的 4 处 AST/BC 分歧归零 |
| 4 | **接缝 0a/0b** —— 函数值调用入口 + 特殊形式让位 | `23452fd` | 7 个符号可被顶替且双后端一致；顺带修 `for-each` 静默失败 |
| 5 | **域抽象** —— `LispCapability` + preset + `withDomains` | `c094677` | 9 个 core 域；`presetPure` 按属性推导；`replace` 独占装配 |
| 6 | **宏包即域** —— 16 个内建宏合并为单一 Lisp 源码 | `c979390` | `macros.cj` 286 → 150 行；`swap` 卫生性修复 |

### 关键实测（都推翻了先前判断）

1. **"降级为宏会毁掉字节码"是错的**：那是修复**前**的现象（宏在运行时展开导致整树回退 AST）。
   编译前展开后，宏版 `let` 字节码 1043us vs 内建 1011us（几乎无差），AST 模式反而更快
   （24671 vs 36978us）。
2. **宏收语法不收值**：用"辅助宏"做值层变换会栈溢出 —— `(%helper x)` 传的是符号 `x` 本身。
   需值层运算时用普通函数（`reverse`/`car`/`map`）。
3. **点对参数深一层**：`(. cs)` 收到的是子句列表，判定子句头要 `(car (car cs))`。
4. **让位必须先于编译**：否则用户 `define apply` 后 AST 走用户实现而 BC 仍按 core 编译。
5. **`for-each` 旧实现静默失败**：只认 `NativeFunc` 回调，传 `lambda` 什么都不做也不报错。
6. **域装配的边界**：即便独占装配，①语言原语与②求值器拦截**仍然可用**
   —— 它们不在环境里。域装配只覆盖③注册函数。

### 最终符号分层

| 层 | 成员 | 可替换 |
|---|---|---|
| **① 核心原语**（6） | `quote` `lambda` `if` `set!` `define` `defmacro` | ❌（这就是"最基本的"） |
| **① 编译可见形式**（4） | `let`（含解构） `match` `import` `export` | ❌ |
| **② 求值器拦截**（7） | `map` `filter` `reduce` `apply` `eval` `->` `for-each` | ✅ 让位机制 |
| **③ 注册函数** | `+ - * / < > =` `cons` `car` … | ✅ |
| **④ Lisp 层宏**（16） | `when` `unless` `condb` `if-let` `let*` `when-let*` `and` `or` `incf` `decf` `swap` `negate` `push` `pop` `do` `defun` | ✅ |

### 遗留（均已收口，见 M20 / M21）

- ~~**0e**：②类一等值化~~ → M20 完成（双轨）。
- ~~**接缝 3**（`External` 变体）与 **接缝 4**（`funcChecker` 覆盖①②类）~~ → M20 完成。
- 合并回 master：破坏性变更，需 `cjpm ws bump` 推进版本（**待决定**，当前按要求不合）。

**验证**（当时）：`cjpm build` 通过；`cjpm test` 481/481；`cjpm ws check` 通过。

**完成时间**: 2026-10-11（阶段完成；收尾见 M20/M21）

---

## M20: 兼容性修复 + 接缝 0e / 3 / 4（M19 收尾）✅

用户指定的三件（0e 一等值化、接缝 3 `External` 变体、接缝 4 `funcChecker` 覆盖），
外加回答"字节码兼容做好了吗"时新增的兼容性工作。

### 1. 字节码兼容性：新增差分测试 + 修 7 处真不兼容

**先回答"做好了吗"**：此前**没有任何测试验证两个后端语义一致**，只是被假设。
新增 `BackendDiffTest`（91 个 `.lisp` 语料逐表达式比对），一上线暴露 **726 处差异**。
现 32 个可比对文件**全部一致**（其余跳过原因见测试注释）。

| # | 问题 | 性质 |
|---|---|---|
| 1 | `println` 吞掉实参错误（AST 短路、VM 不查） | **静默算错** |
| 2 | 关键字别名（`setq`/`progn`）BC 下失效 | **静默不生效** |
| 3 | `+ - * / mod round` 类型错误静默返 `nil` | 静默 |
| 4 | `(= 2 2.0)` AST true / BC false | 语义分歧 |
| 5 | 编译闭包不被认作过程（`procedure?`/`type-of`） | 语义分歧 |
| 6 | 裸关键字符号 `:ok` BC 下未绑定 | 语义分歧 |
| 7 | `(match 1 (1 "one") …)` 字面量模式被误判为列表模式 | 语义分歧 |

另修语料自身 bug：`combination_functions_test.lisp` 缺右括号。

### 2. 接缝 4：`funcChecker` 覆盖②类

`withSandbox()` 的 `blockFunctions(["eval","apply"])` 此前**形同虚设**（实测拦不住）；
现在②类（`map`/`filter`/`reduce`/`apply`/`eval`/`->`/`for-each`）均可拦，
①语言原语刻意不拦（语法结构，拦掉语言不可用）。

### 3. 接缝 0e：②类一等值化

三条实测约束决定不能简单改成普通函数：纯 Lisp 版 `map` **500 元素爆栈**、
`apply`/`eval` 纯 Lisp 无法表达、求值器有专门迭代实现。
故用**双轨**：调用走快速路径，值位置取另注册的等价 `NativeFunc`。

### 4. 接缝 3：`External` 变体 + 协议族

`LispValue.External(LispExternal)` + 五个协议接口；`type-of` 报告实现方 typeName；
`length` 改为能力接口分派；`external?`/`external-type`。
破坏面比预估小得多（编译器只指出 2 处，其余有 `case _` 兜底）。
端到端用假扩展 `CounterBox` 验证，含双后端一致。

**验证**：`cjpm build` 通过；`cjpm test` **501/501** 通过。

**完成时间**: 2026-10-11

---

## M21: 错误传播语义统一 + 三后端差分闸门 ✅

M20 的差分测试只覆盖 AST ↔ 字节码两模式、且**逐表达式**求值（不带文件上下文）。
本轮把它扩成**三模式**（含 JIT）、补上**逐文件**层，一并暴露并修掉了一批
"错误被当成正常值"的缺陷。

### 1. 根本问题：`LispValue.Error` 是值，不是异常

错误"要不要中止"完全由各处分发代码自己决定。历史实现AST 与字节码各走一半：

| 写法 | AST（旧） | 字节码（旧） |
|---|---|---|
| `(define (f) (assert 假) 42) (f)` | `42` —— **assert 形同虚设** | `RuntimeError` |
| `(begin (error "b") 42)` | `42` | `RuntimeError` |
| `(let ((a (error "b"))) 42)` | `42` | `RuntimeError` |
| `(if 未定义变量 1 2)` | `[UnboundVariable]` | `1`（错误当真值） |
| `(+ 1 未定义变量)` | `[UnboundVariable]` | `[TypeError]` |
| `(< 1 未定义变量)` / `(not 未定义变量)` | `[UnboundVariable]` | `false` |
| `(match 未定义变量 … (else "other"))` | `"other"` | `[UnboundVariable]` |
| `(foo 1)`（foo 未绑定） | `[UndefinedFunction]` | `[UnboundVariable]` |
| `(apply 42 '(1 2))` | `nil` 静默 | `RuntimeError` |

最有用户价值的是第一行：`assert` 是**给用户做参数校验的 API**，在 AST 下校验失败后
函数继续算完并返回正常结果——保护作用为零。

### 2. 统一语义：错误一旦产生就中止

- AST：`evalBegin` 逐步检查、遇错即返；`define` / `set!` / `let` 的绑定初值出错时
  **不建立绑定**直接传播；`match` 的被匹配表达式出错即中止；`apply` 同。
- VM：`OP_POP` / `OP_JUMP_IF_FALSE` / `OP_AND_JF` / `OP_OR_JF` / `OP_NORM_FALSE` /
  `OP_STORE_GLOBAL` / `OP_STORE_LOCAL` / `OP_BIN_LC` / `OP_CMP_LC_JF` 与七个栈式
  二元算子（`+ - * / < > =`）、`OP_NOT` 全部加错误中止；`apply` 非可调用值统一成
  `TypeError`。
- 顶层**逐表达式**执行仍继续（`evalMultiple` 的行为不变）：中止的是出错的那条表达式。

### 3. 顺带查出 3 个被静默吞错掩盖的真缺陷

| # | 缺陷 | 为何一直没暴露 |
|---|---|---|
| 1 | **点对绑定只推进一个元素**，值表达式被当成下一个绑定的模式再处理 (`(let ((x . y) '(1 2 3)) x)` 报类型错误) | 错误被 begin 吞掉 |
| 2 | **函数体内 `define` 一律发 `STORE_GLOBAL`**，而符号引用走帧槽（进帧时解析，变量尚未定义）→ `(define (f) (define r 5) r)` 字节码下 `UnboundVariable` | 单测没有"函数内 define"用例 |
| 3 | `(apply 非函数 …)` 静默返回 `nil` | 其安全属性被"返回 nil 也算安全"误当成正确行为（`pure_env_test` 就 pin 了这个错误预期） |

### 4. 三后端差分闸门（`BackendDiffTest`）

- **逐文件**层：走 `evalFile`，因此相对导入、模块搜索路径、输出副作用序列都在覆盖内。
- **逐表达式**层：把源码切成顶层表达式逐步比对，差异能定位到"第 N 步"。
- 归一化：错误只比**种类**（文案由不同代码路径产出），并剥掉调用栈
  （AST 有、字节码没有——诊断信息完整度差异，不是语义差异）。
- 结果：**63 个文件逐文件一致 / 39 个文件逐步一致**，跳过 28 个（perf 基准、
  REPL 演示、`module.lisp` 元数据清单——都是语料自身性质，不是覆盖缺口）。

### 5. 接缝 3 的协议族从"只有定义"变成"真有分派"

`docs-site` 同步时发现五个能力接口里四个只是定义、无人调用。本轮接通：

| 接口 | 消费点 |
|---|---|
| `LispExternalEquatable` | `=` / `!=` |
| `LispExternalComparable` | `<` `>` `<=` `>=`（未实现时恒 false，不能当"相等"） |
| `LispExternalIndexable` | `length` + 新增的 `nth` |
| `LispExternalCallable` | 调用形式 `((ext) args…)`（AST 与 VM 两侧） |

### 6. 其它

- `ErrorType` 新增 `name()`：此前只有 `XispError.toString()` 里有份内联 match，
  宿主按种类分发时无处可取；`toString` 改为复用它，避免两份口径漂移。
- 新增 `nth`（列表 + 外部值）；`length` 语义**保持**"非列表返回 0"（有意设计）。

### 7. 后续追加修复（同一轮）

补 `OP_CHECK_ERR` 让字节码在**实参求值前**先查函数值：AST 是「先算函数值、
出错立即返回」，实参根本不求值；字节码原先把实参里的副作用也执行了
（`(define x 1) (foo (set! x 2)) x` → AST 1 / 字节码 2）。JIT 两侧把该指令
视为空操作（v1/R 形式的资格判据本就要求全局引用均为自身，检查恒不成立），
资格表与 emit 分派同步更新，否则整段函数会失去 JIT。

同时修正差分测试的输出捕获：`setOutputFn` 只接管解释器自身日志，Lisp 的
`println` 是环境里的 `NativeFunc`、直接写 stdout —— 改为覆盖环境绑定后
文件层才真正比对到输出序列（此前"63 个文件全一致"里输出根本没参与比对）。

全量语料三后端**归一化后零语义差异**。

**验证**：`cjpm build` 通过；`cjpm test` **535/535** 通过；`bash lisp-tests/check-examples.sh`
22/22；`cjpm ws check` 通过。

**完成时间**: 2026-11-06（在 `feat/r5rs-symbol-layering` 分支，未合并 master）

---

## M22: 收尾审计 —— 5 个「看起来在跑、实际没跑」的东西 ✅

合入前的完整性审计。逐项都是"存在且看似正确，实际未生效"的同一类问题。

### 1. `lisp-tests/perf/run.sh` 二进制路径又写的是旧包名

`BIN=./target/release/bin/ystyle::xisp.cli`（工作区化前的名字），文件不存在 →
每次调用都是瞬时失败 → 整张表输出 **0~1 ms**。`set -u` 挡不住（不是未定义变量）。
**与 `check-examples.sh` 是同一个 bug 的第二次出现**：改包名时漏了一个脚本。
修法：路径改正 + **加二进制存在性闸门**（`exit 2`）。修好后真实数字
（01-fib-direct）：AST 21779ms / BC 3785ms / JIT 40ms。

### 2. 相对文件导入不尊重 `export`

`(import "./utils.lisp")` 把被导入文件的**所有** `define` 灌进调用方环境，
于是 `(export processData)` 里没列出的 `internalHelper` 照样能调用。
更微妙的是根因：`evalExport` 只往 `currentModule` 记，而相对导入路径**不设**
`currentModule`（它只对模块导入有意义），于是 `getExportedBindings()` 恒为空，
加载方退回"全都导出"分支。
修法：`evalExport` 同时记进 `env.exportedSymbols`；`loadRelativeFile` 改为在
独立 child env 加载后按白名单绑出（与目录包导入、模块导入一致）。
**兼容保留**：文件里一个 `export` 都没写时仍视为全公开（老脚本不受影响）。
新增 2 条用例（`testRelativeFileImportRespectsExport` / `...WithoutExportStillWorks`）。

### 3. 5 个语料用了语言不存在的 `try/catch`

`grep -rn '"try"' core/ xisp_bc/` 全仓零实现。于是那 5 个文件里
`(try … ) catch (e) …` 展开成 4 条错误，而 `"✓ 正确：…"` 是**无条件打印**的——
**无论被测行为对不对都会打勾**。这些是死测试代码。
修法：改成不捕获、直接执行，靠 stderr 里的错误种类作为证据
（`check-examples.sh` 收 stderr；`xisp_tests` 断言错误种类）。

### 4. 差分测试跳过 perf 的理由写错了

注释说"输出含耗时，本身不稳定"。实测 15 个 perf 语料**两两重跑哈希一致**，
脚本内根本不打印时间（耗时靠外部 `time`）。真实理由只是**太慢**
（01-fib-direct 单次 AST 15~20 秒）。已按事实改写注释，并把 `benchmark.lisp`
纳入差分（它跑 0.9 秒、输出确定）。

### 5. 文档状态与事实脱节

- 能力域设计文档状态写"**未实施**"，实际全部完成。
- `AGENTS.md` 写 `cli` "不发布"，而 `workspace.toml` 明确"cli 也可分发"、
  中心仓**已有** `ystyle::xisp_cli 0.5.0`。
- `docs/design.md` 7 处 `Number(...)` 是早已删除的变体。
- `first_class_values.cj` 两处注释指向不存在的 `first_class_owner.cj`。

### 6. 结果

`cjpm test` **537/537**、`check-examples.sh` 22/22、三后端差分
**64 个文件逐文件一致 / 40 个文件逐步一致**、`cjpm ws check` 通过。

**完成时间**: 2026-11-06（在 `feat/r5rs-symbol-layering` 分支，未合并 master）

---

## M23: 域装配 5 处缺陷 + 两档装配收敛 ✅

对着 `coreDomains()` 与 `registerAll` **逐符号比对**发现的。这些缺陷全都只在
`replace: true`（"只留所选域"，即"可裁剪"的唯一路径）下暴露 —— 默认追加装配会把它们掩盖。

| # | 缺陷 | 后果 |
|---|---|---|
| 1 | `domainPrint` 不在 `coreDomains()` | `presetFull` 独占装配下 `println` / `print` / `display` / `newline` / `princ` 全缺 |
| 2 | `registerStringOps` 与 `registerOutput` 同挤在 `hostPolicy` 的 `print` 域 | `presetPure` 连 `str` / `string-length` 都没有（`registerPure` 一直有） |
| 3 | `registerModernAliases` **不属任何域** | 16 个别名全缺（`first` / `rest` / `second` / `setq` / `progn` / `string-append`…），而 `domainList.symbols` 却声明了 `first` / `rest` |
| 4 | `macros.core` 标 `escapable: true` | 纯环境里 `(when #t 1)` 都不可用；宏是代码变换器、不提供逃逸手段，应为 `false` |
| 5 | `domainArithmetic.symbols` 声明了 `abs` | `abs` 从未实现（全仓无 `env.define("abs")`）——域声明是对外契约，多声明等于谎报 |

### 修法

- 拆 `domainString()`（纯）/ `domainPrint()`（hostPolicy）；新增 `domainAliases()`
  （`after: ["base","list","string"]`，把"别名最后注册"的隐式约束显式化 = C17）；
- `macros.core` 改 `escapable: false`，`after` 补 `symbols`（`swap`/`or` 展开用 `gensym`）；
- `domainArithmetic.symbols` 移除 `abs`、补 `round`；
- **`registerAll` / `registerPure` 改为 `installDomains(env, presetFull()/presetPure())` 的委托**，
  消除两份平行清单（C9 收口）。

### 新增 4 条"反向钉住"用例（`capability_domain_test.cj`）

| 用例 | 钉住什么 |
|---|---|
| `testPresetFullCoversRegisterAll` | 独占 `presetFull` 后，`registerAll` 的每个符号都必须存在 |
| `testPresetPureCoversRegisterPure` | 同上针对 pure；且宏包可用 |
| `testDeclaredSymbolsActuallyInstalled` | 每个域 `symbols` 声明都必须真的装上（防声明撒谎） |
| `testAliasesAvailableUnderExclusiveAssembly` | 12 条别名在两种独占装配下逐个可用 |

另纠正一处错误断言：原先断言 `presetPure` **排除** `macros.core`（注释称"保守判定"），
实际是语义错误。

### 接缝 5 同轮收口

外部模块的**中断义务**契约写进 `core/README.md`：`CapabilityContext.isInterrupted` 的
调用时机（元素数相关循环必须周期查）、中止形式（错误值 + `INTERRUPTED_MESSAGE`，
不是抛异常）、粒度建议，以及"不查中断宿主就杀不掉"的后果。**§8.1 的 12 条接缝至此全部完成。**

### §9 同轮收口的四条 + 一条不适用

| 项 | 结论 |
|---|---|
| **C9** `registerPure` 归宿 | 保留函数签名、内部改 `installDomains(env, presetPure())` 委托；调用方无需改动 |
| **C12** PRESET_PURE 推导 | `SimpleCapability.escapable!` 默认确为 `true`（`capability.cj:127`），新增域默认落在 pure 之外；同时发现推导把 3 个纯域误判（见上表 #2/#4） |
| **C15** `evalSource` 沙箱影响 | 属**宿主安装期**，不经过脚本侧权限检查；用例 `testEvalSourceInstallSurvivesSandbox` 钉住"沙箱下 `(eval …)` 被拦、`when`/`unless`/`incf` 正常" |
| **C17** 域 `after` 完整性 | 显式化：`domainAliases()` + `macros.core` 补 `symbols` 依赖 |
| **C7** stdx 环境变量 | **不适用**——全工作区无 stdx 依赖（核实 7 个 `cjpm.toml`） |

### C6 / C8 也落了（原为"建议项"）

**C6 —— `LispValue` 新增变体的编译期闸门**：不改 lint（静态判定"哪些 `match` 作用在
`LispValue` 上"不可靠），改用**编译期强制**：`xisp_tests/src/lispvalue_matrix_test.cj`
的 `variantTag` 对 16 个变体**穷尽匹配、无 `case _`**。将来加变体 → 该文件编译失败 →
作者必须先登记新变体并回答横切语义，才有机会去核对那些 `case _` 兜底处。

它**上线即查出**一个真缺陷：`type-of` 对 `Error` 变体返回 `"unknown"`（已修，报 `"error"`）。
另附三条横切契约：显示非空、`cloneValue()` 保形、`type-of` 不得为 `"unknown"`；
以及真值矩阵（只有 `nil`/`false`/`0`/`0.0` 为假，`External` 恒真）。

**C8 —— 成员配置闸门**：新增 `scripts/check-members.sh` 并接进 CI（`Member config gate`）。
只查 `cjpm ws check` **管不到**的部分：

- `version` 与 `workspace.toml` 一致、各成员 `cjc-version` 一致；
- 库成员（`static`）**禁用 `[replace]`**（工作区硬规则：只对本仓生效，下游照样冲突）；
- 平台相关配置（`bin-dependencies` / `standard-library` / `link-option`）必须在
  `NATIVE_ALLOWED` 白名单内（当前为空：xisp 零原生依赖）；
- 发布成员：`include` 显式且**锚定**（0.4.0 就栽在未锚定/漏配，制品把整个 docs-site 打进去）、
  `license`/`authors`/`repository`/`description` 齐全、目录内有 `README.md`。

已用两处**故意破坏**验证确实会拦（把 `include` 改成未锚定 → exit 1；给 `core` 加 `[replace]` → exit 1）。

### C1 域边界对齐（2026-11-08）

**结论：C1 之前不是"待宿主诉求"，而是根本还没开始。** 域边界与注册器边界不一致，
导致"声明 ≠ 安装"，粒度无从谈起。

实测（只装单个域，不是 `presetFull`）：

```
只装 arithmetic 域： (sum '(1 2)) => UndefinedFunction   ← 声明里有 sum
只装 list 域：       (sum '(1 2)) => 3                   ← sum 实际挂这里
```

| # | 错位 | 修法 |
|---|---|---|
| 1 | `sum`/`product`/`max`/`min` 声明在 arithmetic，随 `registerHigherOrder` 挂在 list | 拆出 `registerAggregates`，归 arithmetic |
| 2 | `reverse`/`range` 与聚合混在 `registerHigherOrder` | 拆出 `registerListExtras`，归 list |
| 3 | `not`/`eq?` 与 14 个类型谓词同挤 logic | 拆成 `logic` + 新域 `predicates` |
| 4 | `first`/`rest` 声明在 list 域，实际由 aliases 域注册 | 从 list 声明移除 |
| 5 | `hashmap?` 由 `registerHashMap` 注册却不属任何域声明 | 归 hashmap 域；同时补齐该域漏声明的 9 个 Redis 别名 |

域数 **12 → 13**。护栏：`testEachDomainDeclaresTruthfully` —— **每个域单独安装
（连同 `after` 依赖的传递闭包）后，其 `symbols` 必须全部可用**。它上来就抓出第 5 条；
此前只测"全装 `presetFull`"，A 域声明、B 域注册的错位在里面照样通过。

C1 现在能回答的部分：

- 粒度**只作用于③类注册函数**。①原语与②求值器拦截（`map`/`filter`/`reduce`/`apply`/
  `eval`/`->`/`for-each`）**不属任何域**，域装配动不了 → 原始例子"不要高阶函数"**做不到**，
  根因在②类（§5.3 已记录的边界），不是粒度。
- 能做的现在成立了：只装 `arithmetic` 确实没有 `sum/max`，只装 `list` 确实没有聚合，
  只装 `logic` 确实没有谓词。
- 真实诉求现状：下游 `atelier`（`ptc/runtime.cj:88`）与 `cordis_xisp`（`runtime.cj:184`）
  都只用 `registerPure(env, output:)` 一档，**没有宿主在挑域**。所以"要不要更细"仍无驱动；
  但两档已等价，将来换 `withPreset(presetPure()` 不会变行为。

### 范围内仍未做（均需外部输入）

- **C1 的更细拆分 / C2 / C10**：是否把 `arithmetic` 再拆 `math`、`predicates` 按族拆
  （需真实诉求，多一个域宿主就多记一个名字）；域装配与 `ExecutionBackend` 接缝合并
  "成熟后再说"；网络域待调研。
- **C3 / C5**：`External` 专用变体归属、符号命名策略 —— 属下游 sci 族决策，不阻塞本次重构。

**验证**：`cjpm build` 通过；`cjpm test` **547/547**；`check-examples.sh` 22/22；`scripts/check-members.sh` 通过；
三后端差分 64 文件逐文件一致 + 40 文件逐步一致；`cjpm ws check` 通过。

**完成时间**: 2026-11-08（在 `feat/r5rs-symbol-layering` 分支，未合并 master）

---

## M24: 装配档位 `XispLevel` ✅

宿主不想逐个挑 13 个域，于是再上一层：**命名档位**。

```cangjie
public enum XispLevel { | Expr | Pure | Script }
public func withLevel(level: XispLevel): InterpreterOption
```

| 档位 | 域集合 | 说明 |
|---|---|---|
| `Expr` | `exprDomains()` = `presetPure` − `macros.core` − `symbols` | 纯计算：**无宏、无 `gensym`、无输出**，只要"算出一个值" |
| `Pure` | `presetPure()` | `Expr` + ④层宏包 + `gensym`；仍无输出 |
| `Script` | `presetFull()` + `std.io`/`std.fs`/`std.collection` | 脚本 / CLI 全量 |

### 三条不变量（均有用例）

1. **严格包含** `Expr ⊂ Pure ⊂ Script` —— 实测符号数 **92 / 109 / 114**；
2. **独占装配**：先 `clearEnvironmentBindings()` + `markDomainsExclusive()`，
   结果与"解释器默认装了什么"无关；之后再 `withDomains(...)` 只追加；
3. **与策略正交**：档位管"装哪些能力"，`withSandbox`/`withTimeout`/`withMaxStackDepth`
   管"允许做什么"，可任意叠加。

档位不维护第四套清单：`Expr` 由 `presetPure` 推导，`Pure` = `presetPure`，
`Script` = `presetFull` + 桥接。新增域只需判断属性，档位自动跟上。

### 顺带修掉 `clearEnvironmentBindings()` 的两个后遗症

都是"换环境后没把**持有环境引用的组件**一起换掉"：

| # | 后遗症 | 现象 | 修法 |
|---|---|---|---|
| 1 | 不重建 ②类一等值 | `withDomains(…, replace: true)` 后 `(procedure? map)` → `UnboundVariable`，而 `(map f lst)` 照样能跑（快速路径）→ 看着"还能用"，实际不能作值传递 | 重置 `firstClassValuesInstalled` 并按开关立即重建 |
| 2 | 桥接仍指向旧环境 | `withLevel(Script)` 后 `cangjie::exists?` 不存在，默认构造却有 | 新增 `BridgeManager.retarget(env)`，清空时同步调用 |

`reset()` 因为重建了整个 `BridgeManager` 没踩到第 2 条；`clearEnvironmentBindings()`
没重建才暴露。

### 文档

- 用户文档 `docs-site/integration/options.md`：新增「装配档位（宿主首选）」与
  **「能力域装配」**两节（后者此前**完全没有**——13 个域、两个预置、自定义域、
  `CapabilityContext`、中断义务、以及"域装配动不了①②类"的边界都是首次成文）；
  速查表补 `withLevel` / `withDomains` / `withPreset` / `presetFull` / `presetPure` /
  `withNoFirstClassValues`。
- 设计文档：新增 §4.5.1（档位三条不变量）与 §12.6（档位落地 + 两个后遗症）。

### 用例

`xisp_tests/src/level_test.cj` 6 条：档位内容 / 严格包含 / 独占装配 / 与沙箱叠加 /
`replace` 后一等值仍在 / `withNoFirstClassValues` 仍生效。

**验证**：`cjpm build` 通过；`cjpm test` **554/554**；`check-examples.sh` 22/22；
`scripts/check-members.sh` 通过。

**完成时间**: 2026-11-08（分支 `feat/r5rs-symbol-layering`，未合 master）

---

## M25: 合入 master 并发布 0.6.0 ✅

### 合并

`feat/r5rs-symbol-layering`（28 个提交）以 **`--no-ff` 合入 master**，保留分层历史
（合并提交 `feat!: R5RS 级符号分层 —— 可替换性与能力域装配`）。

### 版本推进

按 workspace 产品语义（判据 4）整产品 **0.5.0 → 0.6.0**：

- `cjpm ws bump 0.6.0 -w` 更新 5 个已发布成员的 `version` 与 6 处成员间依赖版本；
- `xisp_tests` / `xisp_examples` 两个不发布成员一并同步（`cjpm ws` 不碰它们，
  但它们的依赖指向 0.5.0，不统一会让 `scripts/check-members.sh` 报不一致）；
- `repl/src/version.cj` 的 `@ModuleVer("…")` 字面量是**清单读不到时的 fallback**，
  同步改为 0.6.0；
- 清理并重建 `cjpm.lock`（`cjpm ws bump` 不触碰 lock；成员锁在 workspace 构建下不重新生成）。

### 用户可见的迁移说明

`README.md` 新增「0.6.0：破坏性变更与迁移」一节（此前徽章还停在 0.4.1）：

| 变更 | 影响 | 怎么改 |
|---|---|---|
| `LispValue` 新增 `External` 变体 | 宿主侧 match 变为非穷尽 | 补 `case External(_) => …`，编译器逐处指出 |
| 错误一律中止求值链 | 此前多处静默吞掉 | 依赖"出错后继续"的脚本要显式处理；绑定初值出错不建立绑定 |
| 内置域重新划分 | `print` 拆 `string`/`print`、`logic` 拆 `logic`/`predicates`、新增 `aliases` | 用默认装配或 `presetFull`/`presetPure` 的宿主无需改动 |

另列出新增能力（档位、能力域装配、外部值接缝、新内建、②类一等值、可替换性）。
`docs-site` 的依赖示例版本号同步（`modules.md` / `embedding.md` / `options.md`）。

### 发布结果（2026-11-08）

私有仓预演 → 中心仓按拓扑序逐个发布，**5 个成员全部 `cjpm publish success`**：

| 成员 | 中心仓 `0.6.0` 索引 | 制品 | 顶层内容 |
|---|---|---|---|
| `ystyle::xisp` | ✅ | 200 | README.md / cjpm.toml / src（58 个 .cj，含 7 个测试） |
| `ystyle::xisp_terminal` | ✅ | 200 | 同上（5 个 .cj） |
| `ystyle::xisp_bc` | ✅ | 200 | 同上（8 个 .cj） |
| `ystyle::xisp_repl` | ✅ | 200 | 同上（11 个 .cj） |
| `ystyle::xisp_cli` | ✅ | 200 | 同上（1 个 .cj） |

制品核对：5 个 `.cjp` 解包后**顶层只有 `README.md` / `cjpm.toml` / `src`**，
无 `docs` / `docs-site` / `examples` / `tests` / `AGENTS.md`；索引声明的 `sha256sum`
与下载到的制品内容**逐字节一致**。

tag `v0.6.0` 已推送到 `gitcode.com/ystyle/xisp`（master 同步到 `fe95097`）。

### 发版过程中踩到并记录的三件事

1. **`cjpm bundle` 非确定性**：同一份源码连续两次 bundle 的 `.cjp` 字节不同（gzip 时间戳）。
   于是"同版本覆盖重发"会让私有仓的索引 sha 与制品字节**错开**，下游再拉就报
   `package was broken while downloading …`。对策：发布一律**只发一次**；预演重复发时
   必须重新核对索引 sha 与下载字节，不一致就再发一次直到一致。
2. **cjpm 的索引缓存不区分 registry**：切到私有仓发布后，本地缓存仍是官方仓的视图，
   下游 bundling 报 `no available version for module … by require '0.6.0'`。
   对策：每次发布前 `rm -rf ~/.cjpm/repository/index/ystyle`（或 `cjpm update`）。
3. **中心仓同步延迟**：`publish success` 之后索引与制品分别延迟约 1~3 分钟。
   按 skill 的有限次重试（1/3/5 分钟）逐个确认 `index` 出现 `"version":"0.6.0"` 且
   `/pkg/...` 返回 200，再发下一个依赖方 —— 否则下游 bundle 会因解析不到上游而失败。

---

## M26: 三份设计文档（JSON / 异步 / 网络）✅

把散在讨论里的结论固化成文档，避免下次重新捞。三份都只做设计、不开工。

| 文档 | 核心决策 |
|---|---|
| [`docs/plans/2026-11-17-json-design.md`](docs/plans/2026-11-17-json-design.md) | 独立模块 `xisp_json`（不进 core，保零依赖红线）；依赖 `gjson 1.2.2`（中心仓 default org、零依赖、**MulanPSL-2.0** 需带声明）；两层 API（路径取值 + 解析成树）；整数形态给 `Int` 其余 `Float`；路径不存在 → `nil` 不是错误；**首版只读**，写 JSON 另立（自己手写序列化） |
| [`docs/plans/2026-11-17-async-design.md`](docs/plans/2026-11-17-async-design.md) | core 内 + 能力域 `async`；**三项前置改造**（`defineVersion` 线程局部、JIT 子线程禁用、环境懒加锁）；共享环境树 + 写锁；每线程一个 Evaluator；错误是值；cancel 接中断；`spawn` 必须特化不能整树回退 |
| [`docs/plans/2026-11-17-net-design.md`](docs/plans/2026-11-17-net-design.md) | 独立模块 `xisp_net`；原语层 **fetch 形态**、axios 留 Lisp 宏；响应用 `HashMap` + `:max-body-bytes` 防 OOM；错误分两层（传输层 → `NetworkError` / 4xx·5xx → 数据流）；`urlChecker` 域名白名单 + 默认不注册；**TLS vs `--static` 是开工第一件事** |

### 写文档时查出并纠正的两处过时结论

1. **「`HashMap` 没有字面量语法，要手工扫 `:key value`」—— 已不成立。** 实测 `{:a 1 :b 2}` 字面量、嵌套、`let` 解构（含嵌套）全部可用。所以网络请求的 options 就是个普通 `HashMap` 参数，不需要任何特殊扫描逻辑。
2. **「`LispValue` 没有宿主对象/实例」—— 已部分不成立。** 0.6.0 加了 `External`，但**仍无成员访问语法**（全仓无 `member-access`），所以「闭包 + 状态当对象」的路子依然成立，`(client.get url)` 仍写不出来。

### 两个硬约束（查代码得到，不是推测）

- `Environment.defineVersion` 是 `static var`、`ArithVersionCell` 是无锁可变类 → 多线程 `value += 1` 会丢递增 → **缓存该失效却未失效 → 查到旧绑定（语义错，不只是慢）**；
- `jitCurEnv`（`xisp_bc/src/jit_runtime.cj:25`）是包级可变全局，且 `jit_runtime.cj:251` 直接改写它 → **JIT 完全不能多线程**。对照：`BytecodeVM.registers` 是实例字段，BC 每线程一个实例即可。

### 顺序

**JSON → 异步 → 网络**。JSON 零依赖零未知可立刻做；异步改核心且是网络的前置；网络等 TLS 实测。

**验证**：三份文档均为设计稿，不改代码，故本次无 `cjpm test` 相关变更；文档里的事实断言（HashMap 字面量、static var、jitCurEnv、ErrorType 8 臂、gjson 只读）逐条核实过。

---

## M27: JSON 能力落地（新成员 `xisp_json`）✅

按 [`docs/plans/2026-11-17-json-design.md`](docs/plans/2026-11-17-json-design.md) 实现，
一次性做完（含文档、测试、制品核对）。

### 新增成员

```
xisp_json/
├── cjpm.toml        # 依赖 ystyle::xisp + gjson 1.2.2；include 锚定 /src；元数据齐全
├── README.md        # 用法 + 映射规则 + 错误语义 + MulanPSL-2.0 声明
└── src/
    ├── json.cj      # resultToLisp / numberFromRaw / 四个符号 / jsonDomain()
    ├── options.cj   # withJson()
    └── json_test.cj # 白盒 7 条
```

workspace 成员 **7 → 8**。制品核对：`xisp_json-0.6.0.cjp` 顶层只有
`README.md` / `cjpm.toml` / `src`，无 `docs` / `examples` / `tests` / `AGENTS.md`。

### 四个符号

| 符号 | 语义 |
|---|---|
| `cangjie::json-get` | 路径取值，不存在 → `nil` |
| `cangjie::json-get-many` | 批量取值，一次扫描（避免大 JSON 反复重扫） |
| `cangjie::json-parse` | 解析成 `LispValue` 树 |
| `cangjie::json-valid?` | 语法检查 |

### 关键实现点

- **整数不丢整数性**：按 `raw` 原始文本判形态（不含 `.` / `e` / `E`）→ `Int`，否则 `Float`。
  用 `raw` 而不是 `num`（`Float64`），后者超 2^53 丢精度；
- **语法校验**：gjson 的 `parse` 对非法输入**静默返回 Null**（不抛），所以必须先 `valid`
  再解析 —— 否则非法 JSON 会变成 `nil`，与"语法错报 `SyntaxError`"的契约冲突；
- **import 别名**：gjson 的 `parse` / `get` 与 `std.convert` 的 `Parsable.parse` 重名，
  逐个改名引入（`gjsonParse` / `gjsonGet` / …），否则解析到错误目标；
- **空数组 = `nil`**：xisp 里 `list()` 对空数组返回 `Nil`，所以 `[]` 与 `null` 映射后
  不可区分。这是语言既有语义（`'()` = `nil`），不为新能力破例，文档里写明。

### 两处设计稿与实现不符（已订正设计文档）

1. **`presetPure` 不会自动纳入外部域** —— 原设计 §9 写"属性正确就会进 `presetPure`"，
   实际 `presetPure()` 只遍历 `coreDomains()`，外部模块的域必须由宿主显式装配
   （`withJson()` 就是入口）；
2. **空数组与 `null` 都是 `nil`** —— 原设计 §5 只说"array → Cons 列表"，没考虑空数组
   在 xisp 里就是 `nil`。

### 测试（共 20 条，全部三后端）

- 白盒 `xisp_json/src/json_test.cj` 7 条：整数形态判定、数字映射（含 Int64 边界与越界回落）、
  六个变体映射、object/array/嵌套映射、参数辅助函数；
- 契约 `xisp_tests/src/json_test.cj` 13 条：四个符号装上、路径取值、路径不存在返 `nil`、
  批量取值、整数不丢整数性、解析成树、空数组=nil、语法检查、`SyntaxError`、参数错误、
  错误中止求值链、域属性与独占装配、**`testDocExamples`（把用户文档 25 条示例逐条断言）**、
  综合用例。

`testDocExamples` 是这轮加的一道防腐化闸：文档里的 `=> 输出` 全部变成断言，改行为没改文档会红。

### 用户文档

- 新增 `docs-site/api/json.md`（全部示例经实测后写入，并由 `testDocExamples` 钉住）；
- `docs-site/api/index.md` 新增「可选模块的能力」分节（不计入核心内置的 115 个）；
- `docs-site/.vitepress/config.mjs` 侧边栏加「可选模块 → JSON」；
- 根 `README.md` 模块表 7 → 8；`AGENTS.md` 项目结构补 `xisp_json/`。

### 验证

`cjpm test` **575/575**；`check-examples.sh` 22/22；`cjpm ws check` 通过
（8 个成员版本一致）；`scripts/check-members.sh` 通过（8 个成员）。

### 待办（发版相关）

**产品版本需要推进**：`xisp_json` 是第 6 个发布成员，而 0.6.0 已随 5 个成员发布过。
同一产品版本对应两个不同的成员集合会造成混乱，所以发版时应 `cjpm ws bump 0.7.0`，
不能沿用 0.6.0。本次按"不 bump、不 publish"执行，版本推进留待决定。

---

## M28: 异步能力落地（spawn + Future）✅

按 [`docs/plans/2026-11-17-async-design.md`](docs/plans/2026-11-17-async-design.md) 实现。

### 三项前置改造（都是"不做则语义错"，不是性能问题）

| # | 问题 | 修法 |
|---|---|---|
| 1 | `ArithVersionCell.value = value + 1` 是**非原子读-改-写**，多线程同时 `define` 会丢递增 → 某线程缓存该失效却没失效 → **查到旧绑定（语义错）** | 改用 `AtomicInt64` + `bump()`；**刻意不提供 setter**，唯一修改入口就是原子的 |
| 2 | `Environment.bindings` 是 `std.collection.HashMap`，并发读写会坏 | `bindingsLock: ?ReadWriteLock` **懒分配**：未 spawn 时 `None`（零锁零分配），`spawn` 时 `shareAcrossThreads()` 沿 parent 链标记并分配。8 个访问方法拆成「加锁外壳 + `*Unlocked` 实体」；`set!` 的父链递归在**锁外**，避免交叉死锁 |
| 3 | `BytecodeVM` 有 3 个类级 `static`（函数表 / 全局引用缓存 / 函数 id 映射），JIT 有 8 处包级 `var` | **子线程一律走 AST**（见下） |

### 关键决策：子线程走 AST 是正确性要求，不是性能妥协

设计稿原本写「BC 原则上可以（`registers` 是实例字段）」。**错了** —— 漏看了 3 个 static。
更要紧的是 `functionTable` / `funcIds` 承载**跨线程语义**：字节码的 `Closure` 里存的是
VM 内部函数 id，跨 VM 传递后 id 对不上。改成实例字段会打破"闭包可传递"。

而 AST 的闭包是 `Procedure(参数, 体, 环境)` —— 纯数据，天然跨线程可用。

### API

| 符号 | 说明 |
|---|---|
| `(spawn expr)` | ②类求值器拦截；实参在新线程求值 |
| `(future-get f)` / `(future-get f ms)` | 阻塞取结果；失败抛给调用方（fail-fast） |
| `(future-try-get f)` | 非阻塞；未完成给 `nil` |
| `(future-done? f)` / `(future-pending? f)` | 状态谓词 |
| `(future-ok? f)` / `(future-error f)` | **容错路径**：阻塞到完成，只返回 Bool / 字符串，故不触发中止 |
| `(future-cancel f)` | 发取消请求（协作式） |

### 订正设计稿 §7（最严重的一处）

原设计写「`future-get` 返回错误值但不中止调用方，用 `(if (error? r) …)` 判断」。
**做不到**：0.6.0 的统一语义是"Error 参与求值链就中止"，`let` 绑定初值那一步就断了；
而且 `error?` 谓词根本不存在，即使加上也没用（实参求值先出错）。

改为两条路：`future-get` fail-fast；容错用 `future-ok?` + `future-error`。

### 域与选项

- 能力域 `async`（`escapable: true` / `hostPolicy: true` → 被 `presetPure` 排除），
  域数 **13 → 14**；
- **`spawn` 不在域的 `symbols` 里** —— 它是②类、不注册到环境，域装配动不了它。
  要禁用并发用 `withNoConcurrency()`。

### 测试（13 条，`xisp_tests/src/async_test.cj`）

基本语义 / `set!` 与 `define` 对父可见 / 失败处置两条路 / Future 操作与谓词 /
带超时 / 取消 / `spawn` 参数个数 / 非 Future 参数 / `withNoConcurrency` /
**版本号并发递增不丢（4 线程 × 20000 = 80000，零丢失）** / 环境共享标记与传播 / 三后端一致。

**测试纪律：不用 `sleep` 做时序等待** —— 需要确定状态时先 `future-get` 再断言；
因此不断言"刚 spawn 完必然 pending"这类竞态，超时分支也只验证"参数被接受"。

### 验证

`cjpm test` **589/589**；`check-examples.sh` 22/22；`cjpm ws check` 与
`scripts/check-members.sh` 均通过；`docs-site` 构建成功。

### 用户文档

- 新增 `docs-site/api/async.md`（示例全部实测；含"环境共享""失败两条路""取消是协作式的"
  三个提醒，以及子线程走 AST、环境锁懒分配两个实现说明）；
- `docs-site/api/index.md` 内置函数表加并发行（合计 115 → 123）；
- `docs/design.md` §5 的 `(future.get)` 方法调用写法订正为一等函数。

---

## M29: 网络能力落地（新成员 `xisp_net`）✅

按 [`docs/plans/2026-11-17-net-design.md`](docs/plans/2026-11-17-net-design.md) 实现。
workspace 成员 **8 → 9**。

### 最关键的一件事：TLS vs `--static` 实测通过

设计稿把这条列为"唯一可能推翻方案的点"。实测结论：**不冲突**。

| 项 | 结果 |
|---|---|
| 库 `import stdx.net.http` / `stdx.net.tls`，无 `--static` | ✅ |
| 可执行 `--static`，依赖该库 | ✅ |
| `ldd` 产物 | 只有 libstdc++/libm/libc/libgcc_s —— **没有 libssl.so** |
| 真实 `https://httpbin.org/status/200` | ✅ 200 |
| 真实 `http://httpbin.org/status/200` | ✅ 200 |

原因：stdx 的 OpenSSL 是**运行时动态加载**（随 `libcangjie-dynamicLoader-opensslFFI.a`
静态进产物），链接期没有 `libssl.so` 依赖。原先列的三个备选方案都不需要。

另一个必须知道的细节：`ClientBuilder()` 默认不带 TLS，HTTPS 会报
`TLS must be configured when HTTPS requests are sent`，必须显式 `.tlsConfig(TlsClientConfig())`。

### 符号（八个）

`cangjie::http-request` / `http-get` / `http-post` / `http-put` / `http-delete` /
`http-patch` / `http-head` / `url-encode`。

**原语层是 fetch 形态**（薄、正交、返回完整响应），axios 那层（baseURL 继承、拦截器、
自动重试）留给 Lisp 宏 —— 那正是宏系统该干的。

请求 `opts` 就是普通 `HashMap`（map 字面量已支持）：`:timeout` / `:headers` / `:body` /
`:max-body-bytes`。响应：`{:status :ok :headers :body :url}`。

### 错误分两层

| 情况 | 结果 |
|---|---|
| DNS / 连接拒绝 / 超时 / TLS 失败 | `Error(NetworkError)` |
| **HTTP 4xx / 5xx** | **正常数据流**，看 `status` |

`ErrorType` 加了第 9 个变体 `NetworkError`。加的时候编译器强制补了两处穷尽 match
（`name()` 与 `operator ==`）—— 0.6.0 加的 `name()` 正是为此。

顺带把 `repl/src/highlighter.cj` 里手写的一份 ErrorType→String 映射删掉，改用 `name()`：
手写的那份在加变体时编译器不强制，容易漏。

### 安全默认

- **默认不注册**，必须 `withNetwork([...])` 显式给白名单；
- **空白名单 = 全部拒绝**（不是"允许所有"）；
- 匹配目标是 URL 的 **host**，避免 `https://evil.com/?x=https://good.com` 前缀绕过；
- `*.example.org` **不匹配** `example.org` 本身（要连主域就写明）；
- **不跟随重定向**（3xx 原样返回）—— 跟随要每跳校验 host，首版宁可不跟；
- 响应体上限默认 8 MiB（stdx 客户端整包缓冲，不设限会 OOM）。

### 实现中定下的几件事

- **每次请求新建 `Client`，用完 close**：`Client` 线程安全性未确认，而 `spawn` 之后
  多线程会并发调网络；共享实例等于埋竞态。代价是每次多一次握手；
- **响应头按 `Iterable<(String, Collection<String>)>` 遍历**：同名多值（`Set-Cookie`）
  单值给字符串、多值给列表；
- **`url-encode` 手写十六进制查表**，不依赖 `toString(radix:)` 的形态。

### 测试 11 条，默认不依赖外网

白盒（`hostOf` / `hostAllowed` / `urlEncode`）、装配、沙箱拒绝、参数错误全部默认跑；
真实 HTTP/HTTPS 只在 `XISP_NET_TESTS=1` 时跑。两个测试相关教训：

- 第一版"子域放行"真的去连 `http://a.example.org/x`，DNS 失败等几十秒 → 整个用例 **248 秒**。
  改成只验证"主域被拒"（通配放行侧由白盒覆盖）；
- "传输层失败"用例在有 `http_proxy` 时跳过 —— 请求被代理接管后回 502（正常响应），
  测不到直连失败。这是环境差异，按环境跳过而不是放宽断言。

### 工程配套

- `scripts/check-members.sh` 的 `NATIVE_ALLOWED` 加 `xisp_net`（唯一允许平台配置的成员）；
- `.github/workflows/ci.yml` 加 `Ensure stdx env` 步骤 —— 缺 `CANGJIE_STDX_PATH` 时
  cjpm 会报"cjpm.toml 没加依赖"（指向错误方向），前置检查让失败原因一眼可见；
- `xisp_net/README.md` 明确警告这一点，并写明 `--static` 实测结论。

### 验证

`cjpm test` **600/600**；`XISP_NET_TESTS=1` + 无代理时 11/11（真实 HTTP/HTTPS 都通）；
`check-examples.sh` 22/22；`cjpm ws check` 与成员闸门通过（9 个成员）；`docs-site` 构建成功。

### 发版注意（重要）

`xisp_net` 依赖 core 里**未发布**的 `NetworkError`，所以在成员目录单独 `cjpm bundle` 会失败
（依赖从 registry 解析）。发版顺序必须：**先发 core，再发 xisp_net**。
`cjpm ws publish` 按拓扑序处理正好覆盖。

下个版本 **0.7.0**（0.6.0 已随 5 个成员发布过，现在是 9 个成员 + core 有破坏性改动）。

---

## M30: 发版 0.7.0 ✅

整产品 **0.6.0 → 0.7.0**，9 个成员 lockstep。

### 内容

| 能力 | 交付形式 |
|---|---|
| 并发 | 核心内置（`spawn` + `Future`，零外部依赖） |
| JSON | 新成员 `ystyle::xisp_json`（依赖 gjson） |
| HTTP | 新成员 `ystyle::xisp_net`（依赖 stdx） |

破坏性变更两处：`ErrorType` 加 `NetworkError`、新增能力域 `async`（13 → 14）。

### 发布结果（2026-11-17）

7 个发布成员全部 `cjpm publish success`，逐个确认索引与制品就绪后再发下一个：

| 成员 | 索引 | 制品 | 大小 |
|---|---|---|---|
| `ystyle::xisp` | ✅ | 200 | 128KB（59 个 .cj） |
| `ystyle::xisp_terminal` | ✅ | 200 | 6KB |
| `ystyle::xisp_bc` | ✅ | 200 | 53KB |
| `ystyle::xisp_json` | ✅ | 200 | 7KB |
| `ystyle::xisp_net` | ✅ | 200 | 12KB |
| `ystyle::xisp_repl` | ✅ | 200 | 14KB |
| `ystyle::xisp_cli` | ✅ | 200 | 2KB |

**索引 sha256 与下载制品逐字节一致**（7/7）；制品顶层只有 `README.md` / `cjpm.toml` / `src`，
无 `docs` / `docs-site` / `examples` / `tests` / `scripts` / `AGENTS.md`。

tag `v0.7.0` 已推 gitcode 与 GitHub。

### 发版中踩到的一个坑（已堵）

私有仓预演时 `xisp_net` 的 bundle 失败：

```
Error: conflictions occurred between dependencies from central repository:
  - 'ystyle::xisp = "0.7.0"' depended by 'ystyle::xisp_net'
  - 'ystyle::xisp_bc = "0.6.0"' depended by 'ystyle::xisp_net'
```

根因：**`cjpm ws bump` 只改 `[dependencies]`，不管 `[test-dependencies]`**。
`xisp_net` 的 test-dependencies 里钉着 `xisp_bc 0.6.0`，而它又依赖 `xisp 0.6.0`，
与 xisp_net 要的 `xisp 0.7.0` 冲突。报错还指向主依赖，看起来像 `[dependencies]` 写错了。

**已堵**：`scripts/check-members.sh` 新增一条 —— test-dependencies 里 `ystyle::*` 的版本
必须等于产品版本，并写明原因。反向验证过（改回 0.6.0 时闸门会拦）。

### 顺带修的 CI（本轮之前 CI 从 11-08 起一直是红的）

不是新代码问题 —— 第一步 `Install cjpm-ws` 就挂了。真正原因是**环境变量名不匹配**：
setup-cangjie 导出 `CANGJIE_STDX_PATH_STATIC` / `_DYNAMIC`，而 cjpm 的 `bin-dependencies`
按 cjvs 约定写 `${CANGJIE_STDX_PATH}`，变量展开成空 → cjpm 报"cjpm.toml 里没加依赖"
（指向完全错误的方向）。见 M29 之后的 `ci:` 提交。

### 验证

`cjpm test` 601/601；`check-examples.sh` 22/22；`cjpm ws check` 与成员闸门通过；
docs-site 构建成功；CI 全绿（run 44052479092 及之后）。

---

## M31: HTTP 服务端（新成员 `xisp_httpd`）✅

按 [`docs/plans/2026-11-17-httpd-design.md`](docs/plans/2026-11-17-httpd-design.md) 实现。
workspace 成员 **9 → 10**。

### 为什么用 tachyon 而不是 stdx

`xisp_net`（客户端）走 stdx 是因为那里有现成的 HTTP 客户端；**服务端不一样** ——
tachyon（`atomgit.com/ystyle/tachyon`）三个特性正好对上：

| | tachyon | stdx.net.http |
|---|---|---|
| 依赖 | **仅 `std.*`** | stdx + OpenSSL 3 |
| 宿主门槛 | 加个依赖 | **要配 `CANGJIE_STDX_PATH`** |
| 并发模型 | **每连接一协程** | 通用 HTTP 栈 |
| 内存 | 31 MB 稳态 | 291 MB 稳态 |

「每连接一协程」跟 xisp 为 `spawn` 做的「共享环境树 + 写锁」是同一类需求 —— 异步那轮的
改造正好是这里需要的。

### 符号（四个）

`cangjie::httpd-listen`（非阻塞，返回句柄）/ `httpd-shutdown`（优雅关闭、幂等）/
`httpd-addr` / `httpd-running?`。

```lisp
(define srv
  (cangjie::httpd-listen 8080
    (lambda (req)
      {:status 200 :body (str "hello " (hashmap-get (hashmap-get req :query) "name"))})))
```

**路由不做** —— 只给一个 handler，路由用 Lisp 表达（与「axios 那层留给 Lisp 宏」同一原则）。

### 请求是 `HashMap` 快照，不是 ctx

tachyon 的请求上下文**池化复用**：handler 返回后被下一个请求改写。直接交给 Lisp 的话，
一句 `(define saved req)` 之后读到的就是别的请求的数据。所以一律复制成 `HashMap`
（method/path/query/headers/body/cookies/form/host/remote）。

代价是每请求几次分配，但这是**正确性**问题不是性能问题。

响应三态：`HashMap` → 按 `:status/:headers/:body`；字符串 → 200；`nil` → 204；
**`Error` → 500 且不影响后续请求**。

### 顺带修掉四个 core 问题（都不是本模块特有的）

| # | 问题 | 修法 |
|---|---|---|
| 1 | 扩展域拿不到「继承配置」的求值器 → 域里回调的 Lisp 代码**绕过沙箱** | `CapabilityContext` 加 `newEvaluator: () -> Evaluator` |
| 2 | `ctx.invoke` 用的也是裸求值器（0.6.0 起就这样） | 装配时就把宿主策略带过来 |
| 3 | **编译闭包跨求值器调不通**：BC 的 `Closure` 存 VM 内部函数 id，在无后端的求值器上调用报 `AST: closure without bytecode backend`。**`spawn` 也撞同一句话** | `ExecutionBackend` 加 `decompileClosure`（只读函数表）；`Evaluator` 加独立的 `decompiler` 字段（`backend` 有类级可变状态只能在主线程用）；`copyConfigTo` 复制它；`applyProcedure` 无后端时降级成 `Procedure(参数名, AST 体, 捕获环境)` |
| 4 | 域装配的配置快照会过期：`withHttpd()` 排在 `withBytecodeCompiler()` 之前时，子求值器永久缺后端 | `installDomains` 接受**提供者闭包**而不是实例，每次 `newEvaluator()` 现取最新配置 |

第 3 条是这一轮最有价值的意外收获 —— 它同时修了 `spawn` 的既有缺陷。

### 跨仓改动：tachyon 0.2.2

设计稿一度判定「tachyon 现成能满足，不用改」。**实测发现 `visitHeaders` 漏了 Cookie**
（`HeaderTable.cookie` 是专用字段，不在普通头表里）—— 调用方拿到"看起来完整"的头列表
却永远读不到 Cookie。

已修（一行）+ 新增 `HeaderVisitTest`（原先 `visitHeaders` 完全没有测试覆盖）+ 发 **0.2.2**
（索引 sha 与制品一致）。`xisp_httpd` 依赖 `>= 0.2.2`。

### 沙箱

默认**只绑 `127.0.0.1`**、默认**拒绝特权端口**、默认**不注册**。脚本能选的只有端口，
绑定地址是宿主决策 —— 与 `xisp_net` 里「脚本选 URL、宿主给域名白名单」同一条分界。

### 测试 13 条，不依赖外网

响应三态 / 请求快照字段 / **4 次交替请求不串数据** / handler 出错后服务仍正常 /
8 个并发连接 / 特权端口拒绝 / REUSEPORT 语义 / 参数错误 / shutdown 幂等与端口复用 /
三后端一致 / 域属性。

客户端是**手写的最小 HTTP 请求器**（`TcpSocket` 直接发字节）—— 刻意不引 `xisp_net`，
那会把 stdx 拖进本模块的测试依赖。

### 验证

`cjpm test` **614/614**（601 → 614）；`check-examples.sh` 22/22；`cjpm ws check` 与
成员闸门通过（10 个成员）；`docs-site` 构建成功。

### 待办

- 本轮**不发 xisp 新版本**（0.7.0 刚发，属下一版内容）；
- `:multipart` 未做（读文件字段要整块复制，首版价值不匹配）；
- ~~`spawn` 的闭合验证~~ —— 已补 `AsyncTest.testSpawnCompiledClosure`（BC 下编译闭包
  在子线程里调用，含高阶函数把闭包当值传的形式）。

---

## M32: JSON 序列化（`json-dump`）✅

`xisp_json` 的第二批。gjson 只读（没有 encode），所以自己实现。

### 符号

```lisp
(cangjie::json-dump {:a 1 :b (list 1 2)})    ; => "{\"a\":1,\"b\":[1,2]}"
(cangjie::json-dump {:a 1} {:pretty #t})     ; 带缩进
```

| Lisp | JSON |
|---|---|
| `nil` / 布尔 / 数字 / 字符串 | `null` / `true`·`false` / 数字 / 字符串 |
| 列表（proper） | 数组 |
| `HashMap` | 对象 |
| 过程 / 原生函数 / 宏 / 编译闭包 / 外部值 / 错误值 | **`TypeError`**（没有 JSON 对应物，静默丢掉会让调用方拿到截断数据） |

### 两个必须踩对的坑

**一、浮点精度**：仓颉内置的 `Float64.toString()` **只给 6 位小数**（实测 `1/3` → `0.333333`、
`π` → `3.141593`），拿它写 JSON 会静默截断。改用 `.17g`（双精度的可往返精度）。

**二、仓颉的 `format` 不带 `%` 前缀**：写 `"%.17g"` 会抛 `IllegalArgumentException`
（`verifyFloatFormatArg` 的正则里根本没有 `%`）。正确写法是 `.17g`。这个坑试错了好几分钟
—— 所有带 `%` 的格式串全失败，去掉 `%` 立刻正常。

**三、`1.0` 必须写成 `1.0`** 而不是 `1`，否则 `json-parse` 回来变成整数（`(+ x 1)` 行为都变）。

**四、环检测**：`HashMap` 可以把自己装进去（`(hashmap-set! h "self" h)`），
没有深度上限就是无限递归 → 栈溢出而不是错误。上限 64 层。

### 测试

白盒 9 条（标量 / 浮点保小数点 / **浮点不丢精度** / NaN·Inf 拒绝 / 字符串转义 /
列表 / 对象与 pretty / 不可序列化 / **环检测**）+ 契约 5 条（三后端一致：标量、
往返、pretty、拒绝、参数错误）。

验证：`cjpm test` **629/629**（615 → 629）。

---

## M33: 发版 0.8.0 ✅

整产品 **0.7.0 → 0.8.0**，10 个成员 lockstep（8 个发布）。

### 内容

| 能力 | 形式 |
|---|---|
| HTTP 服务端 | 新模块 `ystyle::xisp_httpd`（基于 tachyon，零 stdx） |
| JSON 序列化 | `ystyle::xisp_json` 新增 `cangjie::json-dump` |

**无破坏性变更**（API 只增不改）。顺带修了三个既有缺陷：编译闭包跨求值器调不通
（`spawn` 也撞）、扩展域拿不到继承配置的求值器、域装配的配置快照会过期。

### 发布结果（2026-11-17）

| 成员 | 索引 | 制品 |
|---|---|---|
| `xisp` | ✅ | 130KB / 59 个 .cj |
| `xisp_terminal` | ✅ | 6KB |
| `xisp_bc` | ✅ | 53KB |
| `xisp_json` | ✅ | 11KB（+serialize.cj） |
| `xisp_httpd` | ✅ | 13KB（新） |
| `xisp_net` | ✅ | 12KB |
| `xisp_repl` | ✅ | 14KB |
| `xisp_cli` | ✅ | 2KB |

索引 sha256 与制品逐字节一致（8/8）；制品顶层只有 `README.md` / `cjpm.toml` / `src`。
tag `v0.8.0` 已推两平台。

### 发版中闸门第二次抓到问题

`cjpm ws bump` **不管 `[test-dependencies]`** —— 上一轮发 0.7.0 时为此手工修过，并加了闸门。
这轮 bump 完，闸门立刻报：

```
xisp_httpd/cjpm.toml: test-dependencies 的 ystyle::xisp_bc=0.7.0 与产品版本 0.8.0 不一致
xisp_net/cjpm.toml: test-dependencies 的 ystyle::xisp_bc=0.7.0 与产品版本 0.8.0 不一致
```

**闸门的价值就在这里** —— 上次是人肉踩出来的，这次是自动拦下的。

### 私有仓预演的一个新情况

`xisp_httpd` 依赖 tachyon 0.2.2，而**私有仓里没有 tachyon**（它发在中心仓）——
预演时 bundle 直接报 `no available version for module 'ystyle::tachyon'`。

处置：把 tachyon 0.2.2 也发一份到私有仓。以后凡是有**外部依赖**的成员，预演前都要确认
该依赖在私有仓可见。

### 验证

`cjpm test` 629/629；`check-examples.sh` 22/22；`cjpm ws check` 与成员闸门通过
（10 个成员均 0.8.0）；`docs-site` 构建成功。

---

## M34: 标量数学 + 外部值分派协议（0.9.0）✅

### 起因

`xisp-sci` 做阶段 2 时要 `(+ arr arr)` 和 `(sin arr)`，但 core 缺两块：

1. **算术域没有数学函数** —— 只有 `+ - * / mod round min max sum product`，
   `sin` / `cos` / `exp` / `log` / `sqrt` / `pow` / `abs` / `floor` / `ceil` 一个都没有；
2. **通用内建对 `External` 的分派只做了一半** —— `=` / `<` / `length` / `nth` / 调用已接通，
   但 `+ - * /` 只匹配 `Int` / `Float`，`sum` / `max` / `min` / `product` 只认 `Cons` 链。

### 新增三个能力接口

`core/src/types/lisp_external.cj`，能力接口从 5 个扩到 8 个：

| 接口 | 分派到 |
|---|---|
| `LispExternalArithmetic` | `+ - * /`（`arithLeft` / `arithRight` 两个方向） |
| `LispExternalReducible` | `sum` / `product` / `max` / `min`（`reduceAll(op)`） |
| `LispExternalElementwise` | 一元数学函数（`applyElementwise(fn)`） |

三条设计契约（已写进 `docs/design.md` §5.2）：

- **返回 `None` 表示"这个组合我不支持"**，core 报 `TypeError`。不用"返回 nil"
  是因为那会让 `(+ arr "x")` 看起来算成功了；
- **算术分左右两个方向** —— 减法除法不满足交换律，`(- 1 arr)` 和 `(- arr 1)` 是
  两个不同表达式，不能靠布尔标志让实现方自己倒过来；
- **归约不复用 `LispExternalIndexable`** —— `at(i)` 会把每个元素装箱成 `LispValue`，
  一百万次求和就是一百万次装箱。归约必须由实现方在自己的连续存储上做。

### 标量数学 17 个

`sin cos tan asin acos atan exp log log10 sqrt cbrt pow hypot abs floor ceil sign`

两个约定：

- **结果恒为浮点**（整型入参先转 `Float64`），但 `abs` / `floor` / `ceil` / `sign`
  保留入参量纲 —— `(floor 3.7)` 返回整数 `3`，好让它能直接当下标用；
- **定义域外不抛异常**：`(log 0)` => `-inf`，`(sqrt -1)` => `nan`。
  仓颉 `std.math` 的 `sqrt` / `asin` 对定义域外输入抛 `IllegalArgumentException`，
  而数值计算里 nan 能在算式里传播、让用户看到"这里坏了"并继续处理其余数据。
  为此加了 `safeApplyFloat` 兜底，`log` / `log10` 单独处理 0 处返回 `-inf`。

`hypot` 自己实现（`std.math` 没有），且**不中间溢出**：直接 `sqrt(a²+b²)` 在
`a = 1e200` 时平方已溢出得到 `inf`，正确做法是先除以较大绝对值再乘回去。

### 踩到的坑：算术运算符有求值器快速路径

给 `+ - * /` 加 External 分派后，`(+ a b)` 正常但 **`(- a)` 返回 `nil`**。

根因：`+ - * / < > =` 被**提升成特殊形式**（`core/src/core/eval/arithmetic_fast.cj`，
为跳过函数查找与实参列表构建），求值时不走 `NativeFunc`。`evalSub` 的一元分支是：

```cangjie
case _ => Nil    // 非 Int/Float → 静默返回 nil
```

于是外部值取负落到这里。修法是回退到原生函数 `callNativeArith("-", rest)`，
由它决定是"外部值自己实现取负"还是"类型错误"。

**教训**：给 `+ - * / < > =` 加语义时必须**两条路一起改** —— 快速路径与原生函数。
只顾一处会出现「二元能算、一元返回 nil」这种不对称，而且不报错，特别难发现。

### 测试

新增两个契约测试文件（`xisp_tests/`）：

- `external_dispatch_test.cj` —— 用**测试替身** `VectorBox`（不是真数组，core 不能依赖
  sci）验证三个分派路径。重点钉：减除法的方向、`None` → `TypeError`、N 元折叠顺序、
  长度不一致报错、空归约报错；
- `math_test.cj` —— 17 个标量函数的三后端一致性与错误路径，含定义域外行为、
  `hypot` 大数不溢出、以及"加了外部值分派后 `sum`/`max` 对列表与变参的行为不变"。

### 发版中发现的工具问题

`cjpm ws bump 0.9.0` 之后，两道闸门各自报出了它没改的东西：

| 漏改 | 为什么 |
|---|---|
| `xisp_net` / `xisp_httpd` 的 `[test-dependencies]` | bump 只改 `[dependencies]` |
| `xisp_tests` / `xisp_examples` 的 `version` | bump 只改**发布成员**，测试/示例包不参与 |

有意思的是 `cjpm ws check` **能检测到**这两类问题（报"成员依赖 … 应为 v0.9.0"），
只是 `bump` 不修。也就是说 check 与 bump 的口径不一致 —— 这次仍是手工补的 4 处。

（上一轮 0.8.0 的结论是"cjpm-ws 0.1.6 已覆盖 test-dependencies"，实际只覆盖了
`check` 一侧。要改 `bump`，见看板。）

### 发布结果（2026-11-19）

8 个发布成员全部 `cjpm publish success`：

| 成员 | 索引 | 制品 | 大小 | .cj |
|---|---|---|---|---|
| `ystyle::xisp` | ✅ | 200 | 138KB | 59 |
| `ystyle::xisp_terminal` | ✅ | 200 | 6KB | 5 |
| `ystyle::xisp_bc` | ✅ | 200 | 55KB | 8 |
| `ystyle::xisp_httpd` | ✅ | 200 | 13KB | 4 |
| `ystyle::xisp_json` | ✅ | 200 | 12KB | 4 |
| `ystyle::xisp_net` | ✅ | 200 | 12KB | 3 |
| `ystyle::xisp_repl` | ✅ | 200 | 15KB | 11 |
| `ystyle::xisp_cli` | ✅ | 200 | 3KB | 1 |

**索引 sha256 与下载制品逐字节一致（8/8）**；制品顶层只有 `README.md` / `cjpm.toml` / `src`。

### 发版中踩到的一个真坑：本地索引缓存与服务端的时序

`cjpm ws publish` / `workspace-release.sh publish` 对官方仓**一律拒绝**（设计如此），
中心仓只能按拓扑序手工 `cd <member> && cjpm bundle --skip-lint && cjpm publish`。

手工发时撞上一个连锁问题：`xisp` 发完后立刻发 `xisp_bc`，报

```
Error: no available version for module 'ystyle::xisp' by require '0.9.0'
```

而当时中心仓的制品 URL **已经是 200**。查本地缓存才发现真因：

```
~/.cjpm/repository/index/ystyle/xi/sp/xisp_bc   ← 只有 0.6.0 / 0.7.0 / 0.8.0
```

**`cjpm` 的本地索引缓存更新有滞后**：制品能下载（走 `/pkg/`）、但索引文件（走 `/index/`）
还是旧的，于是依赖解析失败。这个错误的措辞 `wrong format with dependency` 极具误导性
—— 看起来像 `cjpm.toml` 写错了，实际是缓存没刷新。

处置：**每发完一个被依赖的成员，等它的 `/pkg/` 返回 200 后 `rm -rf ~/.cjpm/repository/index/ystyle`
再重试**（只删缓存不够，要等服务端索引真的更新，否则清完又拉回旧的 —— 我第一次清了就白清）。

另外 `[test-dependencies]` 在 workspace 里**不走本地成员解析**，同样要等对应版本在中心仓
索引可见才能 bundle —— `xisp_httpd` / `xisp_net` 的测试依赖 `xisp_bc`，就是卡在这。

---

## M35: 阶段 3 联动修复 —— `ctx.invoke` 的配置快照

### 问题

`xisp-sci` 的 CSV 流式遍历 `cangjie::csv-each` 在**字节码后端**下报：

```
[RuntimeError] AST: closure without bytecode backend
```

AST 后端正常。根因在 core：

`CapabilityContext.invoke`（`domains_preset.cj`）在**域装配时**把宿主配置
`copyConfigTo` 进去一次，之后就固定了。但域装配顺序不确定 —— `withCsv()` 排在
`withBytecodeCompiler()` 之前时，那次快照里 `decompiler` 还是 `None`，于是域里的
回调永远调不动编译闭包。

这与 0.8.0 修的「域装配的配置快照会过期」是**同一类问题**，但当时只改了
`ctx.newEvaluator`（用 provider 每次取新配置），漏了 `ctx.invoke`。

### 修复

`invoke` 闭包在每次调用前刷新一次配置：

```cangjie
let invoke = { fn, args =>
    match (provider) {
        case Some(p) => p().copyConfigTo(evaluator)
        case None => ()
    }
    evaluator.applyFunction(fn, args)
}
```

开销是十几个字段的赋值，相比"回调根本不能用"可以接受。

### 影响面

所有**域里回调 Lisp 函数**的能力都受益：`csv-each`、未来的 `array-map`、
`httpd` 的 handler 回调等。此前它们只在 AST 后端可用。

xisp 653 测试全过，无回归。

（按约定本轮不发版 —— `xisp-sci` 用 path 依赖顶着，等数组模块稳定后统一发。）

> **遗留（M39 补）**：这次只在 provider **不为 `None`** 时生效。而默认装配路径
> `LispInterpreter.init()` → `registerAll(env)` → `installDomains(env, presetFull())`
> **根本没传 provider**，于是 core 域走 `case None` 分支，刷新从未发生。
> 当时没暴露是因为 core 域里没有需要 `invoke` 的函数 —— 直到 M39 加入 `attempt`。

---

## v0.9.2（2026-11-19）

修 `CapabilityContext.invoke`：域装配时快照的宿主配置会过期，`withCsv()` 排在
`withBytecodeCompiler()` 之前时 `decompiler` 还是 `None`，域里的回调在字节码后端
永远调不动编译闭包。改成每次调用前刷新。

一处改动（`domains_preset.cj`，+15 -1），653 测试全过。

**这是 xisp-sci 0.3.0 的前置**：`csv-each` / `group-agg` / `fmin` / `rk4` 全走这条路。

8 个成员已发官方中心仓（索引 + 制品均验证，制品解包核对通过：顶层只有
README.md / cjpm.toml / src）。

---

## M36: 词法器非法 Rune 零进度（合入 GitHub PR #1）

外部 PR（`fix/lexer-invalid-rune-progress`，zhouyunding）修 `Lexer.nextToken()`
末级分派对非法字符的处理。

### 问题

末级的 `else` 无条件调用 `readSymbol()`，而 `readSymbol()` 只在 `isSymbolChar`
成立时才前进。`|` / `~` / emoji / NUL / 全角空格这类字符没有任何分支认领，
`readSymbol()` 循环零进度、返回空 `Symbol`；`tokenize()` 的
`while (token != Token.EOF)` 于是永不结束——REPL 里输入一个 `|` 就挂住，
跑含这类字符的 `.lisp` 文件同理。合法输入不受影响、非法输入不终止的静默挂死，
比直接报错难查得多。

### 修复

末级分派先判 `isSymbolChar`：合法符号沿用 `readSymbol()`，其余消费一个 Rune
并返回既有的 `Token.Error("Syntax error: unexpected character ...")`。
`Parser.parseExpression()` 本来就把 `Token.Error` 转成 `ErrorType.SyntaxError`，
公开 API 不变。守卫处补了注释说明「必须消费」的契约，防止被当成冗余判断删掉。

### 验证

- 基线（`98a941b`，0.9.3）：`Lexer("|")` 两次 `nextToken()`，第二个不是 EOF、
  第一个不是 Error —— 问题在合入前仍成立。
- 全工作区 `cjpm test`：657 通过（653 既有 + 4 新增）。
- 没有加「`tokenize()` 会终止」的直接断言：守卫被删时该用例会挂死而不是失败，
  宁可沿用 `nextToken()` 前进的间接断言。

### 遗留（已另立卡）

- `skipWhitespace()` 只认 `isAsciiWhiteSpace()`，全角空格 / NBSP / U+2028
  现在报 `unexpected character`（改前是死循环）。**M37 已修。**
- 同文件 `readInterpolateString()` 在 `parts` 为空时用 `parts[parts.size - 1]`：
  `#"` 之后紧跟转义的输入（如 `#"\n"`）实测抛 `index: -1`，合法输入上的崩溃。

---

## M37: 词法器按 Unicode 空白分词（全角空格等）

M36 合入后暴露出来的相邻缺口。

### 问题

`skipWhitespace()` 只认 `isAsciiWhiteSpace()`（0x09–0x0D 与 0x20）。中文输入法下
极常见的全角空格 U+3000、NBSP U+00A0、行/段分隔符 U+2028 / U+2029、NEL U+0085
都不算空白：M36 之前它们让词法器死循环，M36 之后变成
`unexpected character '　'` —— 从挂死变成误报语法错误，对中文用户仍然是错的。

### 修复

`skipWhitespace()` 改用 `Rune.isWhiteSpace()`（`std.unicode.UnicodeRuneExtension`，
按 Unicode White_Space 属性判断，正好覆盖上面这些字符）。

顺带给「非法 Rune」的错误信息补上码点：`unexpected character '|' (U+007C)`。
控制字符 / 不可见字符只看字面量认不出是哪一个；码点用
`UInt32(r).format("04X")`（`std.convert.Formattable`），至少补到 4 位。

### 验证

- 词法器：`a<空白>b` 六种 Unicode 空白都切成两个符号；行首 / 括号内的全角空格
  不产生 token；`(+ 1　2　3　4　5　6)` 整表对照。
- 契约层：`(define　x 1)` / `(+ 1\u{00A0}2)` / `(+ 1\u{2028}2)` 均无语法错误；
  `|` 的错误信息包含 `U+007C`。
- 全工作区 `cjpm test`：662 通过（657 + 5）。

### 遗留

`readInterpolateString()` 的 `parts[-1]` 崩溃（M36 里登记）。**M38 已修。**
---

## M38: 插值字符串以转义开头不再越界

M36 登记的第二个遗留问题。

### 问题

`readInterpolateString()` 读到转义时直接 `parts[parts.size - 1] += ...`。转义出现在
`#"\n"` 这类输入的第一位时 `parts` 还是空的，于是抛 `index: -1` —— 这是**合法输入**
上的崩溃，不是语法错误，异常还会穿出 `tokenize()` 到调用方。

### 修复

把「追加到最后一个片段」收成一个 `appendPart(parts, content)`：`parts` 为空时先建
一个片段。转义分支先 `match` 解码成字符串再走同一个追加路径，顺带把 6 处重复的
`parts[parts.size - 1] += ...` 收敛掉 —— 是去掉这一类错误，不是特判开头一位。

### 验证

- 词法器：`#"\n"` / `#"\tA"` / `#"\nworld"` 都产出单个 `Token.String`，内容与预期一致。
- 契约层：`evaluator.eval` 之后 `#"\n"` → `Str("\n")`、`#"\tA"` → `Str("\tA")`。
- 全工作区 `cjpm test`：664 通过（662 + 2）。
---

## v0.9.4（2026-11-29）

词法器三处修复，全在 `core/src/parser/lexer.cj`：

1. **非法 Rune 零进度**（GitHub PR #1，作者 zhouyunding）：`nextToken()` 末级分派对未认领的
   Rune 直接调 `readSymbol()`，后者零进度返回空 `Symbol`，`tokenize()` 永不 EOF。
2. **空白按 Unicode 判定**（M37）：`skipWhitespace()` 改用 `Rune.isWhiteSpace()`；
   非法字符的报错补码点（`U+007C`）。
3. **插值字符串以转义开头**（M38）：`#"` 后第一位是转义时 `parts[-1]` 越界，
   异常穿出 `tokenize()`。

8 个发布成员 lockstep 0.9.3 → 0.9.4（成员间依赖 11 处）。

### 发版记录（含一条更正）

1. **`[test-dependencies]` 早就修好了，是我误报**：`cjpm ws bump` 自 cjpm-ws **0.1.7**
   （2026-11-20，`src/sync.cj` 的 `targetsFor` 补了 `testDeps`）起就会改
   `[test-dependencies]`。0.9.3 发版时本机装的还是 0.1.6，所以那轮确实漏；本轮（0.9.4）
   装的是 0.1.7，bump **已经改了**，我随后那两条 `sed` 是空操作，却按旧笔记写成了
   「第三轮复现」。
   复核方法：干净 worktree 上 `cjpm ws bump 0.9.5 -w`，`xisp_httpd` / `xisp_net` 的
   `[test-dependencies]` 都会变成 0.9.5；`~/.cjpm/bin/cjpm-ws` 与
   `cjpm-ws/target/release/bin/cjpm-ws` 的 sha256 一致（都是 0.1.7）。
2. **真正仍要手工补的是测试/示例包的 version**：`sync` 按设计只遍历**已发布成员**，
   `xisp_tests` / `xisp_examples` 不参与；本轮这两处是手工改的。
3. **成员自己的 `cjpm.lock` 不在 bump 里**：6 个成员的 lock 是 bundle 时才变成 0.9.4 的，
   本轮随发版结果一起提交。
4. **bundle 需要 stdx 环境**：漏了 `eval "$(cjvs stdx-env bash)"` 时，`xisp_net` 报
   `imports package 'stdx.net.http' ... not added as a dependency` —— 措辞指向
   `cjpm.toml` 漏依赖，实际是 `CANGJIE_STDX_PATH` 展开为空。本轮为此中断过一次发布
   （已发的 xisp / xisp_bc / xisp_httpd / xisp_json 不受影响，补齐环境后从 xisp_net 续发）。

### 发布结果（2026-11-29）

| 成员 | 索引 | 制品 | 大小 | 文件 / .cj |
|---|---|---|---|---|
| `ystyle::xisp` | ✅ | 200 | 140940 | 61 / 59 |
| `ystyle::xisp_bc` | ✅ | 200 | 55020 | 10 / 8 |
| `ystyle::xisp_httpd` | ✅ | 200 | 13483 | 6 / 4 |
| `ystyle::xisp_json` | ✅ | 200 | 11651 | 6 / 4 |
| `ystyle::xisp_net` | ✅ | 200 | 12425 | 5 / 3 |
| `ystyle::xisp_terminal` | ✅ | 200 | 6322 | 7 / 5 |
| `ystyle::xisp_repl` | ✅ | 200 | 14885 | 13 / 11 |
| `ystyle::xisp_cli` | ✅ | 200 | 2644 | 3 / 1 |

索引 sha256 与下载到的制品逐字节一致（8/8）；制品顶层只有 `README.md` / `cjpm.toml` / `src`，
没有 `docs/` `docs-site/` `examples/` `tests/`；成员间依赖全部指向 0.9.4。

tag `v0.9.4` 已推送到 gitcode 与 GitHub 镜像。




---

## M39: 错误恢复 —— `attempt` / `attempt-or` ✅

> 触发点：下游 `atelier` 升级到 xisp 0.9.4 时，PTC 运行循环里
> 「尝试 A，失败就做 B」写不出来，且**失败原因被后续表达式掩盖**。

### 问题

0.6 起错误一律短路传播（参数位置、`define`、表达式序列都不绑定错误值）：

```lisp
(define r (tools::rm_rf {}))    ; 失败时 r 根本没绑定
(+ r 1)                         ; → Undefined variable: 'r'
;; 真正的原因 "denied by trust gate" 被这条表达式的错误盖掉了
```

在长脚本里，这个「错误 × 错误」的叠加会把排障方向带偏到完全无关的地方。

### 为什么不必改求值器

错误是 `LispValue.Error(...)` —— **一个值**，不是 Cangjie 异常。短路发生在求值器
把子表达式结果往上抛的地方，不是错误的固有属性。

`CapabilityContext.invoke` 跳过了那个上下文，返回 `LispValue` 本身
（`applyFunction` 的所有出错路径都**返回** `Error` 值，不抛异常）。
所以一个普通高阶函数就够。

代价是**必须接受 thunk**：
`(attempt (lambda () ...))` ✅ ／ `(attempt expr)` ❌（后者在参数位置就短路了）。
这不是设计选择，是语义决定的。

### 契约

```lisp
(attempt (lambda () 42))                 ; → {:ok #t :value 42}
(attempt (lambda () (undefined-fn)))     ; → {:ok #f :kind "UndefinedFunction" :message "..."}
(attempt-or (lambda () risky)            ; 成功 → 裸值
            (lambda (err) fallback))      ; 失败 → fallback 的结果
```

`attempt-or` 成功时**不包一层** —— 常见路径保持轻量。

### 域划分

新建 `control` 域（`escapable: true`），而不是并进已有的 `error` 域。
理由：`error` / `raise` / `assert` 只是**造出**错误值；`attempt` 要 `invoke`
宿主传入的 thunk，与 `map` / `filter` / `eval` 同类。并进 `error` 域会让后者被迫
标 `escapable: true`，于是三个符号一起被挤出 `PRESET_PURE` —— 那是纯计算宿主的
最小权限环境，少三个符号属于无谓的行为变更。`testPurePresetBoundary` 钉住这条边界。

### 顺带修的真 bug：core 域的 `ctx.invoke` 从来没拿到后端配置

`LispInterpreter.init()` 调 `BuiltinFunctions.registerAll(this.env)`，而
`registerAll` → `installDomains(env, presetFull())` **没传 `templateProvider`**。

于是 core 域的 `ctx.invoke` 用的是一个**只有 AST 配置**的求值器。在 BC/JIT 下
调用编译闭包会报 `AST: closure without bytecode backend`。

**为什么一直没暴露**：此前 core 域里没有任何函数需要 `ctx.invoke` ——
`map` / `filter` / `reduce` 是②类求值器拦截，不在域里；而 `csv-each` / `group-agg`
在 `xisp_io` / `xisp_stats`，走 `withDomains()` 装配（那条路**传了** provider）。
`attempt` 是第一个落在 core 域、又要回调宿主代码的函数，于是踩中。

修法：`registerAll` / `registerPure` 增加 `templateProvider` 可选参数，
`init()` 与 `reset()` 传 `Some({ => <求值器实例> })`（捕获局部变量而非 `this`，
因为 init 里 `this` 尚未构造完；但 `evaluator` 是同一实例，后续配置改动即时生效）。

### 测试

`xisp_tests/src/error_recovery_test.cj`，13 条：

| 组 | 覆盖 |
|---|---|
| `AttemptTest` | 成功 / 求值错误 / 宿主拒绝 / **失败原因不被掩盖** / 非 thunk 报错 / 嵌套 |
| `AttemptOrTest` | 成功返回裸值 / fallback 收到错误 / A 失败做 B / 三种参数校验 |
| `ErrorRecoveryBackendTest` | **三后端一致**（这一条抓出了上面的 provider bug） |
| `ControlDomainMetadataTest` | 域属性 / **PRESET_PURE 边界** / 清单与实现一致 |

全量 678 个用例通过。

### 没做什么

- **没加 Core 特殊形式 `try`**：`(try expr)` 这种不含 lambda 的写法必须由求值器拦截，
  是另一条路。thunk 形态够用，且不需要动核心语义。
- **没让工具绑定返回 `{:ok #f}`**：那会把「错误是值」反转成「错误是数据」，
  所有工具绑定的返回形状都要跟着变，且有退化回「静默失败」的风险。

---

## M40: 循环形式 `while` / `dotimes` + 高阶函数支持 `LispExternalIndexable` ✅

> 设计：[`docs/plans/2026-12-01-loop-forms-design.md`](docs/plans/2026-12-01-loop-forms-design.md)
> 触发点：下游发现 xisp 没有命令式循环 —— `do` 只是 `begin` 的别名。

### 缺口有多硬（实测）

| 手段 | 能力 |
|---|---|
| `do` | **是 `begin` 的别名**，顺序执行，不循环 |
| `map` / `filter` / `reduce` / `for-each` | 必须有集合 |
| 递归 | **400 层即 `Maximum stack depth exceeded (limit: 1000)`** |

`setMaxStackDepth` 默认 1000，但每层递归消耗 2 个单位（`applyFunction` + `if`），
实际上限约 500。xisp **没有尾调用优化**，所以递归做不了实用循环。

### 为什么必须是求值器形式

做成宏 `(defmacro while (cond . body) \`(begin (define (f) (if ,cond (begin ,@body (f)))) (f)))`
展开后**仍是递归**，同样 400 层爆栈 —— 宏只改语法形态，改不了求值模型。

所以由仓颉侧的 `while` 循环驱动，每轮 `eval` 返回后栈就释放。已有先例是 `for-each`。

### 契约

```lisp
(while cond body...)          ; 返回 nil
(dotimes (i n) body...)       ; i 取 0..n-1，绑在子环境，返回 nil
```

- 条件/body 出错**即中止并返回该错误**（不当假值继续）
- 每轮查 `isInterrupted()` —— 死循环能被沙箱超时与宿主取消打断
- `dotimes` 的计数变量**不泄漏**到外层；`set!` 改它**不改变总轮数**（每轮重绑）
- 计数变量用 `defineSilent` 绑定：`define` 会递增全局 `defineVersion`，
  十万次循环就是十万次无谓的缓存失效

### 三后端

BC 编译器对此类形式有「`false` = 回退 AST」的机制，加 `case "while" | "dotimes" => false`。
循环体每轮走 AST 是可接受代价（正确性优先）；若将来成为热点再考虑给 VM 加跳转指令。

### 顺带修：高阶函数对 `External` 静默跳过

`map` / `filter` / `reduce` / `for-each` 只认 `Cons` 链，把 ndarray 传进去时
`while (let Cons(c) <- item)` 一次都不进 —— **静默什么都不做**：

| 表达式 | 修之前 | 修之后 |
|---|---|---|
| `(length arr)` | 3 | 3（本来就好） |
| `(for-each f arr)` | 一次不执行 | 遍历全部 |
| `(map f arr)` | `nil` | 等长列表 |
| `(for-each f 42)` | `nil`（静默） | `TypeError` |

`NDArray` 一直实现了 `LispExternalIndexable`，缺的只是适配。新增 `iterableAsList`
按 `0..length-1` 摊平；**非集合输入改为报错**，消灭「静默跳过」。

### 测试

- `xisp_tests/src/loop_forms_test.cj`：12 条（十万次不爆栈 / 作用域 / set! 不改轮数 /
  形态错误 / 条件与 body 错误传播 / **死循环可中断** / 三后端）
- `xisp_tests/src/higher_order_iterable_test.cj`：7 条（用最小自定义 `External` 验协议通路）
- `xisp-sci` 侧另有 ndarray 端到端用例（等 0.9.5 发版后启用）

全量 **697 个用例通过**。

### 踩到的坑

`testInfiniteLoopInterruptible` 第一版用 `setTimeout` 触发中断，结果**测试挂死**：
`setTimeout` 的字段只在沙箱路径（求值放进 `Future` 再 `get(duration)`）里被消费，
直接 `evalExpr` 时没有代码去读它。改用 `setInterruptChecker` 才真正生效。

顺带印证一条教训：那次改测试用脚本 `replace` 时**静默没匹配上**（前一版有个多余括号
被 sed 修过），于是跑了还是旧代码 —— 改了要 `grep` 验证。

### 没做什么

- **TCO**：与详细错误栈矛盾（尾调用不留帧，长循环里出错看不到调用链），
  且要改三后端，收益重叠。设计文档 §4 有完整权衡，单独评估
- **`break` / `continue`**：条件能表达退出，`if` 能跳过剩余 body；
  真加要引入非局部跳转，与「错误即值 + 短路」是两套机制，复杂度不值
- **`loop` 这个名字**：Common Lisp 里是宏语言、Scheme 里是依赖 TCO 的命名 let，
  都会误导。`options.cj` 里预留的 `("循环", "loop")` 别名应改指向 `while`

---

## M41: 发版 0.9.5 + GitHub Release 工作流 ✅

### 发版

8 个成员 lockstep 0.9.4 → 0.9.5（依赖版本 11 处），tag `v0.9.5`。

流程：私有仓预演（`cjpm ws publish`，8/8 通过）→ 解包验制品（含 `loop_forms.cj` /
`control.cj`，别名已是 `循环 → while`）→ 切官方仓逐个成员手工发（8/8 成功，
**没有出现 429**）→ 打 tag → 推 atomgit + GitHub。

### GitHub Release：不装工具链也能用

用户下载一个 zip 解压就能跑，不用装仓颉。`on: push tags ['v*']` + `workflow_dispatch`。

设计要点：

| 决定 | 原因 |
|---|---|
| **只构建 CLI**（`cjpm build -m cli`） | `cli` 只依赖 `xisp`/`xisp_repl`/`xisp_bc`，**不碰 stdx**；而 `xisp_net` 依赖 stdx。全量构建会让分发产物变成「需要装 stdx 才能编」的东西，用户只需要一个静态链接的二进制（`cli/cjpm.toml` 已有 `--static`） |
| 产物改名 `xisp` | 原名 `ystyle::xisp_cli` 带命名空间前缀，不适合直接敲 |
| 资产双份：`xisp_<tag>_<平台>.zip` + 固定名 `xisp_<平台>.zip` | `releases/latest/download/<名>` **只认资产名**，带版本号的会随版本失效 |
| 自检跑一段 Lisp | `--version` 这个选项**不存在**（传了只会打 banner 然后继续），那种自检等于没做 |
| 不做 Windows | 交叉编译到 mingw 需要 Windows 版 stdx，而 CLI 不用 stdx —— 为一个不参与构建的依赖准备整套工具链不划算 |

### 首次运行踩的坑：macOS 的 openssl

`build-linux` 成功，`build-macos` 失败：

```
Abort trap: 6
#2  stdx.net.tls::TlsContext.createContext
#13 cjpm::implement::Depot.updateIndexWithOutput
cjpm build -m cli   ← exit 134
```

栈里全是 **cjpm 自己的帧**。根因：cjpm 访问 https 中心仓要 **dlopen libcrypto**，
macOS runner 上找不到就 SIGABRT。不是我们的代码。

修法（照 `atelier` 的成熟写法）：`brew install openssl@3` + 同时设
`DYLD_LIBRARY_PATH`（运行期 dlopen 用）与 `LIBRARY_PATH`（链接期用）——
只设后者现象依旧。另加 `libcrypto.dylib` / `libcrypto.3.dylib` 的存在性断言，
下次失败时直接指向 openssl 而不是从一屏栈帧里反推。

### 端到端验证

下载 `xisp_linux_amd64.zip` 解压后直接跑：

```lisp
(+ 1 2)                                   ; → 3
(define s 0) (dotimes (i 10) (set! s (+ s i)))  s    ; → 45
(attempt (lambda () (undefined-fn)))      ; → {ok false kind "UndefinedFunction" ...}
```

三块新能力在分发出去的二进制里都可用。

### 顺带修：中文关键字悬空别名

`("循环", "loop")` 指向从未实现的 `loop`，`("递归", "recur")` 同样悬空。
用了会报 `Undefined function: 'loop'` —— **报的是英文名**，中文写作者无从下手。

改为 `循环 → while`、`重复 → dotimes`，删掉 `递归`。
新增 `keyword_alias_test.cj`：遍历别名表用**真实代码**试探每个中文关键字 ——
判据不能是对符号求值（`define`/`if`/`while` 是特殊形式，本就不在环境里，
取作值必然报错，那是正常行为）。

## M42: Windows 构建链路（交叉编译脚本 + 三平台 CI + 文档）✅

**背景**：Windows 上无法原生 `cjpm build` 本仓——带 `organization` 的模块，可执行产物名是
`<org>::<module>[.<pkg>].exe`，而 Windows 文件名不允许 `:`，链接期必然
`ld.lld: cannot open output file ...: Invalid argument`。同一次构建里 `.cjo` / `.a` / 目录名
却是 `@org` 后缀（与《cjpm 手册》§organization 一致），只有 exe 这条漏了。

实测条件矩阵（Windows 10 + 官方 cjpm 1.2.1；`.cjo` 正常写出）：

| 条件 | 产物名 | 结果 |
|---|---|---|
| workspace 根编译，模块单可执行包（`cli`） | `ystyle::xisp_cli.exe` | ❌ |
| 脱离 workspace 编译，模块单可执行包 | `main.exe` | ✅ |
| 脱离 workspace 编译，模块多可执行包（`xisp_examples`） | `ystyle::xisp_examples.xxx.exe` | ❌ |

即真正的豁免条件是 `exe.size <= 1 && !inWorkspace`（`build_parallel.cj`），所以「写成 `cd cli`
就行」只在「只想要一个能跑的 CLI、且接受依赖来自中心仓已发布版本」时成立。

**上游**：已提 [Cangjie/UsersForum#3617](https://atomgit.com/Cangjie/UsersForum/issues/3617)
（最小复现 + 条件矩阵 + 20 行已验证补丁）；等口径。

**落地的东西**：

1. `scripts/build-windows-from-linux.sh`：在 Linux/WSL 上交叉编译（`--target x86_64-w64-mingw32`）。
   自动下载 Windows 版 stdx（cjvs 只装本机平台的）、构建前清空 `bin`（否则上次 `--all` 的
   产物会被一起重命名进去）、把 `::` 名字换成 `xisp.exe` / `<pkg>.<name>@ystyle.exe`、
   自检「PE32+ 且不依赖仓颉/stdx DLL」。实测产物在 Windows 10 上跑 Lisp 脚本输出正常。
2. `.github/workflows/release.yml` 新增 `build-windows`：三平台齐了；Windows 那份在 ubuntu 上
   交叉编译、自检导入表后上传 `xisp_windows_amd64.zip`（另有固定名副本）。
3. `.github/workflows/ci.yml` 新增 `windows-cross` 冒烟：这条路径只在发版时才用到，
   坏了就是一个版本缺 Windows 资产，前置到 CI 才看得见。
4. 文档：`docs/windows-build.md`（四条路径 + 条件矩阵 + 「库用户不受影响」的证据）、
   `docs-site/guide/08-windows.md`（用户向）、README 构建段加 Windows 指引。

**库用户不受影响**：依赖走 `.cjo` / `.a`（本来就是 `@org` 后缀），不经过 exe 那条命名分支；
实测 Windows 上以中心仓依赖构建、运行正常（`atelier` 亦同）。

## M43: Windows 输入编码修复（GBK 输入不再崩 REPL）✅

**现象**：Windows 上在 REPL 里敲中文，进程直接退出（`exit=1`），栈在
`ConsoleReader.readUntil → readln → Repl.run`：

```text
IllegalArgumentException: Invalid unicode scalar value.
```

**根因**：Windows 控制台 / 管道给的是**系统代码页**字节（简中机器 GBK/936），而
`getStdIn().readln()` 按 UTF-8 解码（文档写「不会抛异常」，1.2.0 实现其实会抛，
抛点在 `ConsoleReader.readUntil`）。所以先前的「读出来后 normalize」方案根本轮不到执行。

**修法**（`terminal/src/input_decode.cj`）：

- `readLineStdin()`：用 `ConsoleReader.read(Array<Byte>)`（不解码、安全）按字节读到换行，
  再自己解码。EOF 且无内容返回 `None`。
- `decodeStdinBytes()`：先严格 UTF-8（合法就原样返回，Linux/macOS 零成本）；
  不合法时 Windows 走 `MultiByteToWideChar(CP_ACP) → WideCharToMultiByte(CP_UTF8)`
  还原中文，其它平台用 `?` 兜底（只保证不崩）。
- REPL（`repl/src/repl.cj`）改用 `readLineStdin()`，不再用 `readln()`。

实测（Windows 10 + 交叉编译产物）：GBK 输入 `(println "中文输入测试")` 输出正确、`exit=0`；
UTF-8 输入行为不变；Linux 上 UTF-8 管道输入照常。

用例：`InputDecodeTest.*` 5 个（ASCII / UTF-8 原样、GBK 字节不抛、截断 UTF-8 不抛、空行）。

## M44: POSIX readKey 跨 64 字节缓冲边界的 UTF-8 拆字修复 ✅

**现象**：Linux/macOS TUI 里输入较长的中文时，落在输入读取第 64 字节边界上的那个字会变成
3 个 `U+FFFD`（如“关于”显示成“`���`于”），后续文字不受影响。

**根因**：`PlatformTerminal` 的 `readBuf` 固定 64 字节。`readUtf8Char` 只在
`readPos == 0` 时才会把剩余字节前移并补读；字符跨边界时 `readPos > 0`，补齐分支被跳过，
首字节与后续续字节各自按非法引导字节消费成 `U+FFFD`。

**修法**（`terminal/src/posix_impl.cj`）：

- 序列不完整（`readPos + seqLen > readLen`）时，从底层只补读缺的
  `seqLen - seq.size` 个字节，不把剩余搬缓冲区头、也不多读后续输入；
- 底层的 `read` 抽成可注入的 `rawRead`，单测用脚本化字节块精确制造 64 字节边界；
- EOF/流中断凑不齐字符时只产生一个 `U+FFFD`（不再拆成多个）。

用例：`PosixReadKeyTest.*` 5 个（3/4/2 字节字符跨边界、后继输入不被吞、EOF 截断、ESC 箭头键）；
`xisp` 全量 713 个测试通过。

## M45: POSIX readKey 独立 Esc 被阻塞吞掉修复 ✅

**现象**：TUI 里按 Esc 没反应（`/session list` 的会话选择列表退不出来）；Esc 后紧接按 Ctrl+C，
反而在输入行插入字符 `C`。

**根因**：`readKey` 遇到单独 ESC（缓冲只剩 1 字节且未满 64）时会阻塞再读一次等转义序列；
独立 Esc 永远不返回，后续任意按键被拼成 Alt+key（ESC + 0x03 被解析成 Alt+C）。

**修法**（`terminal/src/posix_impl.cj`）：

- 新增 `readEscape()`：缓冲里有完整 CSI/SS3 序列直接解析；不完整时用 `poll(STDIN_FD, 20ms)`
  等一小段，有后续字节就补齐（方向键可能分帧到达），超时只消费 ESC 返回单独 Esc；
- `poll` 等可读判断抽成可注入的 `waitReadable`，单测可验证「不再发起阻塞读」；
- 同块内 ESC + 普通字符仍按 Alt+字符 解析，既有语义不变。

用例：`PosixReadKeyTest` 新增 3 个（独立 Esc 不多读、分帧方向键仍解析、同块 ESC+字符为 Alt）；
实机验证 `/session list` 按 Esc 关闭选择列表，再按 Esc 退出 TUI（EXIT:0）。
