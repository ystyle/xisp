# Xisp 循环形式（`while` / `dotimes`）设计

> **状态**：**已实施**（2026-12-01）—— `while` / `dotimes` 与 `iterableAsList` 已落地，
> 697 个用例全绿；实施中发现的两处与设计稿的差异见 §10
> **触发点**：下游发现 xisp 没有命令式循环；`do` 只是 `begin` 的别名，递归受栈限约束。
> **相关**：[`2026-10-11-capability-domains-design.md`](2026-10-11-capability-domains-design.md) §4.2（core 侧缺口）·
> [`2026-11-17-async-design.md`](2026-11-17-async-design.md)（②类特殊形式的先例）

---

## 1. 目标与非目标

**目标**：给脚本一个**能在几千次以上**重复执行的循环形式，不依赖递归。

```lisp
;; 计数循环
(dotimes (i 100000)
  (set! total (+ total i)))

;; 条件循环
(while (< i n)
  (set! acc (+ acc (nth arr i)))
  (set! i (+ i 1)))
```

**非目标（本轮不做）**

- **尾调用优化（TCO）**：见 §4，代价大于收益，单独评估；
- **`break` / `continue`**：见 §5.3；
- **Common Lisp 风格的 `loop` 宏语言**：那是另一套语言，不是在补一个缺口；
- 并行循环（`spawn` + `Future` 已能表达，不需要专门形式）。

---

## 2. 现状：xisp 到底能用什么循环

### 2.1 盘点

| 手段 | 形态 | 能否表达任意循环 |
|---|---|---|
| `do` | `(defmacro do (. body) (cons (quote begin) body))` | ❌ **它是 `begin` 的别名，只做顺序执行** |
| `map` / `filter` / `reduce` | 遍历集合 | ⚠️ 必须有集合 |
| `for-each` | 遍历集合 | ⚠️ 必须有集合 |
| `range` + 上面几个 | 造集合再遍历 | ⚠️ 造集合费内存（实测 2 万元素即 OOM） |
| **递归** | `(define (f n) (if (= n 0) 0 (f (- n 1))))` | ❌ **400 层即崩** |

`options.cj` 里有一行预留，说明当初设计时就惦记过：

```cangjie
("循环", "loop"),       // 未来功能
```

中文关键字别名留了 `循环` → `loop`，但 `loop` 从未实现。

### 2.2 递归的实际上限（实测 2026-12-01）

```lisp
(define (count-down n) (if (= n 0) 0 (count-down (- n 1))))
```

| 调用 | 结果 |
|---|---|
| `(count-down 100)` | ✅ `0` |
| `(count-down 400)` | ❌ `Maximum stack depth exceeded (limit: 1000)` |
| `(count-down 500)` | ❌ 同上 |
| `(count-down 5000)` | ❌ 同上 |

`setMaxStackDepth` 默认 1000，但**每层递归消耗 2 个深度单位**（`applyFunction` + `if` 求值各一次），
所以实际上限约 500 层。这不是"配置调大就行"——调到 1e6 会让真实栈溢出（段错误），
而是**没有尾调用优化时的固有限制**。

### 2.3 结论

xisp **没有能做实用循环的手段**。对脚本语言来说这是硬缺口：
凡是"重复 N 次直到满足条件"的逻辑（累加、扫描、重试、找第一个匹配项），
都只能靠递归，而递归在这里只够用几百次。

---

## 3. 为什么不能做成宏

最自然的想法是宏：

```lisp
(defmacro while (cond . body)
  `(begin (define (__loop) (if ,cond (begin ,@body (__loop))))
          (__loop)))
```

**展开后仍是递归** —— 同样 400 层爆栈，只是把问题藏进了宏展开产物里。
宏只能改变**语法形态**，不能改变**求值模型**。

所以 `while` / `dotimes` **必须是求值器层的形式**（③类），由仓颉侧的 `while` 循环驱动：
每一轮 `eval(cond)` → `evalBegin(body)` 返回后栈就释放了，轮次不累积栈深度。

**已有先例**：`for-each` 就是这么做的（`core/src/core/eval/for_each.cj`），
实测 2000 次遍历正常（受限于内存而非栈）。

---

## 4. 为什么不是 TCO（本轮明确不做）

TCO 能让递归变 O(1) 栈，从而写 `(define (loop i) (if ... (loop (+ i 1))))` 也能跑一万次。
它解决的是「函数式递归循环」，与 `while` 解决「命令式循环」不是同一个问题。

**不做的理由，按权重排序**：

### 4.1 TCO 与详细错误栈是矛盾的

尾调用不保留栈帧，意味着：

```lisp
(define (process-all items)
  (if (null? items) nil
      (begin (process (car items)) (process-all (cdr items)))))
```

在第 5000 个元素上出错时，栈里**只有一层 `process-all`** —— 看不到"第几轮、从哪进来"。

而 xisp 刚在 0.9.5 引入的 `attempt` 正是靠 `XispError.stack` 把真正原因带出来的
（`error_recovery_test.cj` 的 `testFailureCauseSurvives` 钉的就是这件事，背景见
`task.md` M39）。TCO 会把这份信息削薄。

对 xisp 的定位（嵌入式脚本 + 常由 LLM 生成）来说，**错误栈清晰比递归优雅重要**。

### 4.2 三后端都要改

- AST：尾位置分析 + 把 `applyFunction` 改造成循环（要处理 let/lambda/cond 各自的尾位置规则）
- BC：生成跳转而非 `CALL` + 栈帧管理
- JIT：跟随 BC

这是个正经工程，而且要动 `setMaxStackDepth` 的语义（深度计数在 TCO 下不再增长）。

### 4.3 收益重叠

有了 `while` / `dotimes`，绝大多数循环场景已经覆盖；纯函数式的长递归在脚本里本来就少见。

**结论**：本轮只做 `while` / `dotimes`。TCO 若将来真有需求（比如某段真实代码确实
更适合递归表达），再单独立项，届时需要一并解决「栈帧诊断信息如何保留」。

---

## 5. 形态选择

### 5.1 为什么是 `while` + `dotimes` 两个

| 形式 | 签名 | 覆盖 |
|---|---|---|
| `while` | `(while cond body...)` | 任何条件循环 |
| `dotimes` | `(dotimes (i n) body...)` | 「执行 N 次」，`i` 取 `0..n-1` |

`while` 是基础形态，`dotimes` 覆盖最高频的计数场景，**避免手写三处易错代码**：

```lisp
;; dotimes
(dotimes (i n) (f i))

;; 等价手写 —— `i` 的初始化、条件、递增分散在三个位置，改一处忘两处就死循环或漏一轮
(define i 0)
(while (< i n) (f i) (set! i (+ i 1)))
```

### 5.2 为什么不叫 `loop`

| 名字 | 问题 |
|---|---|
| `loop` | Common Lisp 里是几百行的宏语言（`loop for x in xs collect ...`），Scheme 里是「命名 `let`」且**依赖 TCO**。xisp 没有 TCO，叫 `loop` 会让人期待一个跑不动的语义 |
| `for` | 各语言语义差异最大（C 三段式 / Python 迭代器 / 范围）。歧义最多的名字应该避开 |
| `do` | **已被占用**，是 `begin` 的别名（`macros.cj:111`）。语义改不了 |

名字要**不可误读**。`while` / `dotimes` 语义单一，和 `set!` / `begin` 一起不会产生第二种理解。

> `options.cj` 里那条 `("循环", "loop")` 中文别名预留，本轮改为指向 `while`，
> 或直接删掉 —— 不留指向不存在符号的别名。

### 5.3 为什么不做 `break` / `continue`

- **`break`** 可以用条件表达：`(while (and (< i n) (not found?)) ...)`
- **`continue`** 可以用 `if` 跳过 body 剩余部分：`(when (not skip?) ...)`

而真要实现 `break`，就得引入**非局部跳转**（穿越任意层 `eval` 的控制流）。
这与 xisp 现在「错误即值 + 短路传播」的模型是两套机制 —— 要么用异常（那和 `Error` 的两条路
打架），要么用信号量（每层 eval 都要检查，热路径开销）。

收益（少写一个 `and`）远小于复杂度。**不做。**

### 5.4 返回值

两者都返回 `nil`。

理由：`while` 的"最后一次 body 的值"依赖执行了几次，不是稳定契约；`dotimes` 同理。
需要结果就 `set!` 到变量里 —— 显式、可读。

（对比：`for-each` 也返回 `nil`，与之一致。）

---

## 6. 实现路径

### 6.1 求值器（③类）

在 `Evaluator.eval` 的特殊形式分派表（`core/src/core/eval/core.cj`）加两条：

```cangjie
case "while" => Some(this.evalWhile(rest))
case "dotimes" => Some(this.evalDotimes(rest))
```

新建 `core/src/core/eval/loop_forms.cj`，照 `for_each.cj` 的模式：

```cangjie
// (while cond body...)
func evalWhile(expr: LispValue): LispValue {
    let cell = match (expr) {
        case Cons(c) => c
        case _ => return 参数错误
    }
    let condExpr = cell.car
    let bodyExpr = cell.cdr          // 列表形态，可直接交给 evalBegin
    while (true) {
        if (this.isInterrupted()) { return this.interruptError() }
        let c = this.eval(condExpr)
        match (c) {
            case Error(_) => return c        // 条件出错必须传播，不能当真/假
            case _ => ()
        }
        if (!c.isTruthy()) { break }
        let r = this.evalBegin(bodyExpr)
        match (r) {
            case Error(_) => return r
            case _ => ()
        }
    }
    Nil
}
```

**关键约束**，每条都来自已有的教训：

| 约束 | 原因 |
|---|---|
| body 用 `evalBegin` 在**当前环境**求值 | 否则 `set!` 改不到外层变量，循环没有意义 |
| 条件错误必须 `return`，不能当假值 | `evalIf` 的注释记着同一个坑：错误被当真值会静默吞掉（`and` 展开式实测过） |
| body 错误必须中止 | 与 `evalBegin` 一致（0.6 之前 `begin` 丢弃错误继续跑，导致 `assert` 形同虚设） |
| 每轮查 `isInterrupted()` | 沙箱 `timeout` 与宿主取消只能打断求值热路径；死循环不查就杀不掉 |

`dotimes` 是 `while` 的语法糖，但**必须自己实现**（不能展开成 `while`，否则 `i` 的作用域
会污染外层）：

```cangjie
// (dotimes (i n) body...)
// i 绑定在**子环境**里（循环体可见，循环外不可见）
```

参数形态校验：`(dotimes (i n) ...)` 的第一个参数必须是一个两元素列表，否则报 `TypeError`。

### 6.2 三后端

BC 编译器的分派表（`xisp_bc/src/compiler.cj`）已有「`false` = 回退 AST」的机制：

```cangjie
case "eval" | "macroexpand" | "macroexpand-all" => false  // 运行时求值，回退 AST
case "map" | "filter" | "reduce" | "for-each" => false    // AST 高阶循环
case "spawn" => false
```

加上：

```cangjie
case "while" | "dotimes" => false  // 求值器驱动的命令式循环，回退 AST
```

JIT 编译的是字节码，BC 既已回退 AST，JIT 自然不会碰到。

**代价**：循环体的每轮都走 AST 解释，比编译执行慢。这是可接受的第一步 ——
正确性优先，若将来循环成为热点，再考虑为 BC 生成循环指令（那需要 VM 侧的跳转支持）。

### 6.3 与环境/沙箱的关系

`while` / `dotimes` 是**语言原语**（①类），不在环境里、不属于任何能力域 ——
`withDomains` 装配动不了它们，与 `if` / `begin` / `lambda` 同级。

这意味着：**任何装配档位都能用**（含 `XispLevel.Expr`）。权衡：

- 好处：循环是基础能力，不该要求宿主声明
- 风险：`Expr` 档位（最小权限，用于表达式求值）也能写死循环 —— 但它**同样能写递归**，
  而 `isInterrupted()` 检查保证宿主能随时打断。**不新增权限面**。

---

## 7. 顺带修：高阶函数支持 `LispExternalIndexable`

### 7.1 问题

`sci` 的 ndarray 实现了 `LispExternalIndexable`，`length` / `nth` 都能用：

| 表达式 | 结果 |
|---|---|
| `(length arr)` | ✅ `3` |
| `(nth arr 0)` | ✅ `10.0` |
| **`(for-each f arr)`** | ❌ **静默跳过，一次都不执行** |
| **`(map f arr)`** | ❌ **静默返回 `nil`** |

根因：`for_each.cj` 只认 `Cons` 链——

```cangjie
while (let Cons(itemCell) <- item) { items.add(itemCell.car); item = itemCell.cdr }
```

`External` 不是 `Cons`，循环一次都不进 → 收集到空列表 → 什么都不做。

这正是 `apply_function.cj` 自己注释里批评过的模式：

> `(for-each (lambda (x) x) '(1 2 3))` 返回 `nil` —— **什么都不做，也不报错**。

list 那条修了，`External` 这条没修。

### 7.2 修法

`map` / `filter` / `reduce` / `for-each` 的元素提取改成「`Cons` 链**或** `LispExternalIndexable`」：

```cangjie
// 伪代码
func elementsOf(v: LispValue) -> Option<ArrayList<LispValue>> {
    match (v) {
        case Nil => Some(空)
        case Cons(_) => 走链收集
        case External(e) => match (e) {
            case idx: LispExternalIndexable =>
                0..idx.length() |> map(i => idx.at(i))
            case _ => None       // 其它外部值 → 报 TypeError，不再静默
        }
        case _ => None           // 非集合 → 报 TypeError
    }
}
```

**非集合输入一律报 `TypeError`，不再静默返回 `nil`** ——「静默跳过」是这次要消灭的东西。

这条与 `capability-domains-design.md` §4.2 的缺口清单是同一件事
（该节已记 `sum`/`max`/`min`/`product` 对 `External` 的分派已完成大半，
高阶函数这批是剩下的）。

### 7.3 为什么和循环一起做

对 sci 场景，**修这个比加 `while` 更直接有用**：绝大多数「遍历数组做点什么」
用 `map` / `for-each` 就够了，根本不需要手写循环。

两者一起发，是因为它们属于同一个主题（「怎么对一列数据反复做事」），
且同属一批版本（避免为它们各发一轮 8 次请求）。

---

## 8. 验收标准

### 8.1 循环

- `(dotimes (i 100000) (set! n (+ n 1)))` 后 `n = 100000`，**不爆栈**
- `(while (< i 3) (set! i (+ i 1)))` 正确退出，`i = 3`
- 条件首次即假：body 一次不执行，返回 `nil`
- body 多表达式按顺序求值，任一表达式出错即中止并返回该错误
- 条件求值出错 → 传播该错误（不当作假值继续）
- `dotimes` 的 `i` 在循环外**不可见**（`UnboundVariable`）
- `dotimes` 的 `i` 在 body 内可读、可 `set!`（但不影响迭代次数 —— 见 §9.1）
- 死循环能被 `setTimeout` / 中断打断
- 参数形态错误报 `TypeError`（`(while)` / `(dotimes 5 ...)` / `(dotimes (5) ...)`）
- **三后端结果一致**（BC/JIT 回退 AST）

### 8.2 高阶函数支持 Indexable

- `(for-each f ndarray)` 真的遍历到每个元素（用 `set!` 计数验证）
- `(map f ndarray)` 返回与元素个数相同的列表
- `(filter pred ndarray)` 正确筛选
- `(reduce f init ndarray)` 正确折叠
- 非集合输入（如 `(for-each f 42)`）报 `TypeError`，**不再静默返回 nil**
- 现有 list 语义不变（回归）

### 8.3 文档

- `docs-site/api/control.md` 加「循环」一节（符号数 +2）
- `task.md` 记一条 M40
- `options.cj` 的中文别名 `循环` 指向 `while`（或删除）

---

## 9. 待定与风险

### 9.1 `dotimes` 里 `set!` 改动计数变量

```lisp
(dotimes (i 5) (set! i 100))    ; 会死循环吗？
```

两种实现：

| 方案 | 行为 | 代价 |
|---|---|---|
| A. 内部计数与 `i` 绑定解耦 | `set!` 只影响 body 内读取，迭代仍跑 5 次 | 每次迭代要重新绑定 `i`，多一次环境写 |
| B. 内部直接读 `i` 的当前值 | `set! i 100` 会让循环提前/延后结束 | 简单，但行为诡异 |

**倾向 A**：`i` 是"本轮编号"，用户改它不该改变总轮数。这与 Clojure `dotimes` 一致。
实施时以 A 为准，并在测试里钉住。

### 9.2 性能

循环体每轮走 AST 解释。若某脚本用 `while` 做百万次数值累加，会比"仓颉侧一次遍历"慢得多 ——
但那是**用错了工具**：这类活该交给 `cangjie::` 域（`cumsum` / `sum` / `reduce`）。
`while` 的定位是**控制流**，不是批量数值计算。

文档要写清这条分工，避免用户拿 `while` 写数值内循环然后抱怨慢。

### 9.3 与 `spawn` 的交互

循环体会在当前线程求值。`(while ... (spawn ...))` 每轮起一个线程 —— 语义上没问题
（`spawn` 自己负责线程），但循环次数大时线程爆炸。文档提示：循环里的 `spawn`
要么提前收集，要么换成 `map`。

### 9.4 是否加 `until`

`(until cond body...)` = `(while (not cond) ...)`。**不做** —— 多一个符号换不到表达力，
而且 `not` 与 `while` 的组合足够直白。

---

## 10. 实施记录（2026-12-01）

### 10.1 与设计稿一致的部分

`while` / `dotimes` 的求值器实现、`dotimes` 的 `defineSilent` 绑定、
`iterableAsList` 的摊平逻辑、BC 回退 AST —— 全部按 §6 / §7 落地。

### 10.2 实施中订正的两处

**① `setTimeout` 不能用来测中断。** §8.1 原写「死循环能被 `setTimeout` 中断」——
实际 `setTimeout` 的字段只在**沙箱路径**（求值放进 `Future` 再 `get(duration)`）
里被消费；直接 `evalExpr` 时没有任何代码读它。测试改用 `setInterruptChecker`。
产品行为不变（`while` 确实每轮查 `isInterrupted()`），但**测试写法**必须改，
否则用例会挂死。

**② `iterableAsList` 放在 `higher_order.cj` 而不是单独文件。** 设计稿没指定位置；
放在 `higher_order.cj` 顶部是因为 `for_each.cj` 同包可复用，且四个调用点里有三个就在那个文件。

### 10.3 未变的部分

TCO 仍然不做（§4）。`break` / `continue` 仍然不做（§5.3）。
`options.cj` 里 `("循环", "loop")` 这条中文别名**尚未改指向** ——
留给下一轮一并处理（改动一行，但要连带检查别名表相关测试）。
