package ystyle::xisp.core.eval

import ystyle::xisp.types.*
import std.collection.ArrayList

/**
 * 命令式循环：`while` / `dotimes`
 *
 * ## 为什么它们必须是求值器形式（③类）
 *
 * 最自然的想法是做成宏，展开成递归调用。但那样**展开产物仍是递归** ——
 * 而 xisp 没有尾调用优化，递归上限约 500 层（栈限 1000，每层消耗 2 个单位）。
 * 宏只能改语法形态，改不了求值模型。
 *
 * 所以循环由**仓颉侧的 while 循环**驱动：每轮 `eval(cond)` → `evalBegin(body)`
 * 返回后栈就释放了，轮次不累积栈深度。已有先例是 `for-each`（`for_each.cj`）。
 *
 * 详细论证见 `docs/plans/2026-12-01-loop-forms-design.md` §3 / §4。
 *
 * ## 为什么不做 TCO
 *
 * TCO 能让递归变 O(1) 栈，但与**详细错误栈**矛盾：尾调用不留帧，
 * 长循环里出错就看不到调用链。xisp 的错误栈现在被 `attempt` / `(:stack)` 用着，
 * 削薄它不划算。设计文档 §4 有完整权衡。
 *
 * ## 返回值
 *
 * 两者都返回 `nil`。"最后一次 body 的值"依赖执行了几次，不是稳定契约；
 * 要结果就 `set!` 到变量里 —— 显式、可读。与 `for-each` 一致。
 */

/** 循环形式的参数形态错误 */
func loopError(message: String): LispValue {
    LispValue.Error(XispError(ErrorType.TypeError, message))
}

extend Evaluator {
    /**
     * `(while cond body...)`
     *
     * 每轮：求值 `cond` → 为真则求值 `body`（多表达式按顺序，任一出错即中止）。
     * 条件首次即假时 body 一次都不执行。
     */
    func evalWhile(expr: LispValue): LispValue {
        let cell = match (expr) {
            case Cons(c) => c
            case _ => return loopError("while 需要 (while 条件 表达式…)，得到 0 个参数")
        }
        let condExpr = cell.car
        // body 是参数列表的剩余部分，形态与 `begin` 一致，可直接交给 evalBegin
        let bodyExpr = cell.cdr

        while (true) {
            // 中断检查点：死循环必须能被沙箱 timeout 与宿主取消打断。
            // 不查的话一个 `(while #t)` 就能把宿主挂死 —— 这是安全底线，不是优化。
            if (this.isInterrupted()) {
                return this.interruptError()
            }
            let condResult = this.eval(condExpr)
            // 条件求值出错必须**传播**，不能当普通真/假值 ——
            // `evalIf` 记着同一个坑：错误被当真值会静默吞掉，算出错误结果。
            match (condResult) {
                case Error(_) => return condResult
                case _ => ()
            }
            if (!condResult.isTruthy()) {
                break
            }
            let bodyResult = this.evalBegin(bodyExpr)
            // 与 `evalBegin` 一致：body 任一步出错即中止整个循环
            match (bodyResult) {
                case Error(_) => return bodyResult
                case _ => ()
            }
        }
        Nil
    }

    /**
     * `(dotimes (i n) body...)` —— `i` 取 `0 … n-1`，共执行 `n` 次
     *
     * 计数变量绑在**子环境**里：body 内可读、可 `set!`，循环外不可见
     * （不污染外层命名空间 —— 这是它比手写 `while` 省事的关键）。
     *
     * `n` 必须是整数；负数或 0 时一次都不执行（与 C / Python `range` 一致）。
     */
    func evalDotimes(expr: LispValue): LispValue {
        let cell = match (expr) {
            case Cons(c) => c
            case _ => return loopError(
                "dotimes 需要 (dotimes (变量 次数) 表达式…)，得到 0 个参数")
        }
        // 第一个参数必须是两元素列表：(变量 次数)
        let spec = match (cell.car) {
            case Cons(s) => s
            case _ => return loopError(
                "dotimes 的第一个参数必须是 (变量 次数) 形式，得到 " +
                cell.car.toString())
        }
        if (spec.length() != 2) {
            return loopError(
                "dotimes 的第一个参数必须是 (变量 次数) 形式（正好两个元素），得到 " +
                cell.car.toString())
        }
        let varName = match (spec.car) {
            case Symbol(s) => s
            case other => return loopError(
                "dotimes 的计数变量必须是符号，得到 " + other.toString())
        }
        let bodyExpr = cell.cdr

        // 次数必须是整数
        let nValue = match (spec.cdr) {
            case Cons(c) => this.eval(c.car)
            case _ => return loopError(
                "dotimes 缺少次数参数，应为 (dotimes (变量 次数) 表达式…)")
        }
        match (nValue) {
            case Error(_) => return nValue
            case _ => ()
        }
        let n = match (nValue) {
            case Int(i) => i
            case Float(f) => if (f == Float64(Int64(f))) {
                Int64(f)
            } else {
                return loopError(
                    "dotimes 的次数必须是整数，得到 " + nValue.toString())
            }
            case other => return loopError(
                "dotimes 的次数必须是整数，得到 " + other.toString())
        }

        let loopEnv = this.env.createChild()
        let outerEnv = this.env
        this.env = loopEnv
        var lastResult: LispValue = Nil
        var i: Int64 = 0
        while (i < n) {
            if (this.isInterrupted()) {
                this.env = outerEnv
                return this.interruptError()
            }
            // 每轮**重新绑定**计数变量：这让 `set!` 改动 `i` 不会影响迭代次数
            // （设计文档 §9.1 方案 A，与 Clojure `dotimes` 一致）。
            // 用 `defineSilent` 而不是 `define`：后者会递增全局 defineVersion，
            // 使已解析的全局引用缓存反复失效 —— 十万次循环就是十万次无谓失效。
            loopEnv.defineSilent(varName, LispValue.Int(i))
            lastResult = this.evalBegin(bodyExpr)
            match (lastResult) {
                case Error(_) =>
                    // 先把环境切回去再返回，否则错误处理路径上的求值会在错误的
                    // 环境里进行（`this.env` 是求值器状态，不能漏恢复）
                    this.env = outerEnv
                    return lastResult
                case _ => ()
            }
            i++
        }
        this.env = outerEnv
        Nil
    }
}
