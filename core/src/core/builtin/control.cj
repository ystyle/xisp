package ystyle::xisp.core.builtin

import ystyle::xisp.types.*
import ystyle::xisp.core.eval.*
import std.collection.ArrayList
import std.collection.HashMap

/**
 * 错误恢复：`attempt` / `attempt-or`
 *
 * ## 为什么需要它
 *
 * 0.6 起错误一律**短路传播** —— 参数位置、`define`、表达式序列都不绑定错误值。
 * 于是「尝试 A，失败就做 B」写不出来：
 *
 * ```lisp
 * (define r (risky))        ; 失败时 r 根本没有绑定
 * (+ r 1)                   ; 于是这里是 Undefined variable: 'r'
 * ;; 真正的原因（比如 "denied by trust gate"）被后一条表达式的错误盖掉了
 * ```
 *
 * 这个"错误被后续错误掩盖"的现象，在长脚本里会让排障方向完全跑偏。
 *
 * ## 为什么不用改 core 的求值器
 *
 * 错误在这里不是一个 Cangjie 异常，而是 `LispValue.Error(...)` —— **一个值**。
 * 短路发生在求值器把子表达式结果往上抛的地方（参数位置 / define / 序列），
 * 不是错误的固有属性。
 *
 * `CapabilityContext.invoke` 是宿主代码调用 Lisp 闭包的唯一途径，它返回
 * `LispValue` 本身（`applyFunction` 的所有出错路径都**返回** `Error` 值，不抛异常）。
 * 所以只要有一个入口能**跳过求值器的序列上下文**拿到那个值，就能判断它。
 *
 * 结论：一个普通的高阶函数就够，不必加特殊形式。
 *
 * ## 代价：必须接受 thunk
 *
 * ```lisp
 * (attempt (lambda () expr))    ; ✅
 * (attempt expr)                ; ❌ expr 在参数位置就短路了，attempt 拿不到控制权
 * ```
 *
 * 这不是设计选择，是语义决定的 —— 想要前者那种不含 `lambda` 的写法，
 * 必须由求值器拦截（②类形式），那是另一条路。
 *
 * ## 返回形状
 *
 * ```lisp
 * (attempt (lambda () 42))
 * ;; → {:ok #t :value 42}
 *
 * (attempt (lambda () (undefined-thing)))
 * ;; → {:ok #f :kind "UnboundVariable" :message "Undefined variable: ..." :stack (...)}
 * ```
 *
 * 用 HashMap 而不是 alist：这里的字段是**具名**的（`ok` / `kind` / `message` / `stack`），
 * 按名字取值比按位置取更不容易错 —— 与 `t-test1` 那类检验结果的取向一致。
 *
 * ## `attempt-or`
 *
 * `attempt` + `if` + `hashmap-get` 能写，但这是最常见的用法，独立成一个符号：
 *
 * ```lisp
 * (attempt-or (lambda () (tools::read path))
 *             (lambda (err) (tools::list dir)))
 * ```
 *
 * 成功返回 thunk 的值本身（不再包一层），失败则把错误 HashMap 交给 fallback。
 * 这样「尝试 A，失败做 B」是一行。
 */

/**
 * 判断一个值是否可调用
 *
 * 与 `Evaluator.isCallableValue` 同义。这里每个局各写一份是因为那个方法是
 * `Evaluator` 的实例方法，而本文件的入口拿到的是 `CapabilityContext` ——
 * 为了一次类型校验去 `ctx.newEvaluator()` 新建整台求值器不值当。
 */
func isCallableHere(v: LispValue): Bool {
    match (v) {
        case Procedure(_, _, _) | ProcedureFromParams(_, _, _) | Closure(_, _) | NativeFunc(_) => true
        case External(ext) => match (ext) {
            case _: LispExternalCallable => true
            case _ => false
        }
        case _ => false
    }
}

/**
 * 把一个 `XispError` 转成 Lisp 的 HashMap
 *
 * `stack` 只在非空时给出 —— 空栈是个实现细节，出现在结果里只会增加噪音。
 */
func errorToMap(e: XispError): LispValue {
    let out = HashMap<String, LispValue>()
    out.add("ok", LispValue.Boolean(false))
    out.add("kind", LispValue.Str(e.kind.name()))
    out.add("message", LispValue.Str(e.message))
    if (e.stack.size > 0) {
        var lst: LispValue = Nil
        var i = e.stack.size - 1
        while (i >= 0) {
            lst = consValue(LispValue.Str(e.stack[i]), lst)
            i--
        }
        out.add("stack", lst)
    }
    LispValue.HashMap(out)
}

/** 成功时的结果 */
func successToMap(v: LispValue): LispValue {
    let out = HashMap<String, LispValue>()
    out.add("ok", LispValue.Boolean(true))
    out.add("value", v)
    LispValue.HashMap(out)
}

extend BuiltinFunctions {
    /**
     * 注册 `attempt` / `attempt-or`
     *
     * 两者都要回调宿主传入的 thunk，所以需要 `CapabilityContext.invoke`。
     */
    public static func registerErrorRecovery(ctx: CapabilityContext): Unit {
        // (attempt thunk) —— 求值 thunk，把错误变成可检出的值
        ctx.register("attempt", { args =>
            if (args.size != 1) {
                return LispValue.Error(XispError(ErrorType.ArityMismatch,
                    "attempt 需要 1 个参数（一个 thunk）：(attempt (lambda () ...))，" +
                    "得到 " + args.size.toString() + " 个"))
            }
            let thunk = args[0]
            if (!isCallableHere(thunk)) {
                return LispValue.Error(XispError(ErrorType.TypeError,
                    "attempt 的第一个参数必须是 thunk（通常是 (lambda () ...)），得到 " +
                    thunk.toString() + "。" +
                    "注意不能写 (attempt expr) —— expr 会在参数位置就被求值并短路，" +
                    "attempt 拿不到控制权"))
            }
            match (ctx.invoke(thunk, ArrayList<LispValue>())) {
                case Error(e) => errorToMap(e)
                case v => successToMap(v)
            }
        })

        // (attempt-or thunk fallback) —— 失败时改走 fallback
        ctx.register("attempt-or", { args =>
            if (args.size != 2) {
                return LispValue.Error(XispError(ErrorType.ArityMismatch,
                    "attempt-or 需要 2 个参数：(attempt-or (lambda () ...) (lambda (err) ...))，" +
                    "得到 " + args.size.toString() + " 个"))
            }
            let thunk = args[0]
            let fallback = args[1]
            if (!isCallableHere(thunk)) {
                return LispValue.Error(XispError(ErrorType.TypeError,
                    "attempt-or 的第一个参数必须是 thunk，得到 " + thunk.toString()))
            }
            if (!isCallableHere(fallback)) {
                return LispValue.Error(XispError(ErrorType.TypeError,
                    "attempt-or 的第二个参数必须是接收错误的函数，得到 " + fallback.toString()))
            }
            match (ctx.invoke(thunk, ArrayList<LispValue>())) {
                // 成功：**直接**返回值本身，不再包一层 —— 常见路径保持轻量
                case Error(e) =>
                    let errArgs = ArrayList<LispValue>()
                    errArgs.add(errorToMap(e))
                    ctx.invoke(fallback, errArgs)
                case v => v
            }
        })
    }
}
