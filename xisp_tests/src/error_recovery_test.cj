package ystyle::xisp_tests

import ystyle::xisp.*
import ystyle::xisp.types.*
import ystyle::xisp.core.eval.*
import ystyle::xisp.core.builtin.*
import ystyle::xisp.parser.*
import ystyle::xisp_bc.*

import std.unittest.*
import std.unittest.testmacro.*
import std.collection.ArrayList
import std.collection.HashMap

/**
 * `attempt` / `attempt-or`：错误恢复的契约测试
 *
 * ## 背景：为什么需要这两个符号
 *
 * 0.6 起错误一律短路传播（参数位置、`define`、表达式序列都不绑定错误值），
 * 于是「尝试 A，失败就做 B」写不出来：
 *
 * ```lisp
 * (define r (risky))    ; 失败时 r 根本没绑定
 * (+ r 1)               ; → Undefined variable: 'r'
 * ;; 真正的原因被后一条表达式的错误盖掉了
 * ```
 *
 * 「错误被后续错误掩盖」在长脚本里会让排障方向完全跑偏 ——
 * 这是本组测试要钉住的核心现象（见 `testFailureCauseSurvives`）。
 *
 * ## 为什么普通函数就够
 *
 * 错误是 `LispValue.Error(...)` —— 一个**值**，不是 Cangjie 异常。短路发生在
 * 求值器的序列上下文里；`CapabilityContext.invoke` 跳过了那个上下文，
 * 所以宿主拿得到错误值。代价是必须接受 thunk（见 `testNonThunkRejected`）。
 */

/** 装配标准库 + 一个模拟「宿主拒绝」的域 */
func evalRecovery(code: String, backend: String): LispValue {
    let opts = ArrayList<InterpreterOption>()
    opts.add(withQuietMode())
    opts.add(withStdLib())
    // 模拟 trust gate：宿主注册的函数**返回** Error 值（而不是抛 Cangjie 异常）
    opts.add(withDomains([SimpleCapability(
        "recovery.probe",
        ["probe-denied", "probe-boom"],
        { ctx =>
            ctx.register("probe-denied", { _ =>
                LispValue.Error(XispError(ErrorType.RuntimeError,
                    "denied by trust gate: file write outside workspace"))
            })
            ctx.register("probe-boom", { _ =>
                LispValue.Error(XispError(ErrorType.TypeError, "boom: expected a number"))
            })
        },
        // 与 `attempt` 同类：要回调宿主代码
        escapable: true, hostPolicy: false)]))
    if (backend != "AST") {
        opts.add(withBytecodeCompiler())
    }
    if (backend == "JIT") {
        opts.add(withJit())
    }
    let it = LispInterpreter(opts.toArray())
    var r: LispValue = Nil
    for (e in Parser.parseFromString(code)) {
        r = it.evalExpr(e)
    }
    r
}

/** 取 HashMap 字段；不存在时返回空串 */
func fld(v: LispValue, key: String): LispValue {
    match (v) {
        case HashMap(m) => match (m.get(key)) {
            case Some(x) => x
            case None => Nil
        }
        case _ => Nil
    }
}

func fldStr(v: LispValue, key: String): String {
    match (fld(v, key)) {
        case Str(s) => s
        case LispValue.Boolean(b) => if (b) { "#t" } else { "#f" }
        case Int(i) => i.toString()
        case Float(f) => f.toString()
        case Nil => ""
        case other => other.toString()
    }
}

func expectOk(r: LispValue, wantOk: Bool, what: String): Unit {
    let got = fldStr(r, "ok")
    let want = if (wantOk) { "#t" } else { "#f" }
    if (got != want) {
        @Fail("${what}：ok 期望 ${want}，实际 `${got}`（原始 ${r.toString()}）")
    }
}

@Test
class AttemptTest {
    /** 成功路径：值原样放在 `:value` */
    @TestCase
    func testSuccess() {
        println("\n=== attempt：成功 ===")
        let r = evalRecovery("(attempt (lambda () 42))", "AST")
        expectOk(r, true, "成功路径")
        match (fld(r, "value")) {
            case Int(i) => if (i != 42) {
                @Fail("value 应为 42，实际 ${i}")
            }
            case other => @Fail("value 应为 Int 42，实际 ${other.toString()}")
        }
        println("  ✓ (attempt (lambda () 42)) → {:ok #t :value 42}")
    }

    /** 求值器内部错误能被接住 */
    @TestCase
    func testCatchesEvaluationError() {
        println("\n=== attempt：求值错误 ===")
        let r = evalRecovery("(attempt (lambda () (undefined-fn)))", "AST")
        expectOk(r, false, "未定义函数")
        let kind = fldStr(r, "kind")
        if (kind != "UndefinedFunction") {
            @Fail("kind 应为 UndefinedFunction，实际 `${kind}`")
        }
        if (!fldStr(r, "message").contains("undefined-fn")) {
            @Fail("message 应含符号名，实际 `${fldStr(r, "message")}`")
        }
        println("  ✓ kind=${kind} message=${fldStr(r, "message")}")
    }

    /** 宿主函数返回的错误也能接住（trust gate / 工具超时都走这条路） */
    @TestCase
    func testCatchesHostRejection() {
        println("\n=== attempt：宿主拒绝 ===")
        let r = evalRecovery("(attempt (lambda () (probe-denied)))", "AST")
        expectOk(r, false, "宿主拒绝")
        let msg = fldStr(r, "message")
        if (!msg.contains("trust gate")) {
            @Fail("message 应保留宿主原文，实际 `${msg}`")
        }
        println("  ✓ ${msg}")
    }

    /**
     * **核心**：失败原因不会被后续表达式盖掉
     *
     * 不用 `attempt` 时，`(define r (probe-denied))` 后 `r` 未绑定，
     * 下一条表达式报 `Undefined variable: 'r'`，把 trust gate 的原因埋掉。
     * 用 `attempt` 后，原因完整留在 `r` 里。
     */
    @TestCase
    func testFailureCauseSurvives() {
        println("\n=== 失败原因是否被后续表达式掩盖 ===")

        // 不用 attempt：原因被掩盖
        let naive = evalRecovery(
            "(define r (probe-denied))\n(+ r 1)", "AST")
        match (naive) {
            case Error(e) =>
                if (e.message.contains("trust gate")) {
                    @Fail("预期原因被掩盖，但拿到了 trust gate —— 短路行为变了？")
                }
                println("  ✓ 不用 attempt：外层报 `${e.message}`（trust gate 的原因丢了）")
            case other =>
                @Fail("预期短路成错误值，实际 ${other.toString()}")
        }

        // 用 attempt：原因保留
        let wrapped = evalRecovery(
            "(define r (attempt (lambda () (probe-denied))))\n" +
            "(hashmap-get r \"message\")", "AST")
        match (wrapped) {
            case Str(s) => if (!s.contains("trust gate")) {
                @Fail("用 attempt 后应拿到 trust gate 原因，实际 `${s}`")
            }
            case other => @Fail("应返回字符串，实际 ${other.toString()}")
        }
        println("  ✓ 用 attempt：拿得到 `denied by trust gate: ...`")
    }

    /** 参数校验：非 thunk 给出可操作的提示 */
    @TestCase
    func testNonThunkRejected() {
        println("\n=== attempt：参数校验 ===")
        // 直接传一个已求值的值 —— 这是最容易犯的错
        let r = evalRecovery("(attempt 42)", "AST")
        match (r) {
            case Error(e) =>
                if (e.kind.name() != "TypeError") {
                    @Fail("应报 TypeError，实际 ${e.kind.name()}")
                }
                if (!e.message.contains("lambda")) {
                    @Fail("提示里应说明要写 lambda，实际 `${e.message}`")
                }
                println("  ✓ (attempt 42) → ${e.message}")
            case other => @Fail("应报错，实际 ${other.toString()}")
        }

        // 参数个数
        let r2 = evalRecovery("(attempt)", "AST")
        match (r2) {
            case Error(e) => if (e.kind.name() != "ArityMismatch") {
                @Fail("应报 ArityMismatch，实际 ${e.kind.name()}")
            }
            case other => @Fail("应报错，实际 ${other.toString()}")
        }
    }

    /** 嵌套 attempt：内层的错误值可以当普通值继续用 */
    @TestCase
    func testNested() {
        println("\n=== 嵌套 attempt ===")
        let r = evalRecovery(
            "(attempt (lambda () (attempt (lambda () (undefined-fn)))))", "AST")
        expectOk(r, true, "外层应成功（内层把错误变成了值）")
        // 内层结果是 {:ok #f ...}，作为普通值被外层包成 {:ok #t :value {:ok #f ...}}
        match (fld(r, "value")) {
            case HashMap(_) => println("  ✓ 外层 {:ok #t} 包住内层 {:ok #f}")
            case other => @Fail("内层结果应是一个 HashMap，实际 ${other.toString()}")
        }
    }
}

@Test
class AttemptOrTest {
    /** 成功时**直接返回值本身**，不包一层 */
    @TestCase
    func testSuccessReturnsBareValue() {
        println("\n=== attempt-or：成功 ===")
        let r = evalRecovery(
            "(attempt-or (lambda () 42) (lambda (e) -1))", "AST")
        match (r) {
            case Int(i) => if (i != 42) {
                @Fail("应为 42，实际 ${i}")
            }
            case other => @Fail("成功时应直接返回值，实际 ${other.toString()}")
        }
        println("  ✓ 成功 → 42（裸值，不是 HashMap）")
    }

    /** 失败时调用 fallback，并把错误交出去 */
    @TestCase
    func testFallbackReceivesError() {
        println("\n=== attempt-or：失败走 fallback ===")
        // fallback 拿到错误 HashMap，读 message
        let r = evalRecovery(
            "(attempt-or (lambda () (probe-denied)) " +
            "(lambda (e) (hashmap-get e \"message\")))", "AST")
        match (r) {
            case Str(s) => if (!s.contains("trust gate")) {
                @Fail("fallback 应拿到 trust gate 原因，实际 `${s}`")
            }
            case other => @Fail("应返回 fallback 的结果，实际 ${other.toString()}")
        }
        println("  ✓ fallback 拿到错误：denied by trust gate...")
    }

    /** 「尝试 A，失败就做 B」的完整形态 */
    @TestCase
    func testTryAThenB() {
        println("\n=== attempt-or：A 失败做 B ===")
        let code =
            "(define read-file (lambda (p) (probe-denied)))\n" +
            "(define list-dir (lambda () \"fallback-result\"))\n" +
            "(attempt-or (lambda () (read-file \"x\")) (lambda (e) (list-dir)))"
        let r = evalRecovery(code, "AST")
        match (r) {
            case Str(s) => if (s != "fallback-result") {
                @Fail("应走 fallback 得到 fallback-result，实际 `${s}`")
            }
            case other => @Fail("应返回字符串，实际 ${other.toString()}")
        }
        println("  ✓ A 失败 → 自动走 B")
    }

    /** 参数校验 */
    @TestCase
    func testArgValidation() {
        println("\n=== attempt-or：参数校验 ===")
        let cases: Array<(String, String)> = [
            ("(attempt-or (lambda () 1))", "ArityMismatch"),
            ("(attempt-or 42 (lambda (e) 1))", "TypeError"),
            ("(attempt-or (lambda () 1) 42)", "TypeError")]
        for ((code, wantKind) in cases) {
            match (evalRecovery(code, "AST")) {
                case Error(e) => if (e.kind.name() != wantKind) {
                    @Fail("${code} 应报 ${wantKind}，实际 ${e.kind.name()}")
                }
                case other => @Fail("${code} 应报错，实际 ${other.toString()}")
            }
        }
        println("  ✓ 三种非法用法都报了预期的错误类型")
    }
}

@Test
class ErrorRecoveryBackendTest {
    /**
     * 三后端行为一致
     *
     * `attempt` 走 `ctx.invoke` —— 0.9.1 之前 BC/JIT 下调用编译闭包会报
     * `closure without bytecode backend`（域装配顺序导致配置快照缺 decompiler）。
     * 这条钉住那个回归。
     */
    @TestCase
    func testThreeBackendsAgree() {
        println("\n=== 三后端一致 ===")
        let codes = [
            "(attempt (lambda () 42))",
            "(attempt (lambda () (undefined-fn)))",
            "(attempt-or (lambda () 7) (lambda (e) -1))",
            "(attempt-or (lambda () (probe-denied)) (lambda (e) 99))"]
        for (code in codes) {
            var baseline = ""
            for (backend in ["AST", "BC", "JIT"]) {
                let r = evalRecovery(code, backend)
                // 只比形状（成功与否 + kind），不比 message —— 不同后端的栈信息可能不同
                let shape = match (r) {
                    case HashMap(_) => fldStr(r, "ok")
                    case Int(i) => "bare:" + i.toString()
                    case Str(s) => s
                    case Error(e) => "err:" + e.kind.name()
                    case _ => "other"
                }
                if (baseline == "") {
                    baseline = shape
                } else if (shape != baseline) {
                    @Fail("${code} 在 ${backend} 上得到 `${shape}`，与 AST 的 `${baseline}` 不一致" +
                        "（BC 原始结果：${r.toString()}）")
                }
            }
        }
        println("  ✓ ${codes.size} 条代码在 AST/BC/JIT 上形状一致")
    }
}

@Test
class ControlDomainMetadataTest {
    /**
     * 域属性：`control` 必须是 `escapable`
     *
     * 它能 `invoke` 宿主传入的 thunk —— 与 `map` / `filter` / `eval` 同类，
     * 代码在权限检查之前就能跑起来。标 `false` 会让沙箱误以为它安全。
     */
    @TestCase
    func testDomainIsEscapable() {
        println("\n=== control 域属性 ===")
        let d = BuiltinFunctions.domainControl()
        if (d.name != "control") {
            @Fail("域名应为 control，实际 `${d.name}`")
        }
        if (!d.escapable) {
            @Fail("control 域必须标 escapable（它回调宿主传入的代码）")
        }
        if (d.hostPolicy) {
            @Fail("control 域不触及宿主资源，不该标 hostPolicy")
        }
        if (d.symbols.size != 2) {
            @Fail("control 域应有 2 个符号，实际 ${d.symbols.size}")
        }
        println("  ✓ control / 2 个符号 / escapable=true / hostPolicy=false")
    }

    /**
     * **`attempt` 不得进入 `PRESET_PURE`**
     *
     * 纯计算宿主的最小权限环境靠 `!escapable && !hostPolicy` 推导。
     * 如果哪天有人把 `control` 并进 `error` 域（后者是 escapable=false），
     * `error` / `raise` / `assert` 会被一起挤出 pure —— 那是无谓的行为变更。
     * 这条同时钉住两件事：attempt 不在 pure 里，error 三件套还在。
     */
    @TestCase
    func testPurePresetBoundary() {
        println("\n=== PRESET_PURE 边界 ===")
        var attemptInPure = false
        var errorHelpersInPure = false
        for (d in BuiltinFunctions.presetPure()) {
            for (sym in d.symbols) {
                if (sym == "attempt" || sym == "attempt-or") {
                    attemptInPure = true
                }
                if (sym == "error" || sym == "raise" || sym == "assert") {
                    errorHelpersInPure = true
                }
            }
        }
        if (attemptInPure) {
            @Fail("attempt / attempt-or 不应在 PRESET_PURE 里（它们能执行任意 thunk）")
        }
        if (!errorHelpersInPure) {
            @Fail("error / raise / assert 应仍在 PRESET_PURE 里 —— " +
                "把 control 并进 error 域会破坏这一点")
        }
        println("  ✓ attempt 在 pure 之外，error 三件套在 pure 之内")
    }

    /** 域清单与实现一致：声明的符号真的都注册了 */
    @TestCase
    func testDeclaredSymbolsReachable() {
        println("\n=== 符号清单与实际注册一致 ===")
        for (sym in BuiltinFunctions.domainControl().symbols) {
            let r = evalRecovery(sym, "AST")
            match (r) {
                case Error(e) => if (e.kind.name() == "UnboundVariable") {
                    @Fail("${sym} 在清单里声明了，但 Lisp 层求值不到")
                }
                case _ => ()
            }
        }
        println("  ✓ 2 个符号都可求值")
    }
}
