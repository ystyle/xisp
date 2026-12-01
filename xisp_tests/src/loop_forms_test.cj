package ystyle::xisp_tests

import ystyle::xisp.*
import ystyle::xisp.types.*
import ystyle::xisp.parser.*
import ystyle::xisp_bc.*

import std.unittest.*
import std.unittest.testmacro.*
import std.collection.ArrayList
import std.time.*

/**
 * 循环形式 `while` / `dotimes` 的契约测试
 *
 * ## 为什么它们是求值器形式而不是宏
 *
 * 宏只能改语法形态，展开产物仍是递归；而 xisp 没有尾调用优化，递归上限约 500 层
 * （栈限 1000，每层消耗 2 个单位）。所以循环必须由仓颉侧的 while 驱动 ——
 * 每轮 `eval` 返回后栈就释放，轮次不累积深度。
 *
 * 下面 `testHundredThousandIterations` 就是这条的验收：同一个脚本，递归 400 层就崩，
 * 循环十万次正常。
 */

/** 装配标准库，可选后端 */
func evalLoop(code: String, backend: String): LispValue {
    let opts = ArrayList<InterpreterOption>()
    opts.add(withQuietMode())
    opts.add(withStdLib())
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

func asIntLoop(v: LispValue): Int64 {
    match (v) {
        case Int(i) => i
        case Float(f) => Int64(f)
        case _ => -999
    }
}

func kindLoop(v: LispValue): String {
    match (v) {
        case Error(e) => e.kind.name()
        case _ => ""
    }
}

@Test
class DotimesTest {
    /**
     * **核心验收**：十万次不爆栈
     *
     * 对照：同一个脚本用递归，`(count-down 400)` 就报
     * `Maximum stack depth exceeded (limit: 1000)`。
     */
    @TestCase
    func testHundredThousandIterations() {
        println("\n=== dotimes 十万次 ===")
        let r = evalLoop(
            "(define n 0)\n" +
            "(dotimes (i 100000) (set! n (+ n 1)))\n" +
            "n", "AST")
        let got = asIntLoop(r)
        if (got != 100000) {
            @Fail("十万次循环后 n 应为 100000，实际 ${got}（原始 ${r.toString()}）")
        }
        println("  ✓ 100000 次循环完成，n = ${got}")
    }

    /** 计数变量在 body 内可读，取值 `0..n-1` */
    @TestCase
    func testIndexStartsAtZero() {
        println("\n=== 计数从 0 开始 ===")
        let sum = asIntLoop(evalLoop(
            "(define s 0)\n(dotimes (i 5) (set! s (+ s i)))\ns", "AST"))
        if (sum != 10) {
            @Fail("0..4 之和应为 10，实际 ${sum}")
        }
        println("  ✓ sum(0..4) = ${sum}")
    }

    /**
     * 计数变量**不泄漏**到外层
     *
     * 这正是它比手写 `while` 省事的地方：不污染外层命名空间。
     * 实现上绑在子环境里。
     */
    @TestCase
    func testIndexDoesNotLeak() {
        println("\n=== 计数变量作用域 ===")
        let r = evalLoop(
            "(dotimes (idx 3) idx)\n" +
            "(attempt (lambda () (str idx)))", "AST")
        // 外层没有 idx → UnboundVariable，被 attempt 接住
        match (r) {
            case HashMap(_) => if (kindOfField(r, "kind") != "UnboundVariable") {
                @Fail("idx 应在循环外不可见（UnboundVariable），实际 ${kindOfField(r, "kind")}")
            }
            case _ => @Fail("应返回 attempt 的 HashMap，实际 ${r.toString()}")
        }
        println("  ✓ 循环外 idx 不可见")
    }

    /**
     * `set!` 改动计数变量**不改变总轮数**（设计文档 §9.1 方案 A）
     *
     * 每轮重新绑定计数变量，所以 body 里改它只影响当轮读取，
     * 迭代仍跑满 n 次 —— 与 Clojure `dotimes` 一致。
     */
    @TestCase
    func testSetBangDoesNotChangeCount() {
        println("\n=== set! 不改总轮数 ===")
        let n = asIntLoop(evalLoop(
            "(define cnt 0)\n" +
            "(dotimes (i 3) (set! cnt (+ cnt 1)) (set! i 100))\n" +
            "cnt", "AST"))
        if (n != 3) {
            @Fail("即使 body 里 set! 了 i，也应只跑 3 轮，实际 ${n}")
        }
        println("  ✓ body 里 set! i 100，仍只跑 3 轮")
    }

    /** n 为 0 或负数时一次都不执行 */
    @TestCase
    func testZeroAndNegative() {
        println("\n=== n ≤ 0 ===")
        for (n in [0, -5]) {
            let r = asIntLoop(evalLoop(
                "(define c 0)\n(dotimes (i ${n}) (set! c 1))\nc", "AST"))
            if (r != 0) {
                @Fail("n=${n} 时不应执行 body，实际 c = ${r}")
            }
        }
        println("  ✓ n=0 / n=-5 都不执行 body")
    }

    /** 参数形态错误报 TypeError */
    @TestCase
    func testShapeErrors() {
        println("\n=== 形态错误 ===")
        let cases = [
            "(dotimes)",
            "(dotimes 5 1)",
            "(dotimes (i) 1)",
            "(dotimes (i 3 4) 1)",
            "(dotimes (5 3) 1)",
            "(dotimes (i 3.5) 1)"]
        for (code in cases) {
            let k = kindLoop(evalLoop(code, "AST"))
            if (k != "TypeError") {
                @Fail("${code} 应报 TypeError，实际 `${k}`")
            }
        }
        println("  ✓ ${cases.size} 种非法形态都报 TypeError")
    }
}

@Test
class WhileTest {
    /** 条件循环正常退出 */
    @TestCase
    func testBasic() {
        println("\n=== while 基本 ===")
        let r = evalLoop(
            "(define i 0)\n(define acc 0)\n" +
            "(while (< i 5) (set! acc (+ acc i)) (set! i (+ i 1)))\n" +
            "acc", "AST")
        let acc = asIntLoop(r)
        if (acc != 10) {
            @Fail("0..4 累加应为 10，实际 ${acc}")
        }
        println("  ✓ acc = ${acc}")
    }

    /** 条件首次即假：body 一次都不执行 */
    @TestCase
    func testNeverEnters() {
        println("\n=== 条件首次即假 ===")
        let r = asIntLoop(evalLoop(
            "(define c 0)\n(while #f (set! c 1))\nc", "AST"))
        if (r != 0) {
            @Fail("条件 #f 时 body 不应执行，实际 c = ${r}")
        }
        // 返回 nil
        let ret = evalLoop("(while #f 1)", "AST")
        match (ret) {
            case Nil => ()
            case _ => @Fail("while 应返回 nil，实际 ${ret.toString()}")
        }
        println("  ✓ 不执行 body，返回 nil")
    }

    /** body 多表达式按顺序求值 */
    @TestCase
    func testMultipleBodyForms() {
        println("\n=== body 多表达式 ===")
        let r = asIntLoop(evalLoop(
            "(define i 0)\n(define trail nil)\n" +
            "(while (< i 2)\n" +
            "  (set! trail (append trail (list \"a\")))\n" +
            "  (set! trail (append trail (list \"b\")))\n" +
            "  (set! i (+ i 1)))\n" +
            "(length trail)", "AST"))
        if (r != 4) {
            @Fail("2 轮 × 2 条 set! 应产生 4 个元素，实际 ${r}")
        }
        println("  ✓ 每轮 2 条表达式都执行了")
    }

    /**
     * 条件求值出错必须**传播**，不能当作假值
     *
     * `evalIf` 的注释记着同一个坑：错误被当真值会静默吞掉，算出错误结果。
     */
    @TestCase
    func testConditionErrorPropagates() {
        println("\n=== 条件出错传播 ===")
        let r = evalLoop("(while (undefined-cond) 1)", "AST")
        let k = kindLoop(r)
        if (k != "UndefinedFunction") {
            @Fail("条件里的未定义函数应传播，实际 `${k}`（原始 ${r.toString()}）")
        }
        println("  ✓ 传播 UndefinedFunction，没有静默退出")
    }

    /** body 出错即中止循环，并返回该错误 */
    @TestCase
    func testBodyErrorAborts() {
        println("\n=== body 出错中止 ===")
        let r = evalLoop(
            "(define i 0)\n" +
            "(while (< i 10) (set! i (+ i 1)) (undefined-in-body))", "AST")
        let k = kindLoop(r)
        if (k != "UndefinedFunction") {
            @Fail("body 里的未定义函数应中止循环并返回，实际 `${k}`")
        }
        // 只跑了 1 轮就该停（i 变 1 后立刻出错）
        let i = asIntLoop(evalLoop(
            "(define i 0)\n" +
            "(attempt (lambda () (while (< i 10) (set! i (+ i 1)) (undefined-in-body))))\n" +
            "i", "AST"))
        if (i != 1) {
            @Fail("出错后应立即停止，i 应为 1，实际 ${i}")
        }
        println("  ✓ 中止并返回错误，i 停在 1")
    }

    /**
     * 死循环能被中断打断
     *
     * 这是安全底线：不查 `isInterrupted()` 的话，一个 `(while #t)` 就能挂死宿主。
     */
    func testInfiniteLoopInterruptible() {
        println("\n=== 死循环可中断 ===")
        let opts = ArrayList<InterpreterOption>()
        opts.add(withQuietMode())
        opts.add(withStdLib())
        let it = LispInterpreter(opts.toArray())
        // 用 `setInterruptChecker` 直接触发中断。
        //
        // **不用 `setTimeout`**：那个字段只在沙箱路径（把求值放进 Future 再
        // `get(duration)`）里被消费，直接 `evalExpr` 时根本没有代码去读它 ——
        // 写成 setTimeout 会让这个用例挂死（本用例的第一版就是这么踩的）。
        // 这里要验的是「while 每轮都查了中断」，那是 interruptChecker 的职责。
        //
        // 计数用 `Array<Int64>`（引用类型）而不是 `var Int64`：闭包捕获 `var`
        // 容易踩值捕获的坑，Array 的修改必然可见。
        let ticks = Array<Int64>(1, repeat: 0)
        it.setInterruptChecker({ =>
            ticks[0] = ticks[0] + 1
            ticks[0] > 100
        })
        var r: LispValue = Nil
        for (e in Parser.parseFromString("(while #t 1)")) {
            r = it.evalExpr(e)
        }
        let k = kindLoop(r)
        if (k != "RuntimeError") {
            @Fail("死循环应被中断（RuntimeError），实际 `${k}`（原始 ${r.toString()}）")
        }
        match (r) {
            case Error(e) => if (!e.message.contains("nterrupt")) {
                @Fail("错误消息应表明是被中断，实际 `${e.message}`")
            }
            case _ => ()
        }
        if (ticks[0] < 100) {
            @Fail("中断检查应被调用上百次（每轮一次），实际只调了 ${ticks[0]} 次")
        }
        println("  ✓ 死循环在第 100 次中断检查时被打断（共查了 ${ticks[0]} 次）")
    }
}

@Test
class LoopBackendTest {
    /**
     * 三后端一致：BC / JIT 回退 AST
     *
     * BC 编译器把 `while` / `dotimes` 标成 `false`（回退 AST），
     * JIT 编译的是字节码，所以三者应完全一致。
     */
    @TestCase
    func testThreeBackendsAgree() {
        println("\n=== 三后端一致 ===")
        let codes = [
            "(define s 0)\n(dotimes (i 100) (set! s (+ s i)))\ns",
            "(define i 0)\n(while (< i 100) (set! i (+ i 1)))\ni",
            "(define c 0)\n(dotimes (i 3) (set! c (+ c 1)))\nc",
            "(while #f 1)"]
        for (code in codes) {
            var baseline = ""
            for (backend in ["AST", "BC", "JIT"]) {
                let r = evalLoop(code, backend)
                let shape = match (r) {
                    case Int(i) => "i:" + i.toString()
                    case Nil => "nil"
                    case Error(e) => "err:" + e.kind.name()
                    case _ => r.toString()
                }
                if (baseline == "") {
                    baseline = shape
                } else if (shape != baseline) {
                    @Fail("${code} 在 ${backend} 得到 `${shape}`，与 AST 的 `${baseline}` 不一致")
                }
            }
        }
        println("  ✓ ${codes.size} 段代码三后端一致")
    }
}

/** 从 HashMap 结果里取字符串字段（attempt 的返回值用） */
func kindOfField(v: LispValue, key: String): String {
    match (v) {
        case HashMap(m) => match (m.get(key)) {
            case Some(Str(s)) => s
            case _ => ""
        }
        case _ => ""
    }
}
