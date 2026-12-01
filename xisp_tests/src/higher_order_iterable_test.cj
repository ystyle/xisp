package ystyle::xisp_tests

import ystyle::xisp.*
import ystyle::xisp.types.*
import ystyle::xisp.core.eval.*
import ystyle::xisp.parser.*
import ystyle::xisp_bc.*

import std.unittest.*
import std.unittest.testmacro.*
import std.collection.ArrayList

/**
 * 高阶函数对「可迭代值」的接受范围
 *
 * ## 背景
 *
 * `map` / `filter` / `reduce` / `for-each` 原本只认 `Cons` 链。把 `External` 值
 * （比如 `xisp_array` 的 ndarray）传进去时，`while (let Cons(c) <- item)` 一次都不进，
 * 于是**静默什么都不做** —— 这正是 `apply_function.cj` 注释里批评过的模式：
 *
 * > `(for-each (lambda (x) x) '(1 2 3))` 返回 `nil` —— **什么都不做，也不报错**。
 *
 * list 那条修了，`External` 这条没修。现在按 `LispExternalIndexable` 协议摊平，
 * 并让**非集合输入一律报 `TypeError`**（不再静默返回 `nil`）。
 *
 * ## 这一层测什么
 *
 * 这里用一个最小的自定义 `External`（实现 `LispExternalIndexable`）验证协议通路 ——
 * 不依赖 `xisp-sci`。真正的 ndarray 场景在 `xisp-sci` 的契约测试里验。
 */

/** 一个最小可索引外部值：前 n 个自然数 */
class CountingExternal <: LispExternalIndexable {
    CountingExternal(let n: Int64) {}

    public func length(): Int64 {
        this.n
    }

    public func at(index: Int64): LispValue {
        if (index < 0 || index >= this.n) {
            return LispValue.Error(XispError(ErrorType.RuntimeError,
                "index out of range: ${index}"))
        }
        LispValue.Int(index)
    }

    public func name(): String {
        "counting"
    }

    public prop typeName: String {
        get() { "counting" }
    }

    public func display(): String {
        "#<counting ${this.n}>"
    }
}

/** 装配标准库 + 一个注册 `mk-counting` 的域 */
func evalIter(code: String, backend: String): LispValue {
    let opts = ArrayList<InterpreterOption>()
    opts.add(withQuietMode())
    opts.add(withStdLib())
    opts.add(withDomains([SimpleCapability(
        "iter.probe",
        ["mk-counting"],
        { ctx =>
            ctx.register("mk-counting", { args =>
                match (args[0]) {
                    case Int(n) => LispValue.External(CountingExternal(n))
                    case other => LispValue.Error(XispError(ErrorType.TypeError,
                        "mk-counting 需要整数，得到 " + other.toString()))
                }
            })
        },
        escapable: false, hostPolicy: false)]))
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

func kindIter(v: LispValue): String {
    match (v) {
        case Error(e) => e.kind.name()
        case _ => ""
    }
}

/** 把结果列表摊成字符串（便于断言） */
func listToString(v: LispValue): String {
    var parts = ArrayList<String>()
    var cur = v
    while (let Cons(c) <- cur) {
        parts.add(c.car.toString())
        cur = c.cdr
    }
    parts.toArray().toString()
}

@Test
class HigherOrderIterableTest {
    /**
     * `for-each` 真的遍历到了每个元素
     *
     * 修之前这里是 0 —— 一次都不执行，且不报错。
     */
    @TestCase
    func testForEachOverIndexable() {
        println("\n=== for-each 遍历外部可索引值 ===")
        let r = evalIter(
            "(define n 0)\n" +
            "(for-each (lambda (x) (set! n (+ n 1))) (mk-counting 5))\n" +
            "n", "AST")
        match (r) {
            case Int(i) => if (i != 5) {
                @Fail("应遍历 5 次，实际 ${i}（修之前是 0 —— 静默跳过）")
            }
            case other => @Fail("应返回整数 5，实际 ${other.toString()}")
        }
        println("  ✓ 遍历 5 次（修之前是 0）")
    }

    /** `map` 对每个元素求值，返回等长列表 */
    @TestCase
    func testMapOverIndexable() {
        println("\n=== map 遍历外部可索引值 ===")
        let r = evalIter("(map (lambda (x) (* 2 x)) (mk-counting 4))", "AST")
        let s = listToString(r)
        if (s != "[0, 2, 4, 6]") {
            @Fail("应得到 [0, 2, 4, 6]，实际 ${s}")
        }
        println("  ✓ map → ${s}")
    }

    /** `filter` 按谓词筛选 */
    @TestCase
    func testFilterOverIndexable() {
        println("\n=== filter 遍历外部可索引值 ===")
        let r = evalIter("(filter (lambda (x) (> x 1)) (mk-counting 4))", "AST")
        let s = listToString(r)
        if (s != "[2, 3]") {
            @Fail("应得到 [2, 3]，实际 ${s}")
        }
        println("  ✓ filter → ${s}")
    }

    /** `reduce` 折叠 */
    @TestCase
    func testReduceOverIndexable() {
        println("\n=== reduce 遍历外部可索引值 ===")
        let r = evalIter("(reduce + 0 (mk-counting 5))", "AST")
        match (r) {
            case Int(i) => if (i != 10) {
                @Fail("0..4 之和应为 10，实际 ${i}")
            }
            case other => @Fail("应返回 10，实际 ${other.toString()}")
        }
        println("  ✓ reduce → 10")
    }

    /**
     * **非集合输入报 `TypeError`，不再静默返回 `nil`**
     *
     * 这是本次修复的另一半：静默跳过比报错更危险 —— 它让「什么都没发生」
     * 看起来像「执行成功」。
     */
    @TestCase
    func testNonCollectionRejected() {
        println("\n=== 非集合输入报错 ===")
        let cases = [
            "(for-each (lambda (x) x) 42)",
            "(map (lambda (x) x) 42)",
            "(filter (lambda (x) #t) \"str\")",
            "(reduce + 0 42)"]
        for (code in cases) {
            let k = kindIter(evalIter(code, "AST"))
            if (k != "TypeError") {
                @Fail("${code} 应报 TypeError，实际 `${k}`")
            }
        }
        println("  ✓ ${cases.size} 种非集合输入都报 TypeError")
    }

    /** list 语义不变（回归） */
    @TestCase
    func testListSemanticsUnchanged() {
        println("\n=== list 语义不变 ===")
        let checks = [
            ("(map (lambda (x) (* x x)) (list 1 2 3))", "[1, 4, 9]"),
            ("(filter (lambda (x) (> x 1)) (list 1 2 3))", "[2, 3]"),
            ("(reduce + 0 (list 1 2 3 4))", "10")]
        for ((code, want) in checks) {
            let r = evalIter(code, "AST")
            let got = if (want.contains("[")) {
                listToString(r)
            } else {
                r.toString()
            }
            if (got != want) {
                @Fail("${code}\n  期望 ${want}，实际 ${got}")
            }
        }
        // 空列表仍然正常（不报错）
        let empty = evalIter("(map (lambda (x) x) (list))", "AST")
        if (listToString(empty) != "[]") {
            @Fail("空列表 map 应返回空列表，实际 ${listToString(empty)}")
        }
        println("  ✓ map / filter / reduce 对 list 行为不变，空列表仍返回空")
    }

    /** 三后端一致 */
    @TestCase
    func testThreeBackends() {
        println("\n=== 三后端一致 ===")
        let code = "(map (lambda (x) (+ x 1)) (mk-counting 3))"
        var baseline = ""
        for (backend in ["AST", "BC", "JIT"]) {
            let s = listToString(evalIter(code, backend))
            if (baseline == "") {
                baseline = s
            } else if (s != baseline) {
                @Fail("${backend} 得到 ${s}，与 AST 的 ${baseline} 不一致")
            }
        }
        println("  ✓ 三后端一致：${baseline}")
    }
}
