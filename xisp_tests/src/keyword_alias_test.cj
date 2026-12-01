package ystyle::xisp_tests

import ystyle::xisp.*
import ystyle::xisp.types.*
import ystyle::xisp.parser.*

import std.unittest.*
import std.unittest.testmacro.*
import std.collection.ArrayList

/**
 * 中文关键字别名的目标必须**真实存在**
 *
 * ## 为什么单独钉这一条
 *
 * `withChineseKeywords()` 是一张「中文名 → 英文名」的映射表，但表本身不校验
 * 目标是否存在。曾经表里有四个标着「未来功能」的条目，其中两个指向从未实现过的
 * 符号：
 *
 * ```
 * ("循环", "loop")     //  loop 全仓没有实现
 * ("递归", "recur")    //  同样没有
 * ```
 *
 * 用了会怎样：求值 `(循环 …)` 时别名把 `循环` 解析成 `loop`，然后报
 * `Undefined function: 'loop'` —— **报的是英文名**。用户写的是中文，看到的错误里
 * 全是英文，排查方向直接跑偏。
 *
 * 这类"声明与实际不符"和本仓反复修的那批问题同源（`LispCapability.symbols`
 * 声明了却没实现、`for-each` 存在却不遍历、CI 脚本存在却不执行）。
 *
 * ## 这条测试怎么防
 *
 * 遍历别名表，对每个目标符号求值一次：拿到 `UnboundVariable` / `UndefinedFunction`
 * 就说明这是个悬空别名。**将来再加中文关键字时，写错目标会立刻红**。
 */

/** 装配中文关键字 + 标准库 */
func evalZh(code: String): LispValue {
    let opts = ArrayList<InterpreterOption>()
    opts.add(withQuietMode())
    opts.add(withStdLib())
    opts.add(withChineseKeywords())
    let it = LispInterpreter(opts.toArray())
    var r: LispValue = Nil
    for (e in Parser.parseFromString(code)) {
        r = it.evalExpr(e)
    }
    r
}

/**
 * 中文别名 + 一段**真实调用**它的代码
 *
 * 不能靠「对目标符号求值」来判断是否存在：`define` / `if` / `let` / `while` 这些是
 * **特殊形式**，本来就不在环境里（取作值必然 `UnboundVariable`，那是正常行为）。
 * 只有把它们用在真实位置才能区分「存在但不可取值」与「根本不存在」。
 */
func aliasExercises(): Array<(String, String)> {
    [
        ("define", "(定义 zz 1) zz"),
        ("lambda", "((过程 (x) x) 7)"),
        ("if", "(如果 #t 1 2)"),
        ("let", "(让 [x 1] x)"),
        ("println", "(打印 1)"),
        ("print", "(显示 1)"),
        ("when", "(当 #t 1)"),
        ("unless", "(除非 #f 1)"),
        ("while", "(循环 #f 1)"),
        ("dotimes", "(重复 (i 1) 1)")]
}

@Test
class KeywordAliasTest {
    /**
     * 每个别名的目标符号都必须能在环境里求值到
     */
    @TestCase
    func testAllAliasTargetsExist() {
        println("\n=== 中文别名的目标是否存在 ===")
        var bad = ArrayList<String>()
        let exercises = aliasExercises()
        for ((target, code) in exercises) {
            let r = evalZh(code)
            match (r) {
                case Error(e) => if (e.kind.name() == "UnboundVariable"
                    || e.kind.name() == "UndefinedFunction") {
                    bad.add("${target}：${code}\n    → ${e.kind.name()}: ${e.message}")
                }
                case _ => ()
            }
        }
        if (bad.size > 0) {
            var detail = ""
            for (b in bad) {
                detail = detail + "\n  " + b
            }
            @Fail("以下中文关键字用不了（悬空别名：解析到的英文名不存在，" +
                "报错里只有英文，中文写作者无从下手）：${detail}")
        }
        println("  ✓ ${exercises.size} 个中文关键字都能真实使用")
    }

    /** 中文关键字真的能用：`(循环 …)` 就是 `(while …)` */
    @TestCase
    func testChineseLoopWorks() {
        println("\n=== 中文循环关键字 ===")
        let r = evalZh(
            "(定义 i 0)\n" +
            "(定义 s 0)\n" +
            "(循环 (< i 3) (让 () (定义 dummy 0)) (set! s (+ s 1)) (set! i (+ i 1)))\n" +
            "s")
        match (r) {
            case Int(n) => if (n != 3) {
                @Fail("(循环 ...) 应等价于 while，跑 3 轮，实际 ${n}（原始 ${r.toString()}）")
            }
            case other => @Fail("应返回 3，实际 ${other.toString()}")
        }
        println("  ✓ (循环 ...) 等价于 while")
    }

    /** `(重复 (i n) ...)` 等价于 `(dotimes (i n) ...)` */
    @TestCase
    func testChineseDotimesWorks() {
        println("\n=== 中文计数循环关键字 ===")
        let r = evalZh(
            "(定义 n 0)\n(重复 (i 4) (set! n (+ n 1)))\nn")
        match (r) {
            case Int(v) => if (v != 4) {
                @Fail("(重复 ...) 应等价于 dotimes，跑 4 轮，实际 ${v}")
            }
            case other => @Fail("应返回 4，实际 ${other.toString()}")
        }
        println("  ✓ (重复 (i 4) ...) 等价于 dotimes")
    }
}
