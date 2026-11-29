package ystyle::xisp.parser

import std.unittest.*
import std.unittest.testmacro.*
import std.collection.ArrayList

/**
 * Lexer 测试项
 */
class LexerTestItem {
    LexerTestItem(let input: String, let expectedTokens: Array<Token>) {}
}

var lexerTests = ArrayList<LexerTestItem>([
    // 基本括号
    LexerTestItem(
        "()",
        [Token.LeftParen, Token.RightParen]
    ),
    // 数字
    LexerTestItem(
        "42 3.14",
        [Token.Int(42), Token.Float(3.14)]
    ),
    // 科学计数法：带指数的一律是浮点
    LexerTestItem(
        "1e3 1E3 1e-3 1.5e3 1.5E+2 2e-10",
        [Token.Float(1000.0), Token.Float(1000.0), Token.Float(0.001),
            Token.Float(1500.0), Token.Float(150.0), Token.Float(2e-10)]
    ),
    // 指数带负号开头也要能解析（数本身是负的）
    LexerTestItem(
        "-1e-3 -2.5E2",
        [Token.Float(-0.001), Token.Float(-250.0)]
    ),
    // `e` 后面不跟数字时不吞 e：保持「数字 + 符号」的宽松解析
    LexerTestItem(
        "1e",
        [Token.Int(1), Token.Symbol("e")]
    ),
    LexerTestItem(
        "1e+",
        [Token.Int(1), Token.Symbol("e+")]
    ),
    // 符号
    LexerTestItem(
        "foo bar+baz? test123 中文",
        [Token.Symbol("foo"), Token.Symbol("bar+baz?"), Token.Symbol("test123"), Token.Symbol("中文")]
    ),
    // 布尔值
    LexerTestItem(
        "#t #f #true #false",
        [Token.Boolean(true), Token.Boolean(false), Token.Boolean(true), Token.Boolean(false)]
    ),
    // 字符串
    LexerTestItem(
        "\"hello\" \"world\\n\"",
        [Token.String("hello"), Token.String("world\n")]
    ),
    // 注释
    LexerTestItem(
        "42 ; comment\n100",
        [Token.Int(42), Token.Int(100)]
    ),
    // 空白符
    LexerTestItem(
        "  (  foo  bar  )  ",
        [Token.LeftParen, Token.Symbol("foo"), Token.Symbol("bar"), Token.RightParen]
    ),
    // 点对（空格包围的 . 是独立 token）
    LexerTestItem(
        "(a . b)",
        [Token.LeftParen, Token.Symbol("a"), Token.Dot, Token.Symbol("b"), Token.RightParen]
    ),
    // 带点的符号（模块符号）
    LexerTestItem(
        "pkg1.greet pkg2.call-func test.module.symbol",
        [Token.Symbol("pkg1.greet"), Token.Symbol("pkg2.call-func"), Token.Symbol("test.module.symbol")]
    ),
    // 引用
    LexerTestItem(
        "'foo",
        [Token.Quote, Token.Symbol("foo")]
    ),

    // ===== 中文测试用例 =====

    // 纯中文符号
    LexerTestItem(
        "中文符号 测试变量",
        [Token.Symbol("中文符号"), Token.Symbol("测试变量")]
    ),
    // 中英文混合符号
    LexerTestItem(
        "my变量 foo函数 test123测试",
        [Token.Symbol("my变量"), Token.Symbol("foo函数"), Token.Symbol("test123测试")]
    ),
    // 中文数字混合
    LexerTestItem(
        "数值1 值2 第三个值",
        [Token.Symbol("数值1"), Token.Symbol("值2"), Token.Symbol("第三个值")]
    ),
    // 中文带特殊字符
    LexerTestItem(
        "变量+值 测试?结果",
        [Token.Symbol("变量+值"), Token.Symbol("测试?结果")]
    ),
    // 中文在字符串中
    LexerTestItem(
        "\"你好世界\" \"测试\\n字符串\"",
        [Token.String("你好世界"), Token.String("测试\n字符串")]
    ),
    // 中文在注释中
    LexerTestItem(
        "42 ; 这是一个中文注释\n100",
        [Token.Int(42), Token.Int(100)]
    ),
    // 中文符号表达式
    LexerTestItem(
        "(定义 函数 (参数) 函数体)",
        [Token.LeftParen, Token.Symbol("定义"), Token.Symbol("函数"), Token.LeftParen, Token.Symbol("参数"), Token.RightParen, Token.Symbol("函数体"), Token.RightParen]
    ),
    // 中文解构绑定
    LexerTestItem(
        "(让 ((首 . 其余) 列表))",
        [Token.LeftParen, Token.Symbol("让"), Token.LeftParen, Token.LeftParen, Token.Symbol("首"), Token.Dot, Token.Symbol("其余"), Token.RightParen, Token.Symbol("列表"), Token.RightParen, Token.RightParen]
    ),
    // 多个中文符号
    LexerTestItem(
        "加法 减法 乘法 除法",
        [Token.Symbol("加法"), Token.Symbol("减法"), Token.Symbol("乘法"), Token.Symbol("除法")]
    ),
    // 中文带下划线
    LexerTestItem(
        "my_变量 测试_数据 foo_bar函数",
        [Token.Symbol("my_变量"), Token.Symbol("测试_数据"), Token.Symbol("foo_bar函数")]
    ),
    // 日文符号
    LexerTestItem(
        "日本語 変数 テスト",
        [Token.Symbol("日本語"), Token.Symbol("変数"), Token.Symbol("テスト")]
    ),
    // 韩文符号
    LexerTestItem(
        "한국어 변수 함수",
        [Token.Symbol("한국어"), Token.Symbol("변수"), Token.Symbol("함수")]
    ),
    // 混合Unicode
    LexerTestItem(
        "test测试 変数foo 변수bar",
        [Token.Symbol("test测试"), Token.Symbol("変数foo"), Token.Symbol("변수bar")]
    ),
    // 测试 match 表达式 - 简化版，验证括号匹配
    LexerTestItem(
        "(match 5 1 \"one\" 5 \"five\")",
        [
            Token.LeftParen, Token.Symbol("match"),
            Token.Int(5),
            Token.Int(1), Token.String("one"),
            Token.Int(5), Token.String("five"),
            Token.RightParen
        ]
    ),
    // ===== shebang 测试用例 =====

    // shebang 后面跟代码
    LexerTestItem(
        "#!/usr/bin/env xisp-cli\n(println \"test\")",
        [Token.LeftParen, Token.Symbol("println"), Token.String("test"), Token.RightParen]
    ),
    // shebang 后面直接换行，然后定义
    LexerTestItem(
        "#!/usr/bin/env xisp-cli\n\n(define x 42)",
        [Token.LeftParen, Token.Symbol("define"), Token.Symbol("x"), Token.Int(42), Token.RightParen]
    ),
    // shebang 后面跟注释，然后代码
    LexerTestItem(
        "#!/usr/bin/env xisp-cli\n;; this is a comment\n(println \"test\")",
        [Token.LeftParen, Token.Symbol("println"), Token.String("test"), Token.RightParen]
    ),
    LexerTestItem(
        "# #other #t #false - -42 -3.14 :key :中文",
        [Token.Symbol("#"), Token.Symbol("#other"), Token.Boolean(true), Token.Boolean(false),
         Token.Symbol("-"), Token.Int(-42), Token.Float(-3.14), Token.Keyword("key"), Token.Keyword("中文")]
    ),
    LexerTestItem(
        "'`,,@()[]{}#{ \"|~😀\" #\"|~😀\"",
        [Token.Quote, Token.Backquote, Token.Comma, Token.CommaAt, Token.LeftParen, Token.RightParen,
         Token.VectorStart, Token.VectorEnd, Token.HashMapStart, Token.HashMapEnd, Token.HashSetStart,
         Token.String("|~😀"), Token.String("::INTERPOLATE::|~😀")]
    ),
    LexerTestItem("#", [Token.Symbol("#")]),
    // Unicode 空白：全角空格 / NBSP / 行分隔符 / 段分隔符 / NEL 都按空白处理
    LexerTestItem(
        "(+ 1\u{3000}2\u{00A0}3\u{2028}4\u{2029}5\u{0085}6)",
        [Token.LeftParen, Token.Symbol("+"), Token.Int(1), Token.Int(2), Token.Int(3),
         Token.Int(4), Token.Int(5), Token.Int(6), Token.RightParen]
    ),
    LexerTestItem(
        "前面\u{3000}后面",
        [Token.Symbol("前面"), Token.Symbol("后面")]
    ),
    // 不是 shebang（只有 #，后面不是 !）
    LexerTestItem(
        "#not a shebang\n(define x 42)",
        [Token.Symbol("#not"), Token.Symbol("a"), Token.Symbol("shebang"), Token.LeftParen, Token.Symbol("define"), Token.Symbol("x"), Token.Int(42), Token.RightParen]
    ),
])

/**
 * Lexer 测试
 */
@Test
class LexerTest {
    @TestCase
    func testUnsupportedRuneMakesProgress() {
        let lexer = Lexer("|")
        let first = lexer.nextToken()
        let second = lexer.nextToken()
        @Expect(second == Token.EOF)
        match (first) {
            case Token.Error(message) => @Expect(!message.isEmpty())
            case _ => @Fail("Expected an error for '|', got ${first.toString()}")
        }
    }

    @TestCase
    func testUnsupportedRunesRecoverToSymbol() {
        for (input in ["~", "😀", "\u{0000}", "\u{0301}"]) {
            let lexer = Lexer("foo" + input + "中文")
            @Expect(lexer.nextToken() == Token.Symbol("foo"))
            match (lexer.nextToken()) {
                case Token.Error(message) => @Expect(message.contains(input))
                case _ => @Fail("Expected an error for unsupported rune: ${input}")
            }
            @Expect(lexer.nextToken() == Token.Symbol("中文"))
            @Expect(lexer.nextToken() == Token.EOF)
        }
    }

    @TestCase
    func testConsecutiveUnsupportedRunes() {
        let lexer = Lexer("#|~😀-42")
        @Expect(lexer.nextToken() == Token.Symbol("#"))
        for (_ in 0..3) {
            match (lexer.nextToken()) {
                case Token.Error(_) => ()
                case _ => @Fail("Expected one error per unsupported rune")
            }
        }
        @Expect(lexer.nextToken() == Token.Int(-42))
        @Expect(lexer.nextToken() == Token.EOF)
    }

    @TestCase
    func testUnicodeWhitespaceSeparatesSymbols() {
        for (ws in ["\u{3000}", "\u{00A0}", "\u{1680}", "\u{2028}", "\u{2029}", "\u{0085}"]) {
            let tokens = Lexer("a" + ws + "b").tokenize()
            @Expect(tokens.size == 2)
            @Expect(tokens[0] == Token.Symbol("a"))
            @Expect(tokens[1] == Token.Symbol("b"))
        }
    }

    @TestCase
    func testUnicodeWhitespaceAtLineStartIsSkipped() {
        // 全角空格出现在行首 / 括号内也不该产生 token
        let tokens = Lexer("\u{3000}(define\u{3000}x\u{3000}1)").tokenize()
        @Expect(tokens.size == 5)
        @Expect(tokens[0] == Token.LeftParen)
        @Expect(tokens[1] == Token.Symbol("define"))
    }

    @TestCase
    func testUnexpectedCharacterReportsCodePoint() {
        // 控制字符 / 不可见字符：光看字面量看不出是哪一个，报错要带码点
        let inputs = ["|", "\u{0007}", "😀"]
        let expected = ["U+007C", "U+0007", "U+1F600"]
        for (i in 0..inputs.size) {
            match (Lexer(inputs[i]).nextToken()) {
                case Token.Error(message) => @Expect(message.contains(expected[i]))
                case _ => @Fail("expected an error for: ${inputs[i]}")
            }
        }
    }

@TestCase
    func testInterpolateStringLeadingEscape() {
        // 转义出现在 #" 之后第一位：原先 parts 还是空的，parts[parts.size - 1] 越界
        let inputs = ["#\"\\n\"", "#\"\\tA\"", "#\"\\nworld\""]
        let expected = ["::INTERPOLATE::\n", "::INTERPOLATE::\tA", "::INTERPOLATE::\nworld"]
        for (i in 0..inputs.size) {
            let tokens = Lexer(inputs[i]).tokenize()
            @Expect(tokens.size == 1)
            @Expect(tokens[0] == Token.String(expected[i]))
        }
    }

    @TestCase
    func testTokenize() {
        for (testIdx in 0..lexerTests.size) {
            let test = lexerTests[testIdx]
            println("[${testIdx}] Testing: ${test.input}")

            let lexer = Lexer(test.input)
            let tokens = lexer.tokenize()

            for (i in 0..test.expectedTokens.size) {
                if (i >= tokens.size) {
                    @Fail("[${testIdx}/${i}] Token stream exceeded expected length. Expected ${test.expectedTokens.size} tokens, got ${tokens.size}")
                }

                let actual = tokens[i]
                let expected = test.expectedTokens[i]

                println("[${testIdx}/${i}] actual: ${actual.toString()}, expected: ${expected.toString()}")

                if (!(actual == expected)) {
                    @Fail("[${testIdx}/${i}] Expected ${expected.toString()}, got ${actual.toString()}")
                }
            }

            // 检查是否有额外的 token
            if (tokens.size > test.expectedTokens.size) {
                @Fail("[${testIdx}] Expected ${test.expectedTokens.size} tokens, got ${tokens.size}")
            }
        }
    }
}
