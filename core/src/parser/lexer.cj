package ystyle::xisp.parser

import std.collection.ArrayList
import std.convert.*
import std.unicode.UnicodeRuneExtension  // 用于 Unicode 字母判断（支持中文）

/**
 * 词法分析器（Lexer）
 *
 * 将 Lisp 源代码字符串转换为 Token 流
 */
public class Lexer {
    /**
     * 输入的 Rune 数组
     */
    private var runeArray: Array<Rune>

    /**
     * 当前位置
     */
    private var pos: Int64

    /**
     * 严格模式：未闭合的字符串字面量产出 Error token，
     * 而不是把剩余输入一律当作字符串内容。
     * 默认关闭——REPL 的连续输入依赖宽松行为。
     */
    private var strict: Bool = false

    /**
     * 构造函数
     */
    public init(input: String) {
        this.runeArray = input.toRuneArray()
        this.pos = 0
    }

    /**
     * 启用或关闭严格模式。见 {@link strict}。
     */
    public func setStrict(strict: Bool): Unit {
        this.strict = strict
    }

    /**
     * 获取当前位置的 Rune
     */
    private func peek(): ?Rune {
        if (this.pos < this.runeArray.size) {
            Some(this.runeArray[this.pos])
        } else {
            None
        }
    }

    /**
     * 获取当前位置之后的 Rune
     */
    private func peekAhead(offset: Int64): ?Rune {
        let newPos = this.pos + offset
        if (newPos < this.runeArray.size) {
            Some(this.runeArray[newPos])
        } else {
            None
        }
    }

    /**
     * 前进一个 Rune
     */
    private func advance(): ?Rune {
        let r = this.peek()
        this.pos = this.pos + 1
        r
    }

    /**
     * 跳过空白字符
     *
     * 按 Unicode White_Space 判断（含全角空格 U+3000、NBSP U+00A0、行/段分隔符
     * U+2028 / U+2029 等）。只认 ASCII 空白时，中文输入环境下极常见的全角空格
     * 会被当成非法字符报语法错误。
     */
    private func skipWhitespace() {
        while (let Some(r) <- this.peek()) {
            if (!r.isWhiteSpace()) {
                break
            }
            this.advance()
        }
    }

    /**
     * 跳过注释（分号到行尾）
     */
    private func skipComment() {
        while (let Some(r) <- this.peek()) {
            this.advance()
            if (r == r'\n') {
                break
            }
        }
    }

    /**
     * 跳过空白和注释
     */
    private func skipWhitespaceAndComments() {
        while (true) {
            this.skipWhitespace()
            if (let Some(r) <- this.peek() && r == r';') {
                this.advance()
                this.skipComment()
            } else {
                break
            }
        }
    }

    /**
     * 读取数字
     * 支持整数和小数，包括负数
     * 前提：当前位置是数字或负号后跟数字
     */
    private func readNumber(): Token {
        let start = this.pos
        var hasDecimalPoint = false

        // 处理负号
        if (let Some(r) <- this.peek() && r == r'-') {
            this.advance()
        }

        // 读取整数部分
        while (let Some(r) <- this.peek()) {
            if (r.isAsciiNumber()) {
                this.advance()
            } else {
                break
            }
        }

        // 读取小数部分
        if (let Some(r1) <- this.peek() && r1 == r'.') {
            if (let Some(r2) <- this.peekAhead(1) && r2.isAsciiNumber()) {
                this.advance()  // 跳过 '.'
                hasDecimalPoint = true
                while (let Some(r) <- this.peek() && r.isAsciiNumber()) {
                    this.advance()
                }
            }
        }

        // 读取指数部分（科学计数法）：`1e3` / `1e-3` / `1.5E+2`
        //
        // 只在 `e` / `E` 后面**确实跟着数字**时才吃进来。`1e` 这种保持原样
        // （数字 1 后面跟符号 e）—— Lisp 里 `(foo 1e)` 很可能是 `(foo 1 e)` 的笔误，
        // 宽松解析比直接报「非法数字字面量」更有用，而且不会让合法输入变少。
        var hasExponent = false
        if (let Some(er) <- this.peek() && (er == r'e' || er == r'E')) {
            var digitsAt: Int64 = 1
            if (let Some(sign) <- this.peekAhead(digitsAt) && (sign == r'+' || sign == r'-')) {
                digitsAt = digitsAt + 1
            }
            if (let Some(d) <- this.peekAhead(digitsAt) && d.isAsciiNumber()) {
                this.advance()  // 吃掉 e / E
                if (let Some(sign) <- this.peek() && (sign == r'+' || sign == r'-')) {
                    this.advance()
                }
                while (let Some(d2) <- this.peek() && d2.isAsciiNumber()) {
                    this.advance()
                }
                hasExponent = true
            }
        }

        let runeSlice = this.runeArray[start..this.pos]
        let numStr = String(runeSlice)

        if (hasDecimalPoint || hasExponent) {
            // 浮点数。带指数的一律是浮点：`1e3` 的写法本身就暗示浮点语境，
            // 而且 `1e-3` 必然是浮点 —— 分两种类型只会让人猜不到 `1e3` 得到什么。
            let num = Float64.parse(numStr)
            Token.Float(num)
        } else {
            // 整数
            let num = Int64.parse(numStr)
            Token.Int(num)
        }
    }

    /**
     * 判断是否为符号字符
     */
    private func isSymbolChar(r: Rune): Bool {
        r == r'_' || r == r'+' || r == r'-' || r == r'*' || r == r'/' ||
        r == r'<' || r == r'>' || r == r'=' || r == r'!' || r == r'?' ||
        r == r'%' || r == r'$' || r == r'#' || r == r'@' || r == r':' ||
        r == r'&' || r == r'.' ||  // 添加 & 符号用于 rest 参数，添加 . 用于模块符号
        r.isAsciiNumber() || r.isLetter()  // 使用 isLetter() 支持 Unicode（包括中文）
        // 移除了 []{} 因为它们是独立的 token
    }

    /**
     * 读取符号
     * 符号可以包含字母、数字和特殊字符（+ - * / < > = ! ? _ 等）
     */
    private func readSymbol(): Token {
        let start = this.pos

        while (let Some(r) <- this.peek()) {
            if (this.isSymbolChar(r)) {
                this.advance()
            } else {
                break
            }
        }

        let runeSlice = this.runeArray[start..this.pos]
        let symStr = String(runeSlice)

        // 检查是否为布尔值
        if (symStr == "#t" || symStr == "#true") {
            return Token.Boolean(true)
        } else if (symStr == "#f" || symStr == "#false") {
            return Token.Boolean(false)
        }

        // 检查是否为关键字（以 : 开头）
        if (symStr.size > 0 && symStr.startsWith(":")) {
            return Token.Keyword(symStr[1..])  // 去掉冒号
        }

        Token.Symbol(symStr)
    }

    /**
     * 读取字符串
     * 支持转义字符
     */
    private func readString(): Token {
        this.advance()  // 跳过开始的 '"'

        var result = ""
        var closed = false
        while (let Some(r) <- this.peek()) {
            if (r == r'"') {
                this.advance()  // 跳过结束的 '"'
                closed = true
                break
            }

            this.advance()
            if (r == r'\\') {
                let nextR = this.advance()
                if (let Some(nr) <- nextR) {
                    // 处理转义字符
                    if (nr == r'n') {
                        result += "\n"
                    } else if (nr == r't') {
                        result += "\t"
                    } else if (nr == r'r') {
                        result += "\r"
                    } else if (nr == r'"') {
                        result += "\""
                    } else if (nr == r'\\') {
                        result += "\\"
                    } else {
                        result += nr.toString()
                    }
                }
            } else {
                result += r.toString()
            }
        }

        if (!closed && this.strict) {
            // 未闭合：把剩余输入当成字符串内容是静默的错误接受，严格模式下显式报错
            return Token.Error("Syntax error: unterminated string literal")
        }
        Token.String(result)
    }

    /**
     * 读取插值字符串
     * 格式：#"text #{expr} more text"
     * 返回包含字符串片段和插值表达式的标记列表
     */
    private func readInterpolateString(): Token {
        this.advance()  // 跳过开始的 '"'

        var parts = ArrayList<String>()
        var hasInterpolation = false
        var closed = false

        while (let Some(r) <- this.peek()) {
            if (r == r'"') {
                this.advance()  // 跳过结束的 '"'
                closed = true
                break
            }

            // 检查插值开始标记 #{
            if (r == r'#') {
                if (let Some(nextR) <- this.peekAhead(1) && nextR == r'{') {
                    // 保存之前的字符串片段
                    parts.add("")
                    hasInterpolation = true

                    // 跳过 #{
                    this.advance()
                    this.advance()

                    // 读取插值表达式直到 }
                    var exprDepth = 1
                    var exprStr = ""
                    while (exprDepth > 0 && let Some(er) <- this.peek()) {
                        this.advance()
                        if (er == r'{') {
                            exprDepth = exprDepth + 1
                            exprStr += er.toString()
                        } else if (er == r'}') {
                            exprDepth = exprDepth - 1
                            if (exprDepth > 0) {
                                exprStr += er.toString()
                            }
                        } else {
                            exprStr += er.toString()
                        }
                    }
                    parts.add("#{" + exprStr + "}")

                    // 继续读取字符串
                    var remainingStr = ""
                    while (let Some(rr) <- this.peek() && rr != r'"' && rr != r'#') {
                        this.advance()
                        remainingStr += rr.toString()
                    }
                    parts.add(remainingStr)
                    continue
                }
            }

            this.advance()
            if (r == r'\\') {
                let nextR = this.advance()
                if (let Some(nr) <- nextR) {
                    // 处理转义字符
                    let decoded = match (nr) {
                        case r'n' => "\n"
                        case r't' => "\t"
                        case r'r' => "\r"
                        case r'"' => "\""
                        case r'\\' => "\\"
                        case _ => nr.toString()
                    }
                    this.appendPart(parts, decoded)
                }
            } else {
                this.appendPart(parts, r.toString())
            }
        }

        // 将所有部分组合成一个特殊标记的字符串
        // 格式: ::INTERPOLATE::part1::#{expr1}::part2::#{expr2}::part3
        if (!closed && this.strict) {
            return Token.Error("Syntax error: unterminated interpolated string literal")
        }
        var combined = "::INTERPOLATE::"
        for (i in 0..parts.size) {
            combined += parts[i]
            if (i < parts.size - 1) {
                combined += "::"
            }
        }
        Token.String(combined)
    }

    /**
     * 把内容追加到插值字符串的最后一个片段
     *
     * 转义可以出现在 `#"` 之后的第一位，此时还没有任何片段；直接
     * `parts[parts.size - 1]` 会越界（曾经抛 `index: -1`）。
     */
    private func appendPart(parts: ArrayList<String>, content: String) {
        if (parts.isEmpty()) {
            parts.add(content)
        } else {
            parts[parts.size - 1] += content
        }
    }

    /**
     * 读取下一个 Token
     */
    public func nextToken(): Token {
        this.skipWhitespaceAndComments()

        if (let Some(r) <- this.peek()) {
            if (r == r'(') {
                this.advance()
                Token.LeftParen
            } else if (r == r')') {
                this.advance()
                Token.RightParen
            } else if (r == r'.') {
                this.advance()
                Token.Dot
            } else if (r == r'\'') {
                this.advance()
                Token.Quote
            } else if (r == r'`') {
                this.advance()
                Token.Backquote
            } else if (r == r',') {
                this.advance()
                // 检查是否是 ,@
                if (let Some(nextR) <- this.peek() && nextR == r'@') {
                    this.advance()
                    Token.CommaAt
                } else {
                    Token.Comma
                }
            } else if (r == r'"') {
                this.readString()
            } else if (r == r'[') {
                this.advance()
                Token.VectorStart
            } else if (r == r']') {
                this.advance()
                Token.VectorEnd
            } else if (r == r'{') {
                this.advance()
                Token.HashMapStart
            } else if (r == r'}') {
                this.advance()
                Token.HashMapEnd
            } else if (r == r'#') {
                this.advance()
                // 检查下一个字符
                if (let Some(nextR) <- this.peek()) {
                    if (nextR == r'{') {
                        this.advance()
                        Token.HashSetStart
                    } else if (nextR == r'"') {
                        this.readInterpolateString()
                    } else if (nextR == r't' || nextR == r'f') {
                        // 布尔值 #t #f 或 #true #false
                        this.pos = this.pos - 1  // 回退到 #
                        this.readSymbol()
                    } else {
                        // 其他情况，将 # 和后续字符作为符号
                        this.pos = this.pos - 1  // 回退
                        this.readSymbol()
                    }
                } else {
                    // 只有 #，作为符号
                    this.pos = this.pos - 1
                    this.readSymbol()
                }
            } else if (r.isAsciiNumber()) {
                this.readNumber()
            } else if (r == r'\\') {
                // 反斜杠转义字符只能在字符串中使用
                // 在代码上下文中遇到 \ 是语法错误
                this.advance()  // 消费 \
                Token.Error("Syntax error: escape character '\\' outside string literal")
            } else if (r == r'-') {
                // 检查是否是负数
                if (let Some(nextR) <- this.peekAhead(1) && nextR.isAsciiNumber()) {
                    this.readNumber()
                } else {
                    this.readSymbol()
                }
            } else if (this.isSymbolChar(r)) {
                this.readSymbol()
            } else {
                // 非法 Rune 必须消费掉一个：readSymbol() 只在 isSymbolChar 成立时才前进，
                // 零进度返回空 Symbol 会让 tokenize() 的 while (token != Token.EOF) 永不结束。
                // 报错带上码点：控制字符 / 不可见字符光看字面量看不出来是哪一个。
                let codePoint = "U+" + UInt32(r).format("04X")
                this.advance()
                Token.Error("Syntax error: unexpected character '${r}' (${codePoint})")
            }
        } else {
            Token.EOF
        }
    }

    /**
     * 跳过 shebang（#!）行
     * 支持 .lisp 脚本作为可执行文件
     */
    private func skipShebang() {
        // 保存当前位置（跳过空白之前）
        let originalPos = this.pos

        // 先跳过开头的空白字符
        this.skipWhitespace()

        // 保存当前位置（跳过空白后）
        let startPos = this.pos

        // 检查是否以 #! 开头
        if (let Some(r1) <- this.peek() && r1 == r'#') {
            this.advance()  // 消费 #
            if (let Some(r2) <- this.peek() && r2 == r'!') {
                this.advance()  // 消费 !

                // 跳过 shebang 行的所有字符，包括换行符
                while (let Some(r) <- this.peek()) {
                    this.advance()
                    // 检查刚才 advance 的字符
                    let prevIndex = this.pos - 1
                    if (prevIndex >= 0 && prevIndex < this.runeArray.size) {
                        let prevChar = this.runeArray[prevIndex]
                        if (prevChar == r'\n') {
                            break
                        }
                    }
                }

                // Shebang 成功跳过，返回成功
                return
            }
        }

        // 不是 shebang，恢复到跳过空白之前的位置
        // 这样，如果不是 shebang，空白字符会被保留，由 nextToken() 处理
        this.pos = originalPos
    }

    /**
     * 获取所有 Token
     */
    public func tokenize(): ArrayList<Token> {
        // 跳过可能的 shebang 行
        this.skipShebang()

        let tokens = ArrayList<Token>()
        var token = this.nextToken()

        while (token != Token.EOF) {
            tokens.add(token)
            token = this.nextToken()
        }

        tokens
    }
}
