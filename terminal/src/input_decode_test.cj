package ystyle::xisp_terminal

import std.unittest.*
import std.unittest.testmacro.*

/**
 * stdin 行解码测试：核心诉求是「非 UTF-8 输入（Windows 上是 GBK）不能让 REPL 崩」。
 *
 * 修复前：`readln()` 用 unchecked 解码得到含非法标量值的 String，REPL 里接着
 * `toRuneArray()` 就抛 `IllegalArgumentException: Invalid unicode scalar value.`，
 * 整个 REPL 直接退出（Windows 上敲中文必现）。
 */
@Test
class InputDecodeTest {
    @TestCase
    func passThroughAscii() {
        @Expect(normalizeStdinLine("(+ 1 2)"), "(+ 1 2)")
    }

    @TestCase
    func passThroughUtf8() {
        // 合法 UTF-8 不能被改动（否则 Linux/macOS 的中文输入会被糟蹋）
        let s = "(println \"中文\")"
        @Expect(normalizeStdinLine(s), s)
    }

    @TestCase
    func gbkBytesNeverThrow() {
        // "中文" 的 GBK 字节：D6 D0 CE C4 —— 不是合法 UTF-8
        let gbk: Array<UInt8> = [UInt8(0xD6), UInt8(0xD0), UInt8(0xCE), UInt8(0xC4)]
        let raw = unsafe { String.fromUtf8Unchecked(gbk) }
        let fixed = normalizeStdinLine(raw)
        // 关键：结果必须能安全遍历（修复前这里抛异常）
        @Expect(fixed.toRuneArray().size > 0, true)
    }

    @TestCase
    func truncatedUtf8NeverThrow() {
        // "中"(E4 B8 AD) 只剩前两字节：跨 read 边界被截断的情形
        let raw = unsafe { String.fromUtf8Unchecked([UInt8(0xE4), UInt8(0xB8)]) }
        let fixed = normalizeStdinLine(raw)
        @Expect(fixed.toRuneArray().size > 0, true)
    }

    @TestCase
    func emptyLine() {
        @Expect(normalizeStdinLine(""), "")
    }
}

/**
 * CONSOLE_SCREEN_BUFFER_INFO 解析：`srWindow` 偏移错一位不会报错，只会让 TUI 永远按
 * 80x24 排版。构造一条 22 字节记录验证（dwSize / cursor / attributes 在前，srWindow
 * 从偏移 10 开始）。
 */
@Test
class ScreenBufferInfoTest {
    @TestCase
    func parse120x40() {
        let b = Array<Byte>(22, repeat: 0)
        // dwSize (0..3)、dwCursorPosition (4..7)、wAttributes (8..9) 都是干扰项
        b[8] = UInt8(0x07); b[9] = UInt8(0x00)
        func put(off: Int64, v: Int64) {
            b[off] = UInt8(v & 0xFF)
            b[off + 1] = UInt8((v >> 8) & 0xFF)
        }
        // srWindow: Left=0 Top=0 Right=119 Bottom=39  → 120x40
        put(10, 0); put(12, 0); put(14, 119); put(16, 39)
        let (cols, rows) = windowSizeFromScreenBufferInfo(b)
        @Expect(cols, 120)
        @Expect(rows, 40)
    }

    @TestCase
    func parseOffsetWindow() {
        // 非零起点窗口（滚过屏的情况）：Left=5 Top=2 Right=84 Bottom=26 → 80x25
        let b = Array<Byte>(22, repeat: 0)
        func put(off: Int64, v: Int64) {
            b[off] = UInt8(v & 0xFF)
            b[off + 1] = UInt8((v >> 8) & 0xFF)
        }
        put(10, 5); put(12, 2); put(14, 84); put(16, 26)
        let (cols, rows) = windowSizeFromScreenBufferInfo(b)
        @Expect(cols, 80)
        @Expect(rows, 25)
    }

    @TestCase
    func tooShortIsZero() {
        let (cols, rows) = windowSizeFromScreenBufferInfo(Array<Byte>(4, repeat: 0))
        @Expect(cols, 0)
        @Expect(rows, 0)
    }
}
