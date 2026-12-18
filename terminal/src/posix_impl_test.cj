package ystyle::xisp_terminal

import std.collection.ArrayList
import std.unittest.*
import std.unittest.testmacro.*

/**
 * POSIX readKey 的 UTF-8 跨缓冲边界测试。
 *
 * readBuf 固定 64 字节；一个多字节字符正好跨第 64 字节时，旧实现只修补
 * `readPos == 0` 的情况，readPos > 0 时把首字节和两个续字节各当一字符，
 * 输出 3 个 U+FFFD —— 长中文输入里落在边界上的那个字被吞掉。
 */
@When[os != "Windows"]
class ScriptedReader {
    private var chunks: ArrayList<Array<Byte>>
    private var idx: Int64 = 0
    private var chunkOff: Int64 = 0
    var readCalls: Int64 = 0

    init(chunks: ArrayList<Array<Byte>>) { this.chunks = chunks }

    func hasData(): Bool {
        if (this.idx >= this.chunks.size) { return false }
        if (this.chunkOff < this.chunks[this.idx].size) { return true }
        return this.idx + 1 < this.chunks.size
    }

    func read(buf: CPointer<Byte>, max: Int64): Int64 {
        this.readCalls = this.readCalls + 1
        if (max <= 0) { return 0 }
        while (this.idx < this.chunks.size) {
            let chunk = this.chunks[this.idx]
            if (this.chunkOff < chunk.size) {
                var n = chunk.size - this.chunkOff
                if (n > max) { n = max }
                for (i in 0..n) {
                    unsafe { (buf + i).write(chunk[this.chunkOff + i]) }
                }
                this.chunkOff = this.chunkOff + n
                if (this.chunkOff >= chunk.size) {
                    this.idx = this.idx + 1
                    this.chunkOff = 0
                }
                return n
            }
            this.idx = this.idx + 1
            this.chunkOff = 0
        }
        0
    }
}

@When[os != "Windows"]
@Test
class PosixReadKeyTest {
    func boundaryChunk(lastByte: Byte): Array<Byte> {
        var first = Array<Byte>(64, repeat: 0)
        for (i in 0..63) { first[i] = 0x61 }   // 'a' * 63
        first[63] = lastByte
        first
    }

    func terminalFor(chunks: ArrayList<Array<Byte>>): PlatformTerminal {
        let reader = ScriptedReader(chunks)
        PlatformTerminal({ buf, max => reader.read(buf, max) }, { _ => reader.hasData() })
    }

    func expectAsciiA(t: PlatformTerminal, n: Int64): Unit {
        var i = 0
        while (i < n) {
            match (t.readKey()) {
                case Some(ev) =>
                    match (ev.code) {
                        case KeyCode.Char(r) => @Assert(r == Rune(UInt32(0x61)))
                        case _ => @Fail("expected 'a'")
                    }
                case None => @Fail("unexpected EOF")
            }
            i = i + 1
        }
    }

    func expectChar(t: PlatformTerminal, expected: UInt32): Unit {
        match (t.readKey()) {
            case Some(ev) =>
                match (ev.code) {
                    case KeyCode.Char(r) => @Assert(r == Rune(expected))
                    case _ => @Fail("expected char")
                }
            case None => @Fail("unexpected EOF")
        }
    }

    @TestCase
    func cjkAcross64ByteBoundaryKeepsFollowingInput() {
        // 前 64 字节：63 个 'a' + '中'(E4 B8 AD) 的首字节；剩下 2 字节在下一块，
        // 且后面紧跟 'x' —— 补齐时只许要缺的 2 字节，不能连 'x' 一起吞掉。
        let chunks = ArrayList<Array<Byte>>()
        chunks.add(this.boundaryChunk(UInt8(0xE4)))
        let tail: Array<Byte> = [UInt8(0xB8), UInt8(0xAD), UInt8(0x78)]
        chunks.add(tail)
        let t = this.terminalFor(chunks)
        this.expectAsciiA(t, 63)
        this.expectChar(t, 0x4E2D)
        this.expectChar(t, 0x78)   // 'x' 没被多读丢掉
        match (t.readKey()) {
            case None => ()
            case Some(_) => @Fail("expected EOF after x")
        }
    }

    @TestCase
    func emojiAcross64ByteBoundary() {
        // 😀 = F0 9F 98 80（4 字节）
        let chunks = ArrayList<Array<Byte>>()
        chunks.add(this.boundaryChunk(UInt8(0xF0)))
        let tail: Array<Byte> = [UInt8(0x9F), UInt8(0x98), UInt8(0x80)]
        chunks.add(tail)
        let t = this.terminalFor(chunks)
        this.expectAsciiA(t, 63)
        this.expectChar(t, 0x1F600)
    }

    @TestCase
    func latinAcross64ByteBoundary() {
        // é = C3 A9（2 字节）
        let chunks = ArrayList<Array<Byte>>()
        chunks.add(this.boundaryChunk(UInt8(0xC3)))
        let tail: Array<Byte> = [UInt8(0xA9)]
        chunks.add(tail)
        let t = this.terminalFor(chunks)
        this.expectAsciiA(t, 63)
        this.expectChar(t, 0x00E9)
    }

    @TestCase
    func truncatedUtf8AtEofYieldsSingleReplacement() {
        let chunks = ArrayList<Array<Byte>>()
        chunks.add(this.boundaryChunk(UInt8(0xE4)))
        let t = this.terminalFor(chunks)
        this.expectAsciiA(t, 63)
        this.expectChar(t, 0xFFFD)
        match (t.readKey()) {
            case None => ()
            case Some(_) => @Fail("expected EOF after replacement")
        }
    }

    @TestCase
    func escapeArrowStillWorks() {
        let chunks = ArrayList<Array<Byte>>()
        let seq: Array<Byte> = [UInt8(0x1B), UInt8(0x5B), UInt8(0x41)]
        chunks.add(seq)
        let t = this.terminalFor(chunks)
        match (t.readKey()) {
            case Some(ev) =>
                match (ev.code) {
                    case KeyCode.Up => ()
                    case _ => @Fail("expected Up")
                }
            case None => @Fail("unexpected EOF")
        }
    }

    @TestCase
    func standaloneEscReturnsWithoutWaitingForMoreInput() {
        // 单按 Esc：不得再发起一次阻塞读（那会让 Esc 永远回不来，后面按键还被拼成 Alt+key）
        let chunks = ArrayList<Array<Byte>>()
        let esc: Array<Byte> = [UInt8(0x1B)]
        chunks.add(esc)
        let reader = ScriptedReader(chunks)
        let t = PlatformTerminal({ buf, max => reader.read(buf, max) }, { _ => reader.hasData() })
        match (t.readKey()) {
            case Some(ev) =>
                match (ev.code) {
                    case KeyCode.Esc => ()
                    case _ => @Fail("expected Esc")
                }
            case None => @Fail("unexpected EOF")
        }
        @Expect(reader.readCalls, 1)
        match (t.readKey()) {
            case None => ()
            case Some(_) => @Fail("expected EOF after Esc")
        }
    }

    @TestCase
    func arrowSequenceSplitAcrossReadsStillParses() {
        // 转义序列分几次到达：等一小段补齐后仍应解析成方向键，而不是当成 Esc + 普通字符
        let chunks = ArrayList<Array<Byte>>()
        let esc: Array<Byte> = [UInt8(0x1B)]
        let open: Array<Byte> = [UInt8(0x5B)]
        let up: Array<Byte> = [UInt8(0x41)]
        chunks.add(esc)
        chunks.add(open)
        chunks.add(up)
        let t = this.terminalFor(chunks)
        match (t.readKey()) {
            case Some(ev) =>
                match (ev.code) {
                    case KeyCode.Up => ()
                    case _ => @Fail("expected Up from split sequence")
                }
            case None => @Fail("unexpected EOF")
        }
    }

    @TestCase
    func escFollowedByCharInSameChunkIsAlt() {
        // 同一块里 ESC + 普通字符仍是 Alt+字符（保持既有语义）
        let chunks = ArrayList<Array<Byte>>()
        let seq: Array<Byte> = [UInt8(0x1B), UInt8(0x78)]
        chunks.add(seq)
        let t = this.terminalFor(chunks)
        match (t.readKey()) {
            case Some(ev) =>
                @Expect(ev.modifiers.contains(KeyModifiers.ALT), true)
                match (ev.code) {
                    case KeyCode.Char(r) => @Expect(r, Rune(UInt32(0x78)))
                    case _ => @Fail("expected Alt+x")
                }
            case None => @Fail("unexpected EOF")
        }
    }
}
