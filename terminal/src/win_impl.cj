package ystyle::xisp_terminal

import std.env.*

@When[os == "Windows"]
let STD_INPUT_HANDLE: UInt32 = 0xFFFFFFF6
@When[os == "Windows"]
let STD_OUTPUT_HANDLE: UInt32 = 0xFFFFFFF5
@When[os == "Windows"]
let ENABLE_LINE_INPUT: UInt32 = 0x0002
@When[os == "Windows"]
let ENABLE_ECHO_INPUT: UInt32 = 0x0004
@When[os == "Windows"]
let ENABLE_PROCESSED_INPUT: UInt32 = 0x0001
@When[os == "Windows"]
let ENABLE_VIRTUAL_TERMINAL_PROCESSING: UInt32 = 0x0004
@When[os == "Windows"]
let ENABLE_PROCESSED_OUTPUT: UInt32 = 0x0001
@When[os == "Windows"]
let KEY_EVENT: UInt16 = 0x0001
/// x64 上的 sizeof(INPUT_RECORD)：EventType(2) + 对齐(2) + 联合体(20)
@When[os == "Windows"]
let INPUT_RECORD_SIZE: Int64 = 24
@When[os == "Windows"]
let LEFT_CTRL: UInt32 = 0x0008
@When[os == "Windows"]
let RIGHT_CTRL: UInt32 = 0x0004
@When[os == "Windows"]
let LEFT_ALT: UInt32 = 0x0002
@When[os == "Windows"]
let RIGHT_ALT: UInt32 = 0x0001
@When[os == "Windows"]
let SHIFT_PRESSED: UInt32 = 0x0010

@When[os == "Windows"]
@C
foreign func GetStdHandle(nStdHandle: UInt32): CPointer<Byte>
@When[os == "Windows"]
@C
foreign func GetConsoleMode(hConsole: CPointer<Byte>, lpMode: CPointer<UInt32>): Int32
@When[os == "Windows"]
@C
foreign func SetConsoleMode(hConsole: CPointer<Byte>, dwMode: UInt32): Int32
@When[os == "Windows"]
@C
foreign func ReadConsoleInputW(hConsole: CPointer<Byte>, lpBuffer: CPointer<Byte>, nLength: UInt32, lpNumRead: CPointer<UInt32>): Int32
@When[os == "Windows"]
@C
foreign func GetConsoleScreenBufferInfo(hConsole: CPointer<Byte>, lpInfo: CPointer<Byte>): Int32

@When[os == "Windows"]
public class PlatformTerminal <: Terminal {
    private var rawMode: Bool = false
    private var stdinHandle: CPointer<Byte> = CPointer<Byte>()
    private var stdoutHandle: CPointer<Byte> = CPointer<Byte>()
    private var originalMode: UInt32 = 0

    public func enableRawMode(): Bool {
        if (this.rawMode) { return true }
        this.stdinHandle = unsafe { GetStdHandle(STD_INPUT_HANDLE) }
        this.stdoutHandle = unsafe { GetStdHandle(STD_OUTPUT_HANDLE) }
        let modePtr = unsafe { LibC.malloc<UInt32>(count: 1) }
        if (unsafe { GetConsoleMode(this.stdinHandle, modePtr) } == 0) {
            unsafe { LibC.free(modePtr) }
            return false
        }
        this.originalMode = unsafe { modePtr.read() }
        let newMode = this.originalMode & (!(ENABLE_LINE_INPUT | ENABLE_ECHO_INPUT | ENABLE_PROCESSED_INPUT))
        unsafe { SetConsoleMode(this.stdinHandle, newMode) }
        let outModePtr = unsafe { LibC.malloc<UInt32>(count: 1) }
        if (unsafe { GetConsoleMode(this.stdoutHandle, outModePtr) } != 0) {
            let outMode: UInt32 = unsafe { outModePtr.read() }
            unsafe { SetConsoleMode(this.stdoutHandle, outMode | ENABLE_VIRTUAL_TERMINAL_PROCESSING | ENABLE_PROCESSED_OUTPUT) }
        }
        unsafe { LibC.free(outModePtr) }
        unsafe { LibC.free(modePtr) }
        this.rawMode = true
        true
    }

    public func disableRawMode(): Bool {
        if (!this.rawMode) { return true }
        unsafe { SetConsoleMode(this.stdinHandle, this.originalMode | ENABLE_LINE_INPUT | ENABLE_ECHO_INPUT) }
        this.rawMode = false
        true
    }

    public func isRawModeEnabled(): Bool { this.rawMode }

    public func readKey(): ?KeyEvent {
        // 防御：句柄只在 enableRawMode() 里设置。万一调用方跳过它（或用别的 Terminal 实例
        // 判定过 tty），这里拿空指针去 ReadConsoleInputW 就直接是原生崩溃，且没有任何输出。
        if (this.stdinHandle.isNull()) {
            this.stdinHandle = unsafe { GetStdHandle(STD_INPUT_HANDLE) }
        }
        // 24 是 x64 上的 sizeof(INPUT_RECORD)：2 字节 EventType + 2 字节对齐 +
        // 20 字节联合体（最大成员 MOUSE_EVENT_RECORD）。按 20 或 16 分配都会被
        // ReadConsoleInputW 写越界 —— 4 字节堆溢出（0xC0000374）。
        let recBuf = unsafe { LibC.malloc<Byte>(count: INPUT_RECORD_SIZE) }
        let numRead = unsafe { LibC.malloc<UInt32>(count: 1) }
        keyTrace("malloc rec=${INPUT_RECORD_SIZE}B numRead=4B recNull=${recBuf.isNull()}")
        if (recBuf.isNull() || numRead.isNull()) {
            if (!recBuf.isNull()) { unsafe { LibC.free(recBuf) } }
            if (!numRead.isNull()) { unsafe { LibC.free(numRead) } }
            return None
        }
        // 缓冲区只在这里释放**一次**：循环里每个 `continue` 都是为了等下一个事件，
        // 提前 free 再复用这些指针就是 use-after-free —— 症状同样是
        // 「按一个键之后进程直接消失、退出码 0xC0000374、没有任何输出」。
        try {
            while (true) {
                keyTrace("calling ReadConsoleInputW")
                let rc = unsafe { ReadConsoleInputW(this.stdinHandle, recBuf, 1, numRead) }
                if (rc == 0) {
                    keyTrace("ReadConsoleInputW failed")
                    return None
                }
                let num: UInt32 = unsafe { numRead.read() }
                if (num == 0) {
                    return None
                }
                let b0: Byte = unsafe { (recBuf).read() }
                let b1: Byte = unsafe { (recBuf + 1).read() }
                let eventType = UInt16(b0) | (UInt16(b1) << 8)
                keyTrace("eventType=${eventType}")
                if (eventType != KEY_EVENT) { continue }
                let keyDown: Byte = unsafe { (recBuf + 4).read() }
                if ((keyDown & 0x01) == 0) { continue }
                // KEY_EVENT_RECORD 在 INPUT_RECORD 内的偏移（x64 实测）：
                //   +4 bKeyDown(4) +8 wRepeatCount +10 wVirtualKeyCode +12 wVirtualScanCode
                //   +14 uChar(2)   +16 dwControlKeyState(4)
                let ch_l0: Byte = unsafe { (recBuf + 14).read() }
                let ch_l1: Byte = unsafe { (recBuf + 15).read() }
                let uChar = UInt16(ch_l0) | (UInt16(ch_l1) << 8)
                let vk_l0: Byte = unsafe { (recBuf + 10).read() }
                let vk_l1: Byte = unsafe { (recBuf + 11).read() }
                let vkCode = UInt16(vk_l0) | (UInt16(vk_l1) << 8)
                let ck0: UInt32 = UInt32(unsafe { (recBuf + 16).read() })
                let ck1: UInt32 = UInt32(unsafe { (recBuf + 17).read() })
                let ck2: UInt32 = UInt32(unsafe { (recBuf + 18).read() })
                let ck3: UInt32 = UInt32(unsafe { (recBuf + 19).read() })
                let ctrlState = ck0 | (ck1 << 8) | (ck2 << 16) | (ck3 << 24)
                let mods = parseWinMods(ctrlState)
                keyTrace("vk=${vkCode} uChar=${uChar} ctrl=${ctrlState}")
                // 顺序很重要：Windows 上 Enter/Backspace/Tab/Esc 的 UnicodeChar 分别是
                // 13/8/9/27，先判 uChar 会把它们当成普通字符插入。
                if ((ctrlState & (LEFT_CTRL | RIGHT_CTRL)) != 0 && uChar >= 1 && uChar <= 26) {
                    return Some(KeyEvent(KeyCode.Char(Rune(UInt32(uChar + 0x60))),
                        KeyModifiers(KeyModifiers.CONTROL)))
                }
                if (vkCode == 0x08) { return Some(KeyEvent(KeyCode.Backspace, mods)) }
                if (vkCode == 0x09) { return Some(KeyEvent(KeyCode.Tab, mods)) }
                if (vkCode == 0x0D) { return Some(KeyEvent(KeyCode.Enter, mods)) }
                if (vkCode == 0x1B) { return Some(KeyEvent(KeyCode.Esc, mods)) }
                if (vkCode == 0x21) { return Some(KeyEvent(KeyCode.PageUp, mods)) }
                if (vkCode == 0x22) { return Some(KeyEvent(KeyCode.PageDown, mods)) }
                if (vkCode == 0x23) { return Some(KeyEvent(KeyCode.End, mods)) }
                if (vkCode == 0x24) { return Some(KeyEvent(KeyCode.Home, mods)) }
                if (vkCode == 0x25) { return Some(KeyEvent(KeyCode.Left, mods)) }
                if (vkCode == 0x26) { return Some(KeyEvent(KeyCode.Up, mods)) }
                if (vkCode == 0x27) { return Some(KeyEvent(KeyCode.Right, mods)) }
                if (vkCode == 0x28) { return Some(KeyEvent(KeyCode.Down, mods)) }
                if (vkCode == 0x2E) { return Some(KeyEvent(KeyCode.Delete, mods)) }
                if (vkCode == 0x2D) { return Some(KeyEvent(KeyCode.Insert, mods)) }
                // 剩下的是可打印字符：控制字符（< 0x20）与 UTF-16 代理区半字
                // （0xD800..0xDFFF）都不是合法标量值，构造 Rune 会抛异常，直接跳过。
                if (uChar >= 0x20 && (uChar < 0xD800 || uChar > 0xDFFF)) {
                    return Some(KeyEvent(KeyCode.Char(Rune(UInt32(uChar))), mods))
                }
            }
        } finally {
            unsafe {
                LibC.free(recBuf)
                LibC.free(numRead)
            }
        }
        // while(true) 不会落到这里；Cangjie 的类型系统视 while 为 Unit，补一个 None
        None
    }

    public func getTerminalSize(): (Int64, Int64) {
        // sizeof(CONSOLE_SCREEN_BUFFER_INFO) = 22（x64 实测），多留几字节无妨；
        // 关键是 srWindow 的偏移：dwSize(0) dwCursorPosition(4) wAttributes(8)
        // srWindow.Left=10 Top=12 Right=14 Bottom=16。原先从 8 开始读，把 wAttributes
        // 当成 Left、把 Left 当成 Right，算出来恒为负数 → 永远退化成 80x24。
        let buf = unsafe { LibC.malloc<Byte>(count: 24) }
        if (unsafe { GetConsoleScreenBufferInfo(this.stdoutHandle, buf) } == 0) {
            unsafe { LibC.free(buf) }
            return (80, 24)
        }
        let raw = Array<Byte>(24, repeat: 0)
        for (i in 0..24) {
            raw[i] = unsafe { (buf + i).read() }
        }
        unsafe { LibC.free(buf) }
        let (cols, rows) = windowSizeFromScreenBufferInfo(raw)
        if (cols <= 0 || rows <= 0) { (80, 24) } else { (cols, rows) }
    }

    public func isTTY(): Bool {
        // 句柄要自己取：`this.stdinHandle` 只在 enableRawMode() 里赋值，而调用方通常在
        // 开 raw mode **之前**就问 isTTY()，那时它还是空指针 —— GetConsoleMode 必然失败，
        // 真终端里也会被判成非 tty（TUI 因此在 Windows 上永远起不来）。
        let h = unsafe { GetStdHandle(STD_INPUT_HANDLE) }
        let modePtr = unsafe { LibC.malloc<UInt32>(count: 1) }
        let result = unsafe { GetConsoleMode(h, modePtr) }
        unsafe { LibC.free(modePtr) }
        result != 0
    }
}

/**
 * 从 CONSOLE_SCREEN_BUFFER_INFO 的原始字节里取可见窗口大小（列, 行）。
 *
 * 抽成纯函数是为了在 Linux 上也能单测：这些偏移错一位就会让 TUI 永远按 80x24 排版，
 * 而不报任何错（真实的坑：原来从偏移 8 开始读，把 wAttributes 当成 srWindow.Left）。
 */
public func windowSizeFromScreenBufferInfo(b: Array<Byte>): (Int64, Int64) {
    if (b.size < 18) {
        return (0, 0)
    }
    func u16(off: Int64): Int64 {
        Int64(UInt16(b[off])) | (Int64(UInt16(b[off + 1])) << 8)
    }
    let left = u16(10)
    let top = u16(12)
    let right = u16(14)
    let bottom = u16(16)
    (right - left + 1, bottom - top + 1)
}

@When[os == "Windows"]
func rb(ptr: CPointer<Byte>, off: Int64): Byte { unsafe { (ptr + off).read() } }

@When[os == "Windows"]
func parseWinMods(ctrlState: UInt32): KeyModifiers {
    let mods = KeyModifiers()
    if ((ctrlState & SHIFT_PRESSED) != 0) { mods.insert(KeyModifiers.SHIFT) }
    if ((ctrlState & (LEFT_CTRL | RIGHT_CTRL)) != 0) { mods.insert(KeyModifiers.CONTROL) }
    if ((ctrlState & (LEFT_ALT | RIGHT_ALT)) != 0) { mods.insert(KeyModifiers.ALT) }
    mods
}

/// 按键级调试日志：`XISP_REPL_DEBUG=1` 时把 readKey 的每一步打到 stderr。
/// 堆损坏这类崩溃没有任何托管异常，只能靠「最后一条日志」定位。
@When[os == "Windows"]
func keyTrace(msg: String): Unit {
    if (let Some(v) <- getVariable("XISP_REPL_DEBUG")) {
        if (v != "" && v != "0") {
            eprintln("[key] " + msg)
        }
    }
}
