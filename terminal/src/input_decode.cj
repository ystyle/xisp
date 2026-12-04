package ystyle::xisp_terminal

import std.collection.ArrayList
import std.env.*

/**
 * 把 stdin 读到的一行「还原成合法字符串」。
 *
 * 背景：`ConsoleReader.readln()` 是按 UTF-8 **unchecked** 解码的（文档也这么写），
 * 而 Windows 控制台 / 管道给出的是**系统代码页**字节（简体中文机器是 GBK/936）。
 * 于是拿到的 String 里含非法标量值，后续任何 `toRuneArray()` 都会抛
 * `IllegalArgumentException: Invalid unicode scalar value.` ——
 * 现象就是「在 Windows 的 REPL 里敲中文，程序直接退出」。
 *
 * 处理顺序：
 *   1. 严格 UTF-8 解一次：合法就原样返回（Linux/macOS 与纯 ASCII 输入零成本）；
 *   2. 不合法时按平台还原：Windows 走系统代码页（CP_ACP）→ UTF-16 → UTF-8；
 *      其它平台把非 ASCII 字节替换成 `?`，保证结果合法、REPL 不崩。
 */
public func normalizeStdinLine(raw: String): String {
    decodeStdinBytes(raw.toArray())
}

/**
 * 读一行标准输入，返回**已经解码好**的字符串。
 *
 * 为什么不用 `getStdIn().readln()`：它在 Windows 上遇到非 UTF-8 字节（中文机器是 GBK）
 * 会直接在 `ConsoleReader.readUntil` 里抛
 * `IllegalArgumentException: Invalid unicode scalar value.` —— 文档写的是「不会抛异常」，
 * 但 1.2.0 的实现不是。REPL 一旦用 readln()，Windows 上敲中文就整个退出。
 *
 * 这里改成按字节读（`ConsoleReader.read(Array<Byte>)` 不做解码，安全），
 * 读到换行为止，再按 [decodeStdinBytes] 的规则解码；EOF 且无内容时返回 `None`。
 */
public func readLineStdin(): Option<String> {
    let stdin = getStdIn()
    let one = Array<Byte>(1, repeat: 0)
    let acc = ArrayList<UInt8>()
    var eof = false
    while (true) {
        let n = stdin.read(one)
        if (n <= 0) {
            eof = true
            break
        }
        let b = one[0]
        if (b == 0x0A) {
            break
        }
        if (b != 0x0D) {
            acc.add(b)
        }
    }
    if (eof && acc.isEmpty()) {
        return None
    }
    let bytes = Array<UInt8>(Int64(acc.size), repeat: 0)
    var i = 0
    for (b in acc) {
        bytes[i] = b
        i++
    }
    Some(decodeStdinBytes(bytes))
}

/** 原始字节 → 字符串：先严格 UTF-8，失败再按平台兜底（Windows 走系统代码页）。 */
public func decodeStdinBytes(bytes: Array<UInt8>): String {
    if (bytes.isEmpty()) {
        return ""
    }
    try {
        return String.fromUtf8(bytes)
    } catch (_) { }
    decodeNonUtf8(bytes)
}

/** 非 UTF-8 字节 → 合法字符串。失败路径只能保证「不抛异常」，不保证字符正确。 */
@When[os != "Windows"]
func decodeNonUtf8(bytes: Array<UInt8>): String {
    // 终端在 Linux/macOS 基本都是 UTF-8，走到这里说明输入本身坏了；
    // 用 '?' 替代非 ASCII 字节，至少让 REPL 继续可用而不是整体退出。
    let sb = StringBuilder()
    for (b in bytes) {
        if (b < 0x80) {
            sb.append(String(Rune(UInt32(b))))
        } else {
            sb.append("?")
        }
    }
    sb.toString()
}

@When[os == "Windows"]
@C
foreign func MultiByteToWideChar(codePage: UInt32, dwFlags: UInt32, lpMultiByteStr: CPointer<UInt8>,
    cbMultiByte: Int32, lpWideCharStr: CPointer<UInt16>, cchWideChar: Int32): Int32

@When[os == "Windows"]
@C
foreign func WideCharToMultiByte(codePage: UInt32, dwFlags: UInt32, lpWideCharStr: CPointer<UInt16>,
    cchWideChar: Int32, lpMultiByteStr: CPointer<UInt8>, cbMultiByte: Int32,
    lpDefaultChar: CPointer<UInt8>, lpUsedDefaultChar: CPointer<UInt8>): Int32

@When[os == "Windows"]
const WIN_CP_ACP: UInt32 = 0

@When[os == "Windows"]
const WIN_CP_UTF8: UInt32 = 65001

@When[os == "Windows"]
func decodeNonUtf8(bytes: Array<UInt8>): String {
    let n = bytes.size
    let src = unsafe { LibC.malloc<UInt8>(count: n) }
    if (src.isNull()) {
        return asciiLossy(bytes)
    }
    for (i in 0..n) {
        unsafe { (src + i).write(bytes[i]) }
    }
    // 第一步：系统代码页（GBK 等）→ UTF-16。先问长度再分配。
    let wlen = unsafe {
        MultiByteToWideChar(WIN_CP_ACP, 0, src, Int32(n), CPointer<UInt16>(), 0)
    }
    if (wlen <= 0) {
        unsafe { LibC.free(src) }
        return asciiLossy(bytes)
    }
    let wide = unsafe { LibC.malloc<UInt16>(count: Int64(wlen)) }
    if (wide.isNull()) {
        unsafe { LibC.free(src) }
        return asciiLossy(bytes)
    }
    unsafe { MultiByteToWideChar(WIN_CP_ACP, 0, src, Int32(n), wide, wlen) }
    // 第二步：UTF-16 → UTF-8
    let ulen = unsafe {
        WideCharToMultiByte(WIN_CP_UTF8, 0, wide, wlen, CPointer<UInt8>(), 0,
            CPointer<UInt8>(), CPointer<UInt8>())
    }
    if (ulen <= 0) {
        unsafe {
            LibC.free(src)
            LibC.free(wide)
        }
        return asciiLossy(bytes)
    }
    let dst = unsafe { LibC.malloc<UInt8>(count: Int64(ulen)) }
    if (dst.isNull()) {
        unsafe {
            LibC.free(src)
            LibC.free(wide)
        }
        return asciiLossy(bytes)
    }
    unsafe {
        WideCharToMultiByte(WIN_CP_UTF8, 0, wide, wlen, dst, ulen, CPointer<UInt8>(), CPointer<UInt8>())
    }
    let out = Array<UInt8>(Int64(ulen), repeat: 0)
    for (i in 0..Int64(ulen)) {
        out[i] = unsafe { (dst + i).read() }
    }
    unsafe {
        LibC.free(src)
        LibC.free(wide)
        LibC.free(dst)
    }
    try {
        String.fromUtf8(out)
    } catch (_) {
        asciiLossy(bytes)
    }
}

/** 最终兜底：只保留 ASCII，其余替换成 '?'。保证返回值一定能 `toRuneArray()`。 */
func asciiLossy(bytes: Array<UInt8>): String {
    let sb = StringBuilder()
    for (b in bytes) {
        if (b < 0x80) {
            sb.append(String(Rune(UInt32(b))))
        } else {
            sb.append("?")
        }
    }
    sb.toString()
}
