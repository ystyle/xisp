# 在 Windows 上构建 / 使用星枢

> 结论先行：**Windows 用户想编整个工作区，用 WSL（或任何 Linux 机器）交叉编译**；
> 只想用，直接下[预编译二进制](#a-直接下预编译二进制推荐给使用者)；
> **把 `ystyle::xisp` 当库依赖的项目不受影响**（见[最后一节](#库用户不受影响)）。

## 为什么不建议在 Windows 上直接 `cjpm build`

带 `organization` 的模块（本仓所有成员都是：`organization = "ystyle"`）里，
**可执行产物**的名字是 `<org>::<module>[.<pkg>].exe`；而 Windows 文件名不允许 `:`，
链接阶段必然失败：

```text
ld.lld: error: cannot open output file D:\...\target\release\bin\ystyle::xisp_cli.exe: Invalid argument
```

同一次构建里，`.cjo` / `.a` / 目录名却是 `@组织名` **后缀**（`xisp_cli@ystyle.cjo`），
跟《cjpm 手册》§organization 的规则一致 —— 只有 `.exe` 这一条用了 `::` 前缀。
按 cjpm 1.2.1 的实现，可执行产物的文件名是：

```cangjie
// src/implement/build_parallel.cj
let filename = if (outputType == Exe && exe.size <= 1 && !COMMON_INFO.inWorkspace) {
    buildConfig.exeName          // "main" → main.exe
} else { fullName }              // ystyle::xisp_cli / ystyle::xisp_examples.xxx
```

也就是说，**只有在「不处于 workspace 且该模块只有一个可执行包」时**才会得到合法文件名。
实测条件矩阵（Windows 10 + 官方 cjpm 1.2.1）：

| 条件 | 产物名 | 结果 |
|---|---|---|
| workspace 根编译，模块单可执行包（`cli`） | `ystyle::xisp_cli.exe` | ❌ |
| 脱离 workspace 编译，模块单可执行包 | `main.exe` | ✅ |
| 脱离 workspace 编译，模块多可执行包（`xisp_examples`，11 个） | `ystyle::xisp_examples.xxx.exe` | ❌ |

已作为咨询提交上游：[Cangjie/UsersForum#3617](https://atomgit.com/Cangjie/UsersForum/issues/3617)
（附最小复现与验证过的 20 行补丁）。修复落地前，按下面的路径来。

---

## A. 直接下预编译二进制（推荐给使用者）

每个 release 都附三平台产物，Windows 那份是交叉编译后重命名好的单文件、**自包含**
（导入表里只有系统 DLL，不需要装仓颉运行时或 OpenSSL）：

```text
https://github.com/ystyle/xisp/releases/latest/download/xisp_windows_amd64.zip
```

解压得到 `xisp.exe`，直接跑：

```powershell
.\xisp.exe examples\tutorial.lisp
.\xisp.exe                      # 进 REPL
```

## B. WSL / Linux 交叉编译（推荐给开发者）

Windows 上没法原生编，但 Linux 上 `::` 是合法文件名，所以「在 Linux 侧编出 Windows 产物、
拷贝过去时改名」这条路是通的。仓里已封装好：

```bash
# WSL 里（需 cjpm/cjc 1.2.x；cjvs 或 setup-cangjie 都行）
./scripts/build-windows-from-linux.sh              # 只编 CLI → dist/win/xisp.exe
./scripts/build-windows-from-linux.sh --all        # 整个工作区（含 examples）
./scripts/build-windows-from-linux.sh --zip v0.9.6 # 额外产出发布用 zip
```

脚本做了三件容易踩的事：

1. **自己准备 Windows 版 stdx**：交叉编译时 `${CANGJIE_STDX_PATH}` 必须指向**目标平台**的库，
   cjvs 在本机只装了 Linux 版；脚本会按需下载解包到 `~/.cache/xisp-stdx-win/<版本>/`
   （`--stdx-dir` 可复用现成的）。
2. **重命名产物**：`ystyle::xisp_cli.exe` → `xisp.exe`，其余 `ystyle::<pkg>.<name>.exe`
   → `<pkg>.<name>@ystyle.exe`（沿用仓库里 `@org` 后缀的约定）。
3. **自检**：确认是 PE32+、且导入表里没有 `libcangjie-*` / `libstdx.*` DLL —— 有的话到用户
   机器上就是「双击没反应」。

实测：交叉产物在 Windows 10 上跑 `(println "selftest-ok")` 输出正常，且只依赖
`msvcrt / KERNEL32 / SHELL32 / dbghelp / WS2_32`。

> 交叉编译需要 Linux SDK 自带 mingw 目标运行时（1.2.x 的
> `runtime/lib/windows_x86_64_cjnative`）；本仓 CI 就是这么出 Windows 产物的。

## C. Windows 原生 + 打过补丁的 cjpm（实验性质，不推荐普通用户）

如果确实要在 Windows 上原生开发，需要让 cjpm 在 Windows 上把可执行产物名换成
`<module>@<org>`。补丁本身很小（`exeOutputName()` + 两处调用，约 20 行）：

```cangjie
public func exeOutputName(fullName: String): String {
    let target = if (crossCompileTarget.isEmpty()) { targetConfigName } else { crossCompileTarget }
    if (builtOnWindowsFilesystem() || target.contains("windows") || target.contains("w64") ||
        target.contains("mingw")) {
        return swapOrgName(fullName)   // ystyle::xisp_cli → xisp_cli@ystyle
    }
    return fullName
}
```

代价：要自己从 cangjie_tools 源码编 cjpm（Windows 上还缺 fswatcher 原生库，得把对应
`foreign func` 换成空实现），**升级 SDK 后要重打**。等 #3617 修好后这条路就不必要了。

## D. 只想要一个能跑的 CLI：`cd cli && cjpm build`

```powershell
cd cli
cjpm build      # → cli\target\release\bin\main.exe
```

两条必须知道的限定：

- 依赖从**中心仓**解析，编的是**已发布版本**（不是当前工作树）—— 改代码后这样编验证不到；
- 只有 CLI 一个产物，`examples` / `tests` 都不在其中。

所以它适合「我只是想有个能跑的星枢」，不适合开发。

---

## 库用户不受影响

上面这些限制**只影响「本仓自己产出可执行文件」**。把 `ystyle::xisp` 当依赖的项目：

```toml
[dependencies]
"ystyle::xisp" = "0.9.5"
```

在 Windows 上完全正常，因为：

- 依赖解析走 `.cjo` / `.a`，它们的命名本来就是 `@org` 后缀（合法文件名），从来不经过 exe 那条分支；
- 实测：在 Windows 上 `cd cli && cjpm build`（依赖全部来自中心仓的已发布包）构建成功并产出
  可运行的 `main.exe`；
- 实测：`atelier`（另一个仓）在 Windows 上以 `ystyle::xisp` 为依赖构建、运行正常。

## 相关

- 上游咨询：[Cangjie/UsersForum#3617](https://atomgit.com/Cangjie/UsersForum/issues/3617)
- 交叉编译脚本：[`scripts/build-windows-from-linux.sh`](../scripts/build-windows-from-linux.sh)
- CI 产物：`.github/workflows/release.yml` 的 `build-windows` job
