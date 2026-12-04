# Windows 使用与构建

## 只使用：下预编译二进制

每次 release 都附 Windows 产物，解压即用、**不需要装仓颉运行时或 OpenSSL**（单文件自包含）：

```text
https://github.com/ystyle/xisp/releases/latest/download/xisp_windows_amd64.zip
```

```powershell
.\xisp.exe examples\tutorial.lisp
.\xisp.exe            # 进 REPL
```

## 从源码构建：用 WSL 交叉编译

Windows 上无法原生 `cjpm build` 整个工作区 —— cjpm 给可执行产物起名
`<org>::<module>[.<pkg>].exe`，而 Windows 文件名不允许 `:`，链接阶段必然
`ld.lld: error: cannot open output file ...: Invalid argument`。上游咨询见
[Cangjie/UsersForum#3617](https://atomgit.com/Cangjie/UsersForum/issues/3617)。

在 WSL（或任何 Linux 机器）里用仓里的脚本即可，它会自动准备 Windows 版 stdx、
交叉编译、并把产物重命名成合法文件名：

```bash
./scripts/build-windows-from-linux.sh              # 只编 CLI → dist/win/xisp.exe
./scripts/build-windows-from-linux.sh --all        # 整个工作区（含 examples）
./scripts/build-windows-from-linux.sh --zip v0.9.6 # 额外产出发布用 zip
```

产物自包含（只依赖系统 DLL），拷到 Windows 即可运行。

## 只想要一个 CLI：`cd cli`

```powershell
cd cli
cjpm build      # → cli\target\release\bin\main.exe
```

限定：依赖来自**中心仓已发布版本**（不是工作树），且只有 CLI 一个产物。

## 把星枢当库用（不受影响）

```toml
[dependencies]
"ystyle::xisp" = "0.9.5"
```

Windows 上完全正常：依赖走 `.cjo` / `.a`（本来就叫 `@org` 后缀，合法文件名），
不经过可执行产物那条命名分支。实测 Windows 上以中心仓依赖构建、运行均正常。

> 更详细的原因、条件矩阵与实验记录见仓库内 [`docs/windows-build.md`](https://github.com/ystyle/xisp/blob/master/docs/windows-build.md)。
