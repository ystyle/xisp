#!/usr/bin/env bash
# 在 Linux / WSL 上把 xisp 交叉编译成 Windows 可执行文件。
#
# 为什么必须绕这一圈：Windows 上 `cjpm build` 会给**可执行**产物起名
# `<org>::<module>[.<pkg>].exe`，而 Windows 文件名不允许 ':'，链接阶段直接
# `ld.lld: cannot open output file ...: Invalid argument`（详见 docs/windows-build.md，
# 上游咨询见 Cangjie/UsersForum#3617）。在 Linux 上 `::` 是合法文件名，产物拷过去
# 再重命名即可 —— 这是目前**不改 cjpm** 的唯一原生方案，且产物自包含
# （实测导入表只有系统 DLL：msvcrt / KERNEL32 / SHELL32 / dbghelp / WS2_32）。
#
# 用法：
#   scripts/build-windows-from-linux.sh                 # 只编 CLI → dist/win/xisp.exe
#   scripts/build-windows-from-linux.sh --all           # 整个工作区（含 examples）
#   scripts/build-windows-from-linux.sh --zip v0.9.6    # 额外产出发布用 zip
#   scripts/build-windows-from-linux.sh --stdx-dir DIR  # 复用已有的 Windows 版 stdx
#
# 前置条件：
#   - cjpm / cjc 已就绪（cjvs 或 Zxilly/setup-cangjie 都行）；
#   - Linux SDK 自带 mingw 目标运行时（1.2.x 有 runtime/lib/windows_x86_64_cjnative）；
#   - Windows 版 stdx：脚本会按需下载解包到 ~/.cache/xisp-stdx-win/<版本>/
#     （cjvs 只装本机平台的 stdx，所以交叉编译要单独准备一份）。
set -euo pipefail

STDX_VERSION="${STDX_VERSION:-1.2.1.1}"
STDX_URL="https://atomgit.com/Cangjie/cangjie_stdx/releases/download/v${STDX_VERSION}/cangjie-stdx-windows-x64-${STDX_VERSION}.zip"
TARGET="x86_64-w64-mingw32"
BUILD_ALL=0
ZIP_TAG=""
STDX_DIR_OVERRIDE=""

while [[ $# -gt 0 ]]; do
    case "$1" in
        --all)       BUILD_ALL=1; shift ;;
        --zip)       ZIP_TAG="${2:?--zip 需要 tag，例如 --zip v0.9.6}"; shift 2 ;;
        --stdx-dir)  STDX_DIR_OVERRIDE="${2:?--stdx-dir 需要路径}"; shift 2 ;;
        -h|--help)   sed -n '2,20p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        *)           echo "未知参数：$1（--help 看用法）" >&2; exit 2 ;;
    esac
done

proj="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$proj"

command -v cjpm >/dev/null || { echo "找不到 cjpm：先准备仓颉环境（cjvs env / setup-cangjie）" >&2; exit 1; }

# ---- Windows 版 stdx -------------------------------------------------------
# 交叉编译时 cjpm 仍按 ${CANGJIE_STDX_PATH} 找 stdx，但它必须是**目标平台**的库；
# 直接沿用本机（Linux）的 stdx 会在链接期报一堆 undefined symbol，方向极难猜。
stdx_win=""
if [[ -n "$STDX_DIR_OVERRIDE" ]]; then
    stdx_win="$STDX_DIR_OVERRIDE"
elif [[ -d "${CANGJIE_STDX_PATH:-}/../windows_x86_64_cjnative" ]] || [[ "${CANGJIE_STDX_PATH:-}" == *windows* ]]; then
    stdx_win="$CANGJIE_STDX_PATH"
else
    cache="$HOME/.cache/xisp-stdx-win/$STDX_VERSION"
    stdx_win="$cache/windows_x86_64_cjnative/static/stdx"
    if [[ ! -d "$stdx_win" ]]; then
        echo "[win-build] 下载 Windows 版 stdx $STDX_VERSION …"
        mkdir -p "$cache"
        curl -fsSL --retry 3 -o "$cache/stdx.zip" "$STDX_URL"
        (cd "$cache" && unzip -q -o stdx.zip)
        rm -f "$cache/stdx.zip"
    fi
fi
[[ -d "$stdx_win" ]] || { echo "Windows 版 stdx 路径不可用：$stdx_win" >&2; exit 1; }
export CANGJIE_STDX_PATH="$stdx_win"
echo "[win-build] stdx(win): $CANGJIE_STDX_PATH"

# ---- 构建 ------------------------------------------------------------------
# 先清产物目录：`-m cli` 与 `--all` 共用同一个 target-dir，不清会把上一次的
# 可执行文件也一起重命名进 dist/win（看起来像「怎么多出一堆 exe」）。
bin_dir="target-win/$TARGET/release/bin"
rm -rf "$bin_dir"

# -m cli 只编 CLI 成员（不碰 xisp_net，也就不需要 stdx），产物约 7–8 MB 且自包含。
# --all 才会把 examples / net 等一起编，链接期才真的用到上面的 Windows stdx。
if [[ $BUILD_ALL -eq 1 ]]; then
    echo "[win-build] 交叉编译整个工作区 → $TARGET"
    cjpm build --target "$TARGET" --target-dir target-win -j "${JOBS:-8}"
else
    echo "[win-build] 交叉编译 CLI → $TARGET"
    cjpm build -m cli --target "$TARGET" --target-dir target-win -j "${JOBS:-8}"
fi

[[ -d "$bin_dir" ]] || { echo "没找到产物目录 $bin_dir" >&2; exit 1; }

# ---- 重命名：Windows 文件名不允许 ':' --------------------------------------
# `ystyle::xisp_cli.exe` → `xisp.exe`（分发名）；其余
# `ystyle::<pkg>.<name>.exe` → `<pkg>.<name>@ystyle.exe`（沿用仓库里 `@org` 后缀的约定）
out="dist/win"
rm -rf "$out"
mkdir -p "$out"
shopt -s nullglob
count=0
for f in "$bin_dir"/*.exe; do
    base="$(basename "$f" .exe)"
    case "$base" in
        *"::"*)
            org="${base%%::*}"
            rest="${base#*::}"
            if [[ "$rest" == "xisp_cli" ]]; then
                dst="$out/xisp.exe"
            else
                dst="$out/${rest}@${org}.exe"
            fi
            ;;
        *)  dst="$out/$base.exe" ;;
    esac
    cp "$f" "$dst"
    count=$((count + 1))
done
[[ $count -gt 0 ]] || { echo "产物目录里没有 .exe" >&2; exit 1; }
echo "[win-build] 已产出 $count 个文件 → $out/"

# ---- 自检 ------------------------------------------------------------------
# 这里跑不了 PE 文件（没有 wine），所以做两件能证明「产物可用」的事：
#   1) 确认是 PE32+；
#   2) 确认导入表里没有仓颉运行时 / stdx 的 DLL —— 有的话到用户机器上就是「双击无反应」。
cli="$out/xisp.exe"
if [[ -f "$cli" ]]; then
    file "$cli" | sed 's/^/[win-build] /'
    objdump="$(dirname "$(command -v cjc)")/../third_party/llvm/bin/llvm-objdump"
    if [[ -x "$objdump" ]]; then
        bad="$("$objdump" -p "$cli" | grep -E 'DLL Name.*(libcangjie|libstdx)' || true)"
        if [[ -n "$bad" ]]; then
            echo "[win-build] 警告：产物依赖仓颉/stdx DLL，拷到 Windows 上需要一并提供：" >&2
            echo "$bad" >&2
        else
            echo "[win-build] 自检：自包含（导入表里没有仓颉/stdx DLL）"
        fi
    else
        echo "[win-build] 跳过导入表自检（找不到 llvm-objdump）"
    fi
fi

# ---- 可选：发布用 zip -------------------------------------------------------
if [[ -n "$ZIP_TAG" ]]; then
    zip_path="$out/xisp_${ZIP_TAG}_windows_amd64.zip"
    ( cd "$out" && zip -q -j "$(basename "$zip_path")" xisp.exe )
    echo "[win-build] 已打包：$zip_path"
fi
