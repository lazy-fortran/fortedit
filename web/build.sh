#!/bin/sh
# fortedit for the browser with LFortran and emscripten, through FortUI's web
# build. Needs FORTUI_PATH (a FortUI checkout at the revision in fpm.toml),
# lfortran with its wasm runtime, and EMCC or EMSDK_PATH.
#   web/build.sh [OUTDIR]
set -eu
root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
ui=${FORTUI_PATH:?set FORTUI_PATH to the FortUI checkout pinned in fpm.toml}
out=${1:-$root/build/web}
mkdir -p "$out"
export FORTUI_WEB_SOURCES="$root/web/fortedit_sys_web.f90 $root/src/fortedit_buffer.f90 \
$root/src/fortedit_markdown.f90 $root/src/fortedit_fortran.f90 $root/src/fortedit_latex.f90 $root/web/fortedit_format_web.f90 $root/src/fortedit_doc.f90 $root/src/fortedit_view.f90 \
$root/src/fortedit_context.f90 $root/src/fortedit_complete.f90 $root/src/fortedit_app.f90"
"$ui/web/build.sh" "$root/web/main.f90" "$out"
rm -rf "$out/obj"
