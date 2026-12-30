#!/bin/sh
# sh install.sh [PREFIX]
# Installs fed under PREFIX (~/.local) and how the desktop opens files with it:
# a desktop entry on Linux, an application in ~/Applications on macOS.
set -eu
cd "$(dirname "$0")"
prefix=${1:-$HOME/.local}
FPM_FFLAGS="${FPM_FFLAGS:-} -O2" fpm install --prefix "$PWD/build/stage"
mkdir -p "$prefix/bin"
# A new file, not an overwrite: running windows keep their program.
cp build/stage/bin/fed "$prefix/bin/fed.new"
mv -f "$prefix/bin/fed.new" "$prefix/bin/fed"
if [ "$(uname -s)" = Darwin ]; then
    app=$HOME/Applications/fortedit.app
    if [ -f "$app/Contents/Info.plist" ]; then rm -r "$app"; fi
    mkdir -p "$HOME/Applications"
    sed "s|@FED@|$prefix/bin/fed|" data/fortedit.applescript > build/fortedit.applescript
    osacompile -o "$app" build/fortedit.applescript
    plutil -replace CFBundleIdentifier -string org.lazy-fortran.fortedit "$app/Contents/Info.plist"
    plutil -replace CFBundleDocumentTypes -json \
        '[{"CFBundleTypeName":"Text","CFBundleTypeRole":"Editor","LSHandlerRank":"Alternate","LSItemContentTypes":["public.plain-text","public.text","net.daringfireball.markdown","public.source-code"]}]' \
        "$app/Contents/Info.plist"
    /System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister -f "$app"
else
    entries=$prefix/share/applications
    mkdir -p "$entries"
    sed "s|^Exec=fed|Exec=$prefix/bin/fed|" data/fortedit.desktop > "$entries/fortedit.desktop"
    update-desktop-database "$entries" || :
fi
