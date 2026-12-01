FPM ?= fpm
PREFIX ?= $(HOME)/.local
UNAME := $(shell uname -s)
APP := $(HOME)/Applications/fortedit.app
FLAGS = FPM_FFLAGS="$${FPM_FFLAGS:-} -O2"

.PHONY: all build test install clean

all: build

build:
	$(FLAGS) $(FPM) build

test:
	$(FLAGS) $(FPM) test

# fed, and how the desktop opens files with it: a desktop entry on Linux,
# an application in ~/Applications on macOS for Open With.
install:
	$(FLAGS) $(FPM) install --prefix "$(CURDIR)/build/stage"
	mkdir -p "$(PREFIX)/bin"
	# A new file, not an overwrite: running windows keep their program.
	install -m 755 build/stage/bin/fed "$(PREFIX)/bin/fed.new"
	mv -f "$(PREFIX)/bin/fed.new" "$(PREFIX)/bin/fed"
ifeq ($(UNAME),Darwin)
	if [ -f "$(APP)/Contents/Info.plist" ]; then rm -r "$(APP)"; fi
	mkdir -p "$(HOME)/Applications"
	sed 's|@FED@|$(PREFIX)/bin/fed|' data/fortedit.applescript > build/fortedit.applescript
	osacompile -o "$(APP)" build/fortedit.applescript
	plutil -replace CFBundleIdentifier -string org.lazy-fortran.fortedit \
		"$(APP)/Contents/Info.plist"
	plutil -replace CFBundleDocumentTypes -json \
		'[{"CFBundleTypeName":"Text","CFBundleTypeRole":"Editor","LSHandlerRank":"Alternate","LSItemContentTypes":["public.plain-text","public.text","net.daringfireball.markdown","public.source-code"]}]' \
		"$(APP)/Contents/Info.plist"
	/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister \
		-f "$(APP)"
else
	mkdir -p "$(PREFIX)/share/applications"
	sed 's|^Exec=fed|Exec=$(PREFIX)/bin/fed|' data/fortedit.desktop \
		> "$(PREFIX)/share/applications/fortedit.desktop"
	-update-desktop-database "$(PREFIX)/share/applications"
endif

clean:
	$(FPM) clean --skip
