#!/bin/sh
# Makes the package that apps import: build/lib and its entry in build/db. Called by make; GHC and GHC_PKG name the programs.
set -e
cd "$(dirname "$0")/.."
: "${GHC:=ghc}" "${GHC_PKG:=ghc-pkg}"
EXTS="-XGHC2021 -XOverloadedStrings -XLambdaCase -XOverloadedRecordDot -XDerivingStrategies -XDefaultSignatures -XDeriveAnyClass"
WARN="-Wall -Wno-orphans -Wno-name-shadowing -Wno-x-partial -Wno-missing-export-lists -Wno-type-defaults"
mkdir -p build/lib
$GHC -j2 --make -v1 -O1 -ilib -outputdir build/lib -this-unit-id lyn $EXTS $WARN lib/Lyn.hs lib/Lyn/*.hs | grep -v '^\[\|^Loaded' || true
rm -f build/lib/libHSlyn.a
find build/lib -name '*.o' | sort > build/lib/objects
xargs ar rcs build/lib/libHSlyn.a < build/lib/objects
[ -f build/db/package.cache ] || { rm -rf build/db; "$GHC_PKG" init build/db; }
id() { "$GHC_PKG" field "$1" id --simple-output; }
{
  echo "name: lyn"; echo "version: 0.1.0"; echo "id: lyn"; echo "key: lyn"; echo "license: MIT"; echo "exposed: True"
  echo "exposed-modules: $(cd lib && find . -name '*.hs' | sort | sed 's|^\./||; s|\.hs$||; s|/|.|g' | tr '\n' ' ')"
  echo "import-dirs: $PWD/build/lib"; echo "library-dirs: $PWD/build/lib"; echo "hs-libraries: HSlyn"
  echo "depends: $(id base) $(id text) $(id containers) $(id bytestring)"
} > build/lyn.conf
"$GHC_PKG" --package-db build/db --force register --force-files build/lyn.conf >/dev/null 2>&1 || "$GHC_PKG" --package-db build/db update --force build/lyn.conf
"$GHC" --print-libdir > build/ghc-libdir
