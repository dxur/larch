#!/usr/bin/env sh
# Bootstrap larch from nothing but a C toolchain, curl, tar, xz and sha256sum.
#
#   stage0: fetch the pinned GHC bindist (+ the system libs larch vendors) into
#           larch's own download cache, unpack it in a scratch dir and compile
#           larch with plain `ghc --make` (larch only uses GHC's bundled libs).
#   stage1: the stage0 larch installs the real toolchain (rustup-style, reusing
#           the cache), installs itself into ~/.larch/bin, then rebuilds itself
#           with `larch build --release` and installs that.
#
# Re-running is safe; downloads are cached and verified.
set -eu

GHC_VERSION=9.12.4
GHC_SHA256=cdc60a66f1c89604975c896b3c7577b079b602d8fb093af0f4b2b0912fa47bd1
GHC_TARBALL=ghc-$GHC_VERSION-x86_64-deb12-linux.tar.xz
GHC_URL=https://downloads.haskell.org/~ghc/$GHC_VERSION/$GHC_TARBALL
DEB_POOL=https://deb.debian.org/debian/pool/main
DEBS="g/gmp/libgmp10_6.2.1+dfsg1-1.1_amd64.deb:187aedef2ed763f425c1e523753b9719677633c7eede660401739e9c893482bd
g/gmp/libgmp-dev_6.2.1+dfsg1-1.1_amd64.deb:a12b9dd1bf84dd3357c2aee2cb9c10092ebccff0c879648566ae87d27ba7ecc0
n/ncurses/libtinfo6_6.4-4_amd64.deb:072d908f38f51090ca28ca5afa3b46b2957dc61fe35094c0b851426859a49a51"

LARCH_HOME=${LARCH_HOME:-$HOME/.larch}
DL=$LARCH_HOME/downloads
STAGE0=$LARCH_HOME/tmp/bootstrap-stage0
SRC=$(cd "$(dirname "$0")/cli" && pwd)

say() { printf '\033[1;32m%12s\033[0m %s\n' "$1" "$2" >&2; }
die() { printf '\033[1;31merror\033[0m: %s\n' "$1" >&2; exit 1; }

[ "$(uname -s)-$(uname -m)" = "Linux-x86_64" ] || die "bootstrap currently supports x86_64 Linux only"
for t in curl tar xz sha256sum ar cc; do
  command -v "$t" >/dev/null 2>&1 || die "\`$t\` is required to bootstrap larch"
done

fetch() { # url sha256
  f=$DL/$(basename "$1")
  if [ -f "$f" ] && echo "$2  $f" | sha256sum -c --status; then return; fi
  say Downloading "$(basename "$1")"
  curl -fL --retry 3 --progress-bar -o "$f.part" "$1"
  echo "$2  $f.part" | sha256sum -c --status || { rm -f "$f.part"; die "checksum mismatch for $1"; }
  mv "$f.part" "$f"
}

mkdir -p "$DL"
fetch "$GHC_URL" "$GHC_SHA256"
for d in $DEBS; do fetch "$DEB_POOL/${d%%:*}" "${d##*:}"; done

# --- stage0 -----------------------------------------------------------------
# LARCH_BOOTSTRAP_KEEP=1 keeps stage0 around between runs (for hacking on larch).
KEEP=${LARCH_BOOTSTRAP_KEEP:-}
[ -n "$KEEP" ] || trap 'rm -rf "$STAGE0"' EXIT
GHC_DIR=$STAGE0/ghc/ghc-$GHC_VERSION-x86_64-unknown-linux

if [ -n "$KEEP" ] && [ -x "$GHC_DIR/bin/ghc" ]; then
  say Reusing "stage0 ghc"
else
  rm -rf "$STAGE0"
  mkdir -p "$STAGE0/ghc" "$STAGE0/sysroot" "$STAGE0/sys/lib" "$STAGE0/sys/static"
  say Unpacking "ghc $GHC_VERSION (stage0)"
  tar -xJf "$DL/$GHC_TARBALL" -C "$STAGE0/ghc"
  # Same vendoring `larch toolchain install` does: gmp + tinfo from Debian 12.
  for d in $DEBS; do
    deb=$DL/$(basename "${d%%:*}")
    (cd "$STAGE0" && rm -rf debx && mkdir debx && cd debx && ar x "$deb" && tar -xf data.tar.* -C "$STAGE0/sysroot")
  done
  for dir in "$STAGE0/sysroot/usr/lib/x86_64-linux-gnu" "$STAGE0/sysroot/lib/x86_64-linux-gnu"; do
    cp -L "$dir"/libgmp.so.10* "$dir"/libtinfo.so.6* "$STAGE0/sys/lib/" 2>/dev/null || true
  done
  cp "$STAGE0/sysroot/usr/lib/x86_64-linux-gnu/libgmp.a" "$STAGE0/sys/static/"
  sed -i 's/-fuse-ld=gold //; s/"ld\.gold"/"ld"/' "$GHC_DIR/lib/settings"
fi

export LD_LIBRARY_PATH="$STAGE0/sys/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
say Compiling "larch (stage0)"
"$GHC_DIR/bin/ghc" -B"$GHC_DIR/lib" --make -O1 -j \
  -package-env=- -hide-all-packages -no-user-package-db \
  -package base -package bytestring -package containers -package directory -package filepath \
  -package parsec -package process -package unix \
  -XGHC2024 -i -i"$SRC/src" \
  -outputdir "$STAGE0/build" -o "$STAGE0/larch" \
  -threaded -rtsopts=ignoreAll -L"$STAGE0/sys/static" \
  "$SRC/src/Main.hs"
unset LD_LIBRARY_PATH
[ -n "$KEEP" ] && { say Stopping "after stage0 (LARCH_BOOTSTRAP_KEEP): $STAGE0/larch"; exit 0; }

# stage0 larch is self-contained (gmp linked statically); free the scratch GHC.
mkdir -p "$LARCH_HOME/tmp"
cp "$STAGE0/larch" "$LARCH_HOME/tmp/larch-stage0"
rm -rf "$STAGE0"
trap - EXIT

# --- stage1: larch takes over -------------------------------------------------
L0=$LARCH_HOME/tmp/larch-stage0
"$L0" toolchain install "$GHC_VERSION"
"$L0" self install
rm -f "$L0"

say Rebuilding "larch with larch (stage1)"
(cd "$SRC" && "$LARCH_HOME/bin/larch" build --release)
"$SRC/../target/release/larch" self install   # workspace members share the root target/
say Done "larch $("$LARCH_HOME/bin/larch" --version | cut -d' ' -f2) is ready"
