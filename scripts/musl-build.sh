#!/bin/sh
# Builds the real demos on a musl system with the recipe that decisions.md,
# item 23, found on a test program, and checks what it said it would:
#
#   sh scripts/musl-build.sh 2>&1 | tee musl-build.out
#
# Runs in an Alpine Linux container (Docker, or Podman with DOCKER=podman) with
# the pinned GHC from the first line of scripts/ghc-versions. The recipe: link
# GMP's archive instead of the shared library (the shared library's link name is
# moved aside for the build) and export the executable's symbols
# (-optl-Wl,--export-dynamic) so that the linker inside GHC finds GMP's
# functions when a Template Haskell splice needs them.
#
# It checks, for each demo: that it builds, that ldd lists no libgmp, that it
# analyses a file, and for hinsight-demo that it runs a splice and makes Core.
# It prints the size of each binary. The exit status is 0 only if every check
# passed. It changes nothing in the repository or on the host.
set -u

if [ -f /etc/alpine-release ]; then
  VERSION=$(head -n 1 scripts/ghc-versions)
  apk add --no-cache bash curl gcc g++ make musl-dev gmp-dev ncurses-dev \
    ncurses-static libffi-dev zlib-dev xz perl git coreutils binutils >/dev/null || exit 2
  export BOOTSTRAP_HASKELL_NONINTERACTIVE=1
  export BOOTSTRAP_HASKELL_MINIMAL=1
  curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh >/dev/null 2>&1
  PATH="$HOME/.ghcup/bin:$PATH"
  export PATH
  command -v ghcup >/dev/null 2>&1 || { echo "ghcup did not install"; exit 2; }
  ghcup install ghc "$VERSION" --set || { echo "ghcup could not install ghc $VERSION on this system"; exit 2; }
  ghcup install cabal --set || { echo "ghcup could not install cabal"; exit 2; }
  echo "platform: $(ldd --version 2>&1 | head -n 1)"
  echo "ghc: $(ghc --numeric-version)"

  WORK=$(mktemp -d)
  cp -R /src/. "$WORK/"
  cd "$WORK" || exit 2
  GMPSO=$(find /usr/lib /usr/lib64 -name libgmp.so 2>/dev/null | head -n 1)
  [ -n "$GMPSO" ] && [ -f /usr/lib/libgmp.a ] || { echo "no libgmp.so or libgmp.a here; the recipe cannot be tried"; exit 2; }
  mv "$GMPSO" "$GMPSO.hidden"

  cabal update >/dev/null 2>&1
  status=0
  if cabal build exe:hinsight-demo exe:hinsight-tadka-demo \
       --disable-tests --disable-benchmarks \
       --ghc-options=-optl-Wl,--export-dynamic >build.txt 2>&1; then
    echo "builds: yes"
  else
    echo "builds: NO"
    tail -n 25 build.txt
    exit 1
  fi
  mv "$GMPSO.hidden" "$GMPSO"

  LIBDIR=$(ghc --print-libdir)
  export HINSIGHT_GHC_LIBDIR="$LIBDIR"
  check() {
    if [ "$1" = ok ]; then echo "  ok: $2"; else echo "  FAILED: $2"; status=1; fi
  }
  for exe in hinsight-demo hinsight-tadka-demo; do
    bin=$(cabal list-bin "exe:$exe" --disable-tests --disable-benchmarks)
    echo
    echo "=== $exe"
    echo "size: $(wc -c <"$bin") bytes"
    if ldd "$bin" 2>&1 | grep -q libgmp; then check bad "needs no libgmp at run time"; else check ok "needs no libgmp at run time"; fi
    ldd "$bin" 2>&1 | sed 's/^/    /'
    if "$bin" test/fixtures/splices/Use.hs >"run-$exe.txt" 2>&1; then check ok "analyses a file"; else check bad "analyses a file"; tail -n 8 "run-$exe.txt"; fi
  done
  bin=$(cabal list-bin exe:hinsight-demo --disable-tests --disable-benchmarks)
  echo
  echo "=== hinsight-demo, deeper passes"
  if "$bin" --splices test/fixtures/splices/Use.hs >splices.txt 2>&1 && grep -q . splices.txt; then check ok "runs Template Haskell splices"; else check bad "runs Template Haskell splices"; tail -n 8 splices.txt; fi
  if "$bin" --core test/fixtures/splices/Lib.hs >core.txt 2>&1 && grep -q . core.txt; then check ok "makes Core"; else check bad "makes Core"; tail -n 8 core.txt; fi
  echo
  if [ "$status" = 0 ]; then echo "result: every check passed"; else echo "result: some check failed"; fi
  exit "$status"
fi

RUNNER=${DOCKER:-docker}
command -v "$RUNNER" >/dev/null 2>&1 || { echo "needs $RUNNER (set DOCKER=podman to use Podman)"; exit 2; }
[ -f scripts/musl-build.sh ] || { echo "run this from the repository root"; exit 2; }
exec "$RUNNER" run --rm -v "$PWD:/src:ro" -w /src alpine:3.20 sh scripts/musl-build.sh
