#!/bin/sh
# Generate the corpora and run hinsight over all of them at once.
# Sizes and parallelism come from the environment:
#   PACKAGES (4)  LAYERS (6)  WIDTH (6)  JOBS (4)  REPEAT (1)  LIMIT (120)
#   RENDER (empty, or graphical, narratable or json)  ENV (header or cabal)
set -eu
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/.."
work=${WORK:-$(mktemp -d)}
cabal build hinsight-stress:exe:hinsight-stress
exe=$(cabal list-bin hinsight-stress:exe:hinsight-stress)
"$exe" generate --out "$work/single" --packages 1 --layers "${LAYERS:-6}" --width "${WIDTH:-6}"
"$exe" generate --out "$work/multi" --packages "${PACKAGES:-4}" --layers "${LAYERS:-6}" --width "${WIDTH:-6}"
"$exe" outliers --out "$work/outliers"
render=""
if [ -n "${RENDER:-}" ]; then render="--render $RENDER"; fi
# shellcheck disable=SC2086
exec "$exe" run --env "${ENV:-header}" --jobs "${JOBS:-4}" --repeat "${REPEAT:-1}" --limit "${LIMIT:-120}" $render \
  --project stress/corpus/outliers --project "$work/outliers" \
  --project "$work/single/pkg0" --project "$work/multi"
