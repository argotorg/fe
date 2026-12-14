#!/usr/bin/env bash
# Run from a generated proof bundle with a checkout of fe-lang/fe-equivm-proofs.
set -euo pipefail

if [[ $# != 1 ]]; then
    echo "Usage: bash verify.sh FE_EQUIVM_PROOFS_CHECKOUT" >&2
    exit 2
fi
bundle=$(cd "$(dirname "$0")" && pwd)
cd "$1"
test "$(git rev-parse HEAD)" = ed94c8c4402f00968a3f98b2110411dd2d1ffd0f
git diff --quiet HEAD --
lake build FeProofs.Lib.Ssz Fe.EVM.Storage Fe.EVM.Calls
lean_bin=$(lake env lean --print-prefix)/bin
deps=$(lake env printenv LEAN_PATH)

# The proof package and fe-spec share the Fe namespace. Lean's kernel checker
# needs their disjoint modules under a single directory when loading imports.
modules=$(mktemp -d)
trap 'rm -rf "$modules"' EXIT
mkdir "$modules/Fe"
IFS=: read -r -a import_dirs <<< "$deps"
for dir in "${import_dirs[@]}"; do
    if [[ -d "$dir/Fe" ]]; then
        cp -rs "$dir/Fe/." "$modules/Fe/"
    fi
done

cd "$bundle"
export LEAN_PATH="$bundle:$modules:$deps" PATH="$lean_bin:$PATH"
lean -o SszExport.olean SszExport.lean
lean -DwarningAsError=true -o ConsumerProof.olean ConsumerProof.lean | tee axioms.log
grep -Fxq "'SszConsumer.amountChunk' depends on axioms: [propext, Classical.choice, Quot.sound]" axioms.log
leanchecker -v FeProofs.Lib.Ssz SszExport ConsumerProof
sha256sum SszExport.lean ConsumerProof.lean inputs.sha256
