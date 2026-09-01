#!/bin/sh
# CI entry point. Gates the sam-regex property battery and the sam-structural
# differential against ssam. Both stages are headless, and both skip their
# differential loudly -- printing "ssam NOT FOUND -- differential SKIPPED" and
# still returning t -- when ssam is not on the path, so neither PASS line by
# itself proves that stage's differential ran; the probe also cannot tell a
# broken ssam from an absent one. Each stage's "0 divergences" line is the
# only evidence it did.
set -u

cd "$(dirname "$0")/.." || exit 1

stage() {
    name=$1; shift
    echo "== $name =="
    sbcl --non-interactive "$@"
    status=$?
    if [ "$status" -ne 0 ]; then
        echo "FAIL $name (exit $status)"
        exit 1
    fi
    echo "PASS $name"
}

stage sam-regex \
    --eval '(ql:quickload "cl-sregex/checks" :silent t)' \
    --eval '(assert (eq t (cl-sregex:run-sam-regex-checks)))'

stage sam-structural \
    --eval '(ql:quickload "cl-sregex/checks" :silent t)' \
    --eval '(assert (eq t (cl-sregex:run-sam-structural-checks)))'
