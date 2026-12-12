#!/usr/bin/env bash
export REGION=sample
alias again='echo hello'
function build {
    cat <<'END'
phantom() { echo fake; }
END
}
_internal() { :; }
main() {
    build "$@"
}
main "$@"
isolated() (
    cd /tmp || exit 1
)
source ./lib.sh
