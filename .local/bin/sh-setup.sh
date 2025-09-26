die_with_status () {
    status="$1"
    shift
    [ $# -gt 0 ] && printf >&2 '%s\n' "$*"
    exit "$status"
}

die () {
    die_with_status 1 "$@"
}

usage () {
    echo "usage: $USAGE"
}
