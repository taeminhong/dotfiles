#!/bin/sh

USAGE='git profile [-h|--help] [-l|--list] [--unset] [PROFILE]'

. "$(dirname "$0")/sh-setup.sh"

assert_git_dir () {
    git rev-parse --git-dir >/dev/null || die
}

list_profiles () {
    assert_git_dir
    current=
    email="$(git config user.email)"
    case "$email" in
        "taeminhong@outlook.com")
            current=taemin
            ;;
        "kyle.hong@z-emotion.com")
            current=kyle
            ;;
    esac

    if test -z "$current"
    then
        echo "* (Unknown: '$email')"
    fi
    echo '  taemin
  kyle' | sed 's/^  \('"$current"'\)$/* \1/'
}

set_profile () {
    assert_git_dir
    case "$1" in
        taemin | taeminhong | taemin.hong)
            git config --local user.name "Taemin Hong"
            git config --local user.email "taeminhong@outlook.com"
            ;;
        kyle | kylehong | kyle.hong)
            git config --local user.name "Kyle Hong"
            git config --local user.email "kyle.hong@z-emotion.com"
            ;;
        *)
            die "Unknown profile: $1"
            ;;
    esac
}

unset_profile () {
    assert_git_dir
    git config --local --unset user.name || :
    git config --local --unset user.email || :
}

if test $# -eq 0
then
    list_profiles
else
    case "$1" in
        -h | --help)
            usage
            ;;
        -l | --list)
            list_profiles
            ;;
        --unset)
            unset_profile
            ;;
        -*)
            echo "Unknown option: $1" >&2
            usage >&2
            die
            ;;
        *)
            set_profile "$1"
            ;;
    esac
fi
