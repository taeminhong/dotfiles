#!/bin/sh

usage () {
    echo 'usage: shutdown [OPTIONS...] [TIME]

Shut down the system.

Options:
      --help       Show this help
  -P, --poweroff   Power the machine off (the default).
  -r, --reboot     Reboot the machine.
  -c               Cancel a pending shutdown.'
}

action=//s
while test $# -ne 0
do
    case "$1" in
        --help)
            usage
            exit 0
            ;;
        -P|--poweroff)
            action=//s
            ;;
        -r|--reboot)
            action=//r
            ;;
        -c)
            exec shutdown.exe //a
            ;;
        -*)
            usage >&2
            exit 1
            ;;
        *)
            break
            ;;
    esac
    shift
done

time=${1:-+1}
case "$time" in
    now)
        delay=0
        ;;
    +|+0?*|+*[!0-9]*)
        usage >&2
        exit 1
        ;;
    +*)
        delay=$(( ${time#+} * 60 ))
        ;;
    [0-9]*:[0-9]*)
        target=$(date -d "$time" +%s 2>/dev/null) || { usage >&2; exit 1; }
        delay=$(( target - $(date +%s) ))
        if test "$delay" -lt 0
        then
            # tommorow
            delay=$(( delay + 24 * 60 * 60 ))
        fi
        ;;
    *)
        usage >&2
        exit 1
        ;;
esac

exec shutdown.exe "$action" //t "$delay"
