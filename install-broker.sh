#!/bin/sh
set -eu

usage() {
    echo 'Usage: ./install-broker.sh [--systemd] [--destdir /absolute/staging/directory]'
    echo '       ./install-broker.sh [--systemd] --user LOGIN --profile NAME HTTPS-ORIGIN USERNAME [--ca FILE] ...'
    echo '       ./install-broker.sh [--systemd] --adopt LOGIN'
    echo 'Build both executables as an ordinary user. Stage without sudo using --destdir.'
    echo 'With --user provision a new broker. Repeat --profile for additional controllers.'
    echo 'Never supply passwords or tokens. For an existing stopped broker use --adopt.'
    echo 'With --systemd install the template and activate only a specified login.'
}

die() {
    echo "$1" >&2
    exit 1
}

mode=foreground
action=install
client= uid= draft= destdir=
if [ "${1-}" = --systemd ]; then
    mode=systemd
    shift
fi
if [ "$#" = 1 ] && [ "$1" = --help ]; then
    usage
    exit 0
elif [ "$#" = 2 ] && [ "$1" = --destdir ] && [ "${2#/}" != "$2" ]; then
    destdir=$2
elif [ "$#" = 2 ] && [ "$1" = --adopt ]; then
    action=adopt
    client=$2
elif [ "$#" -ge 6 ] && [ "$1" = --user ] && [ "$3" = --profile ]; then
    action=create
    client=$2
    shift 2
elif [ "$#" != 0 ]; then
    usage >&2
    exit 2
fi

[ "$(id -u)" != 0 ] || die 'Run the installer as an unprivileged builder, not as root.'
CDPATH= cd -- "$(dirname -- "$0")"
if [ "$action" != install ]; then
    case $client in
        ''|[!abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_]*|*[!abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_.-]*) die 'Expected a local login name.' ;;
    esac
    [ "${#client}" -le 26 ] || die 'Login too long for a broker account.'
    uid=$(id -u "$client") || die 'Unknown login.'
    [ "$uid" != 0 ] || die 'Cannot authorize root.'
fi
if [ "$action" = create ]; then
    mkdir -p build
    draft=$(mktemp build/broker-config.XXXXXXXX)
    trap 'rm -f -- "$draft"' EXIT
    sbcl --script broker/install.lisp "$draft" "$uid" "/run/luna-$client/broker.sock" "$@"
fi

make build/luna-broker build/luna-brokerctl
if [ -n "$destdir" ]; then
    exec /bin/sh broker/package.sh stage "$mode" "$destdir"
fi
sudo /usr/bin/env -i PATH=/usr/sbin:/usr/bin:/sbin:/bin LC_ALL=C.UTF-8 \
    /bin/sh broker/package.sh "$action" "$mode" "$client" "$uid" "$draft"
