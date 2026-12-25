#!/bin/sh
set -eu

usage() {
    echo 'Usage: ./uninstall-broker.sh [--destdir /absolute/staging/directory]'
    echo 'Quit running brokers first. Use sudo only to remove /usr/local/bin/luna-broker.'
    echo 'With --destdir, remove the staged executable without sudo.'
}

destdir=
if [ "$#" = 1 ] && [ "$1" = --help ]; then
    usage
    exit 0
elif [ "$#" = 2 ] && [ "$1" = --destdir ] && [ "${2#/}" != "$2" ]; then
    destdir=$2
elif [ "$#" != 0 ]; then
    usage >&2
    exit 2
fi

if [ "$(id -u)" = 0 ]; then
    echo 'Run the uninstaller as an ordinary user, not as root.' >&2
    exit 1
fi

if [ -z "$destdir" ]; then
    exec sudo /usr/bin/rm -f -- /usr/local/bin/luna-broker
fi

if [ "$destdir/usr/local/bin" -ef /usr/local/bin ]; then
    echo 'The staging path points to the system bin directory.' >&2
    exit 1
fi
exec /usr/bin/rm -f -- "$destdir/usr/local/bin/luna-broker"
