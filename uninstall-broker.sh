#!/bin/sh
set -eu

usage() {
    echo 'Usage: ./uninstall-broker.sh [--destdir /absolute/staging/directory]'
    echo '       ./uninstall-broker.sh --systemd --user LOGIN'
    echo 'Disable and stop each managed instance with --systemd --user before removing shared files.'
    echo 'Quit running foreground brokers first. Keep accounts and configurations.'
    echo 'With --destdir remove staged files without sudo.'
}

if [ "$(id -u)" = 0 ]; then
    echo 'Run the uninstaller as an ordinary user, not as root.' >&2
    exit 1
fi
CDPATH= cd -- "$(dirname -- "$0")"
if [ "$#" = 1 ] && [ "$1" = --help ]; then
    usage
    exit 0
elif [ "$#" = 2 ] && [ "$1" = --destdir ] && [ "${2#/}" != "$2" ]; then
    exec /bin/sh broker/package.sh unstage systemd "$2"
elif [ "$#" = 3 ] && [ "$1" = --systemd ] && [ "$2" = --user ]; then
    set -- disable systemd "$3"
elif [ "$#" = 0 ]; then
    set -- remove foreground ''
else
    usage >&2
    exit 2
fi
exec sudo /usr/bin/env -i PATH=/usr/sbin:/usr/bin:/sbin:/bin LC_ALL=C.UTF-8 \
    /bin/sh broker/package.sh "$@"
