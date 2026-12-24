#!/bin/sh
set -eu

usage() {
    echo 'Usage: ./install-broker.sh [--destdir /absolute/staging/directory]'
    echo 'Build as an ordinary user. Use sudo only to install /usr/local/bin/luna-broker.'
    echo 'With --destdir, stage the same layout without sudo.'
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
    echo 'Run the installer as an unprivileged builder, not as root.' >&2
    exit 1
fi

CDPATH= cd -- "$(dirname -- "$0")"
make -B build/luna-broker

# Only the final copy to the system prefix needs privileges.
set -- /usr/bin/install -D -T -m 0755 build/luna-broker "$destdir/usr/local/bin/luna-broker"
if [ -z "$destdir" ]; then
    exec sudo "$@"
fi
exec "$@"
