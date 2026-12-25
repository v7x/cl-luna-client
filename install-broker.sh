#!/bin/sh
set -eu

usage() {
    echo 'Usage: ./install-broker.sh [--destdir /absolute/staging/directory]'
    echo '       ./install-broker.sh --user LOGIN --profile NAME HTTPS-ORIGIN USERNAME [--ca FILE] ...'
    echo 'Build as an ordinary user. With --user, provision a new broker for a local login.'
    echo 'Repeat --profile for additional controllers. Never supply passwords or tokens.'
    echo 'Without arguments, install only the binary. With --destdir, stage it without sudo.'
}

die() {
    echo "$1" >&2
    exit 1
}

client=
destdir=
if [ "$#" = 1 ] && [ "$1" = --help ]; then
    usage
    exit 0
elif [ "$#" = 2 ] && [ "$1" = --destdir ] && [ "${2#/}" != "$2" ]; then
    destdir=$2
elif [ "$#" -ge 6 ] && [ "$1" = --user ] && [ "$3" = --profile ]; then
    client=$2
    case $client in
        ''|[!a-zA-Z_]*|*[!a-zA-Z0-9_.-]*) die 'Expected a local login name.' ;;
    esac
    shift 2
elif [ "$#" != 0 ]; then
    usage >&2
    exit 2
fi

if [ "$(id -u)" = 0 ]; then
    echo 'Run the installer as an unprivileged builder, not as root.' >&2
    exit 1
fi

CDPATH= cd -- "$(dirname -- "$0")"
if [ -n "$client" ]; then
    service=luna-$client
    directory=/etc/luna-broker
    config=$directory/$client.json
    socket=/run/$service/broker.sock
    for program in /usr/sbin/useradd /usr/sbin/usermod /usr/sbin/nologin; do
        [ -x "$program" ] || die "Missing $program"
    done
    entry=$(getent -s files passwd "$client") || die 'Expected an existing local login.'
    IFS=: read -r login _ uid _ <<EOF
$entry
EOF
    [ "$login" = "$client" ] && [ "$uid" = "$(id -u "$client")" ] || die 'Ambiguous login.'
    [ "$uid" != 0 ] || die 'Cannot authorize root.'
    # Never grant membership in a pre-existing group or repurpose an account.
    for db in passwd group; do
        if getent "$db" "$service" >/dev/null; then
            die "$service already exists. For binary upgrades omit --user."
        elif [ "$?" != 2 ]; then
            die "Cannot check $db for $service."
        fi
    done
    if [ -e "$directory" ] || [ -L "$directory" ]; then
        [ -d "$directory" ] && [ ! -L "$directory" ] &&
            [ "$(stat -c %u:%a "$directory")" = 0:755 ] ||
            die "Expected a root-owned directory with mode 0755: $directory"
    fi
    if [ -e "$config" ] || [ -L "$config" ]; then
        die "Refusing to overwrite $config"
    fi
    mkdir -p build
    draft=$(mktemp build/broker-config.XXXXXXXX)
    trap 'rm -f -- "$draft"' EXIT
    sbcl --script broker/install.lisp "$draft" "$uid" "$socket" "$@"
fi

make -B build/luna-broker
binary=/usr/local/bin/luna-broker
if [ -n "$destdir" ]; then
    exec /usr/bin/install -D -T -m 0755 build/luna-broker "$destdir$binary"
fi
sudo /usr/bin/install -D -T -m 0755 build/luna-broker "$binary"

if [ -n "$client" ]; then
    if [ ! -d "$directory" ]; then
        sudo /usr/bin/install -d -m 0755 "$directory"
    fi
    sudo /usr/sbin/useradd -r -U -M -s /usr/sbin/nologin "$service"
    # Publish a complete file without replacing a concurrently created config.
    pending=$(sudo /usr/bin/mktemp "$directory/.new.XXXXXXXX")
    trap 'rm -f -- "$draft"; sudo /usr/bin/rm -f -- "$pending"' EXIT
    sudo /usr/bin/install -T -o root -g "$service" -m 0640 "$draft" "$pending"
    sudo /usr/bin/ln -T "$pending" "$config"
    sudo /usr/sbin/usermod -aG "$service" "$client"
    echo "Created $config for $service. Have $client log out and back in."
fi
