#!/bin/sh
# Internal entry point for the two scripts in the trusted release directory.
set -eu
umask 022
export LC_COLLATE=C
action=$1 client=$2
broker=/usr/local/bin/luna-broker
ctl=${broker}ctl
template=/etc/systemd/system/luna-broker@.service
base=/etc/luna-broker
markers=$base/systemd
receipts=$base/package
locks=$base/locks
enrolled=$base/enrolled

die() { echo "$1" >&2; exit 1; }
exists() { [ -e "$1" ] || [ -L "$1" ]; }

# Staging has no manager, inventory, receipts or privileged operations.
if [ "$action" = stage ] || [ "$action" = unstage ]; then
    [ "$(id -u)" != 0 ] || die 'Stage as an ordinary user.'
    dest=$(realpath -m -- "$client")
    [ -n "$dest" ] && [ "$dest" != / ] || die 'Choose a separate staging directory.'
    for file in "$broker" "$ctl" "$template"; do
        [ "$(realpath -m -- "$dest$file")" = "$dest$file" ] || die 'Unsafe staging path.'
        if [ "$dest${file%/*}" -ef "${file%/*}" ]; then die 'Staging points to a system directory.'; fi
    done
    if [ "$action" = unstage ]; then
        exec rm -f -- "$dest$broker" "$dest$ctl" "$dest$template"
    fi
    install -DT -m 0755 build/luna-broker "$dest$broker"
    install -DT -m 0755 build/luna-brokerctl "$dest$ctl"
    install -DT -m 0644 broker/luna-broker@.service "$dest$template"
    exit 0
fi

[ "$(id -u)" = 0 ] || die 'Use the installer or uninstaller.'
command -v systemctl >/dev/null || die 'Need systemctl.'
systemctl show --property=Version >/dev/null
case $action in
    install|remove) ;;
    create|adopt|disable)
        case $client in
            ''|[!a-zA-Z_]*|*[!a-zA-Z0-9_.-]*) die 'Invalid login.' ;;
        esac
        [ "${#client}" -le 26 ] || die 'Login too long.'
        service=luna-$client
        config=$base/$client.json
        unit=luna-broker@$client.service
        marker=$markers/$client
        reservation=$enrolled/$client
        lock=$locks/$client
        ;;
    *) die 'Invalid package operation.' ;;
esac

# Walk in parent-first order. Never follow links or change an existing directory.
directory() {
    if ! exists "$1"; then mkdir -m "$2" "$1"; fi
    [ -d "$1" ] && [ ! -L "$1" ] && [ "$(stat -c %u:%g:%a "$1")" = "0:0:$2" ] ||
        die "Expected root:root directory mode $2: $1"
}
regular() {
    [ -f "$1" ] && [ ! -L "$1" ] && [ "$(stat -c %u:%g:%a:%h "$1")" = "0:0:$2:1" ] ||
        die "Unexpected ownership, links or permissions: $1"
}
# Only replace or delete exact artifacts from an earlier installation.
check_artifact() {
    receipt=$receipts/${1##*/}
    if exists "$1"; then
        regular "$1" "$2"
        regular "$receipt" 600
        digest=$(sha256sum "$1")
        printf '%s\n' "$digest" | cmp -s - "$receipt" || die "Refusing to change modified file: $1"
    elif exists "$receipt"; then
        regular "$receipt" 600
    fi
}

# Stage beside each destination for atomic rename across separate /usr and /etc
# filesystems. The private journal commits the whole set before the first rename.
# Its records are sha256sum output in fixed order, never commands or destinations.
pending=$receipts/pending
stage_file() {
    staged=$(mktemp "$2.new.XXXXXXXX")
    prepared="$prepared $staged"
    install -T -o root -g root -m "$3" "$1" "$staged"
    sha256sum "$staged" >>"$manifest"
    sync -f "$staged"
}

publish() {
    read -r expected source || die 'Incomplete broker transaction.'
    suffix=${source#"$1.new."}
    case $suffix in *[!a-zA-Z0-9]*) die 'Invalid transaction path.' ;; esac
    [ "${#suffix}" = 8 ] && [ "$source" = "$1.new.$suffix" ] || die 'Invalid transaction path.'
    receipt=$receipts/${1##*/}
    if exists "$source"; then
        # Recovery must not overwrite a subsequently modified installation.
        if [ "$recovering" = yes ]; then check_artifact "$1" "$2"; fi
        regular "$source" "$2"
        actual=$(sha256sum "$source")
        [ "${actual%% *}" = "$expected" ] || die "Modified staged artifact: $source"
        mv -fT "$source" "$1"
    else
        # Interrupted after the artifact rename, possibly before its receipt.
        regular "$1" "$2"
        actual=$(sha256sum "$1")
        [ "${actual%% *}" = "$expected" ] || die "Incomplete or modified artifact: $1"
        if exists "$receipt"; then regular "$receipt" 600; fi
    fi
    sync -f "$1"
    tmp=$(mktemp "$receipts/.receipt.XXXXXXXX")
    printf '%s  %s\n' "$expected" "$1" >"$tmp"
    mv -fT "$tmp" "$receipt"
    tmp=
}

finish_publication() {
    regular "$pending" 600
    {
        read -r publication || die 'Missing broker transaction type.'
        case $publication in
            systemd) for dir in /etc/systemd /etc/systemd/system; do directory "$dir" 755; done ;;
            foreground) ;; # Finish a two-file transaction from an older installation.
            *) die 'Unknown broker transaction type.' ;;
        esac
        publish "$broker" 755
        publish "$ctl" 755
        if [ "$publication" = systemd ]; then
            publish "$template" 644
            systemctl daemon-reload
        fi
    } <"$pending"
    sync -f "$receipts"
    rm "$pending"
    sync -f "$receipts"
}

# No concurrent package transactions, including operations on other logins.
directory /etc 755
directory "$base" 755
directory "$locks" 755
directory "$enrolled" 755
directory "$receipts" 700
exec 9<"$receipts"
flock -n 9 || die 'Another broker package operation is in progress.'
for dir in /usr /usr/local /usr/local/bin; do directory "$dir" 755; done
if exists "$pending"; then
    echo 'Finishing interrupted broker publication.' >&2
    recovering=yes
    finish_publication
fi
check_artifact "$broker" 755
check_artifact "$ctl" 755
for dir in /etc/systemd /etc/systemd/system "$markers"; do directory "$dir" 755; done
check_artifact "$template" 644
if [ "$action" = create ] || [ "$action" = adopt ]; then
    for cmd in /usr/bin/curl pgrep timeout; do
        command -v "$cmd" >/dev/null || die "Missing $cmd"
    done
fi

if [ "$action" = remove ]; then
    for inventory in "$markers" "$enrolled"; do
        if exists "$inventory"; then
            directory "$inventory" 755
            for entry in "$inventory"/* "$inventory"/.[!.]* "$inventory"/..?*; do
                if exists "$entry"; then die 'Disable all managed logins before uninstalling.'; fi
            done
        fi
    done
    # list-unit-files can report only the template, not its enabled instances.
    for dir in /etc/systemd/system /run/systemd/system; do
        for link in "$dir"/*.wants/luna-broker@*.service "$dir"/*.requires/luna-broker@*.service; do
            if exists "$link"; then die 'Remove broker enablement before uninstalling.'; fi
        done
    done
    # A pattern with no matches makes list-unit-files exit 1 on systemd 259.
    # Check the full listing locally so manager errors still abort removal.
    files=$(systemctl list-unit-files --no-legend --full)
    while read -r name state rest; do
        case $name:$state in
            luna-broker@*.service:enabled|luna-broker@*.service:enabled-runtime)
                die 'Broker instances are enabled.' ;;
        esac
    done <<EOF
$files
EOF
    live=$(systemctl list-units --no-legend --state=active,activating,deactivating,reloading 'luna-broker@*.service')
    [ -z "$live" ] || die 'Broker instances are running.'
    rm -f "$template" "$receipts/${template##*/}"
    systemctl daemon-reload
    rm -f "$broker" "$ctl" "$receipts/luna-broker" "$receipts/luna-brokerctl"
    exit 0
fi

broker_role() {
    exists "$base/$1.json" || exists "$enrolled/$1" || exists "$markers/$1" || exists "$locks/$1"
}
if [ "$action" = create ] || [ "$action" = adopt ]; then
    entry=$(getent -s files passwd "$client") || die 'Expected an existing local login.'
    IFS=: read -r login _ uid _ <<EOF
$entry
EOF
    [ "$login" = "$client" ] && [ "$uid" != 0 ] && [ "$uid" = "$3" ] &&
        [ "$uid" = "$(id -u "$client")" ] || die 'Ambiguous or changed login.'
    if exists "$marker"; then die "Already managed: $client"; fi
    if exists "$reservation"; then die "Finish disabling $client before installation."; fi
    if broker_role "$service"; then die 'Service account also configured as a client.'; fi
    case $client in
        luna-[a-zA-Z_]*) if broker_role "${client#luna-}"; then die 'Cannot authorize a broker service account.'; fi ;;
    esac
    if [ "$action" = create ]; then
        for program in /usr/sbin/useradd /usr/sbin/usermod /usr/sbin/nologin; do
            [ -x "$program" ] || die "Missing $program"
        done
        for db in passwd group; do
            if getent "$db" "$service" >/dev/null; then
                die "$service already exists. Use --adopt for a stopped broker."
            elif [ "$?" != 2 ]; then
                die "Cannot check $db for $service."
            fi
        done
        if exists "$config"; then die "Refusing to overwrite $config"; fi
    fi
fi

property() { systemctl show --value --property="$1" "$unit"; }

# Fedora sets the stop timeout action for all services. Check the entire path
# list, the single permitted directive and the value loaded by systemd.
check_dropins() {
    overrides=$(property DropInPaths)
    case $overrides in
        '') return 0 ;;
        /usr/lib/systemd/system/service.d/10-timeout-abort.conf) ;;
        *) die "Unexpected overrides: $unit ($overrides)" ;;
    esac
    regular "$overrides" 644
    LC_ALL=C awk '
        /^#[[:print:]]*$/ || /^$/ { next }
        !section && $0 == "[Service]" { section = 1; next }
        section && !setting && $0 == "TimeoutStopFailureMode=abort" { setting = 1; next }
        { invalid = 1; exit }
        END { exit (invalid || !setting) }
    ' "$overrides" || die "Unexpected settings in $overrides"
    [ "$(property TimeoutStopFailureMode)" = abort ] || die "Unexpected stop timeout mode: $unit"
}
check_unit() {
    [ "$(property LoadState)" = loaded ] && [ "$(property Id)" = "$unit" ] &&
        [ "$(property FragmentPath)" = "$template" ] || die "Unexpected unit: $unit"
    check_dropins
    job=$(property Job)
    case $job in ''|0) ;; *) die "Pending systemd job: $unit" ;; esac
}
check_stopped() {
    check_unit
    [ "$(property UnitFileState)" = disabled ] || die "Expected disabled unit: $unit"
    state=$(property ActiveState)
    case $state in inactive|failed) ;; *) die "Unit is not stopped: $unit" ;; esac
    check_idle
}
check_idle() {
    if exists "/run/$service"; then die "Inspect and remove /run/$service before handoff."; fi
    if pgrep -u "$service" >/dev/null; then
        die "Stop all processes owned by $service."
    elif [ "$?" != 1 ]; then
        die "Cannot verify processes for $service."
    fi
}

lock_instance() {
    # Only the service and root can open this stable inode. A client with
    # read access to the JSON must not be able to veto a handoff via flock.
    owner=$(id -u "$service")
    if ! exists "$lock"; then install -T -o "$service" -g root -m 0400 /dev/null "$lock"; fi
    [ -f "$lock" ] && [ ! -L "$lock" ] && [ "$(stat -c %u:%g:%a:%h "$lock")" = "$owner:0:400:1" ] ||
        die "Unexpected lifecycle lock: $lock"
    exec 8<"$lock"
    flock -n 8 || die "Broker instance busy: $client"
}

withdraw() {
    systemctl disable --now "$unit"
    check_stopped
    # Keep the enrollment record until the final stop has been verified.
    if exists "$marker"; then rm "$marker"; fi
    systemctl stop "$unit"
    check_stopped
    rm "$reservation"
}
if [ "$action" = disable ]; then
    if exists "$marker"; then regular "$marker" 644; fi
    if exists "$reservation"; then
        regular "$reservation" 644
    elif exists "$marker"; then
        install -T -o root -g root -m 0644 /dev/null "$reservation"
    else
        check_stopped
        echo "$client is not managed."
        exit 0
    fi
    check_unit
    lock_instance
    withdraw
    echo "Disabled $unit. Account and configuration retained."
    exit 0
fi

tmp= partial= activating= manifest= prepared=
cleanup() {
    result=$?
    trap - EXIT
    if [ -n "$tmp" ]; then rm -f "$tmp"; fi
    # Once the journal exists, leave staged files for the next invocation.
    if [ -n "$manifest" ] && ! exists "$pending"; then
        rm -f "$manifest"
        for file in $prepared; do rm -f "$file"; done
    fi
    if [ -n "$activating" ]; then
        echo "Activation failed. Rolling back $unit." >&2
        set +e
        (set -e; withdraw)
        if [ "$?" != 0 ]; then
            echo "Verify $unit and retry sh ./uninstall-broker.sh --user $client" >&2
        fi
    fi
    if [ -n "$partial" ]; then
        echo "Inspect $service and $config. After provisioning, retry with --adopt $client." >&2
    fi
    exit "$result"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM
manifest=$(mktemp "$receipts/.prepare.XXXXXXXX")
echo systemd >"$manifest"
stage_file build/luna-broker "$broker" 755
stage_file build/luna-brokerctl "$ctl" 755
validator=$staged
stage_file broker/luna-broker@.service "$template" 644
if [ "$action" = create ]; then
    partial=yes
    useradd -r -U -M -s /usr/sbin/nologin "$service"
    tmp=$(mktemp "$base/.new.XXXXXXXX")
    install -T -o root -g "$service" -m 0640 "$4" "$tmp"
    ln -T "$tmp" "$config"
    rm "$tmp"
    tmp=
    usermod -aG "$service" "$client"
    echo "Created $config for $service. Have $client log out and back in."
fi
if [ "$action" != install ]; then
    # Validate with the proposed executable, not a possibly older installation.
    "$validator" --validate "$client"
    lock_instance
    if exists "$template"; then check_stopped; else check_idle; fi
fi

sync -f "$manifest"
mv -T "$manifest" "$pending"
manifest=
sync -f "$receipts"
recovering=no
finish_publication
echo 'Restart existing brokers explicitly to use the new binary. Restarts end sessions.'
if [ "$action" = install ]; then exit 0; fi

# Check manager state again with the installed template before activation.
check_stopped
tmp=$(mktemp "$base/.marker.XXXXXXXX")
service_uid=$(id -u "$service")
service_gid=$(id -g "$service")
printf '%s %s %s\n' "$uid" "$service_uid" "$service_gid" >"$tmp"
chmod 0644 "$tmp"
# Independent enrollment survives marker loss and an interrupted withdrawal.
install -T -o root -g root -m 0644 /dev/null "$reservation"
mv -T "$tmp" "$marker"
tmp=
activating=yes
systemctl enable --now "$unit"
tries=0
until timeout -k 1 2 "$ctl" --ready "$client" >/dev/null 2>&1; do
    tries=$((tries + 1))
    [ "$tries" -lt 10 ] || die "Readiness failed for $unit"
    sleep 1
done
activating= partial=
echo "Enabled and started $unit. All profiles confirmed locked."
