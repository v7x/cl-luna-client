#!/usr/bin/env bash
# Exercise the release's own host and verification workers, offline, without a world server.
set -euo pipefail
cd "$(dirname "$0")/.."
releases=${AUTOLITH_RELEASES:-${XDG_DATA_HOME:-$HOME/.local/share}/autolith/installation/releases}
tmp=$(realpath "$(mktemp -d)")
trap 'rm -rf -- "$tmp"' EXIT

for version in 0.78.0 0.78.1; do
    release=$(realpath "$releases/v$version-$(uname -m)-linux")
    echo "Testing Autolith $version"
    [[ $(<"$release/libexec/autolith/VERSION") == "$version" ]]
    root=$tmp/$version
    export_dir=$root/common-lisp/local-luna
    mkdir -p "$export_dir" "$root/config/autolith" "$root/work"
    cp -R cl-luna-client.asd luna.asd src lode data LICENSE.txt README.org "$export_dir/"
    cp tests/lode-host.lisp "$root/work/"
    cat > "$root/config/autolith/init.lisp" <<'LISP'
(in-package :autolith)
(let ((root (merge-pathnames "common-lisp/local-luna/" (user-homedir-pathname))))
  (pushnew root asdf:*central-registry* :test #'equal)
  (declare-lode :system "luna" :source (list :file (namestring root))))
LISP

    # Use the release's helpers for Autolith's sandboxed preflight and verification.
    source_root=$release/libexec/autolith
    sbcl=$release/runtime/bin/sbcl
    host=(env -i LANG=C.UTF-8 PATH=/usr/bin:/bin HOME="$root"
          XDG_CONFIG_HOME="$root/config" XDG_DATA_HOME="$root/data"
          XDG_STATE_HOME="$root/state" XDG_CACHE_HOME="$root/cache"
          AUTOLITH_SOURCE_ROOT="$source_root/" AUTOLITH_SBCL="$sbcl"
          AUTOLITH_SBCL_SOURCE_ROOT="$release/libexec/sbcl-source"
          AUTOLITH_FFF_LIBRARY="$release/lib/libfff_c.so"
          COLORLISP_NATIVE_LIBRARY="$release/lib/libcolorlisp-tree-sitter.so"
          CL_EXEC_SANDBOX_HELPER="$release/libexec/cl-exec-sandbox-helper"
          CL_EXEC_SANDBOX_PROCESS_GROUP_HELPER="$release/libexec/cl-exec-sandbox-process-group"
          CL_EXEC_SANDBOX_BWRAP="$(command -v bwrap)"
          "$sbcl" --noinform --no-sysinit --no-userinit --script)
    setup=$("${host[@]}" "$source_root/script/release-dependencies.lisp" "$source_root")
    echo '(:invalid t)' > "$root/config/autolith/luna.sexp"
    for stage in install activate restart disabled removed; do
        echo "  $stage"
        (cd "$root/work" && "${host[@]}" lode-host.lisp "$setup" "$stage")
        case $stage in
            install) printf '(:profile :offline :profiles ((:offline :policy :read :directory "%s/unused/")))\n' \
                         "$root" > "$root/config/autolith/luna.sexp" ;;
            disabled) rm "$root/config/autolith/init.lisp"; rm -r "$export_dir" ;;
        esac
    done
done
