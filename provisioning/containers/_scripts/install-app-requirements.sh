#!/usr/bin/env bash
set -Eeuo pipefail

# The interpreter is built from the pinned submodule rather than taken from a
# release, because the worker depends on a fork: see deps.lock and the
# scryer-prolog entry in .gitmodules.
function install_app_requirements() {
    local source_directory
    source_directory="${1:-/opt/local/scryer-prolog}"

    local destination
    destination="${2:-/usr/local/bin/scryer-prolog}"

    if [ ! -f "${source_directory}/Cargo.toml" ]; then
        printf 'No interpreter source at %s: the submodule is not checked out.%s' \
            "${source_directory}" $'\n' 1>&2
        return 1
    fi

    cd "${source_directory}"

    cargo build --bin scryer-prolog --release

    mv "${source_directory}/target/release/scryer-prolog" "${destination}"

    # The release binary is all the image needs; the build tree is some
    # gigabytes of intermediate artefacts.
    rm -rf "${source_directory}/target"
}

install_app_requirements "$@"
