#!/usr/bin/env bash
set -Eeuo pipefail

# Build requirements for the interpreter, nothing more. An editor in an image
# whose only job is to run the worker is weight and attack surface, which is
# why vim and neovim came out of it.
function install_service_requirements() {
    export DEBIAN_FRONTEND=noninteractive

    apt-get update

    apt-get install --assume-yes --no-install-recommends \
        build-essential \
        libssl-dev \
        musl-tools \
        pkg-config \
        systemtap-sdt-dev

    rm -rf /var/lib/apt/lists/*
}
