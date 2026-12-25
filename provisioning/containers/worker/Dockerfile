# https://hub.docker.com/_/rust/tags?name=1.100-slim-bookworm
#
# The arch-neutral official image, not arm64v8/rust: its manifest resolves to
# the builder's platform. Pinned to arm64 this built natively only on an arm64
# builder; anywhere else it ran under emulation, where compiling
# scryer-prolog from source costs far more than the build it serves. Pass
# --platform to buildx to produce an image for another architecture.
#
# bookworm, not bullseye: bullseye reached end-of-life on 2026-08-31 and the
# Debian mirrors no longer carry its security pocket, so every apt-get
# install in this file had begun failing with a wall of 404s -- perl-base,
# libssl1.1, python3.9, gpgv and the rest. The image could not be rebuilt at
# all, on any architecture.
#
# bookworm is a supported base, not a current one: security support for it
# was handed to the LTS team on 2026-07-12 and runs to 2028-06-30. trixie is
# the current stable, and the rust image publishes trixie variants from 1.99
# onward, so the toolchain no longer stands in the way of reaching it -- but
# that is a base bump to make deliberately, on its own.
#
# The version matches rust-toolchain.toml and the toolchain CI builds the
# submodule with: scryer-prolog asks for 1.95 and some of its dependencies
# for more, so an older toolchain fails resolution before compiling anything.
FROM rust:1.100-slim-bookworm

# The build context is the repository root, so that deps/scryer-prolog -- a
# submodule, not a vendored copy -- is reachable:
#
#   docker build -f provisioning/containers/worker/Dockerfile .
ARG WORKER_DIRECTORY=/var/www/org.revue-de-presse.bsky

COPY ./provisioning/containers/_scripts /opt/local/_scripts
COPY ./deps/scryer-prolog /opt/local/scryer-prolog

RUN /opt/local/_scripts/install-service-requirements.sh && \
    /opt/local/_scripts/install-app-requirements.sh \
        /opt/local/scryer-prolog \
        /usr/local/bin/scryer-prolog

COPY ./ ${WORKER_DIRECTORY}

WORKDIR ${WORKER_DIRECTORY}

ENTRYPOINT ["/opt/local/_scripts/cmd-service.sh"]
