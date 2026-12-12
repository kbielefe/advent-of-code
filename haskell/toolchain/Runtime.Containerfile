# Runtime for puzzle binaries. They are linked in the GHC image and still need
# libgmp, libffi, and libnuma. SBV starts the z3 executable from PATH.
FROM --platform=linux/amd64 docker.io/library/debian:trixie-slim

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
        libffi8 \
        libgmp10 \
        libnuma1 \
        z3 \
    && rm -rf /var/lib/apt/lists/* \
    && command -v z3 >/dev/null
