# syntax=docker/dockerfile:1.7-labs
FROM debian:trixie

# Blood needs Clang 16+ and lld to link (GNU ld fails on its standard library), and git to fetch packages
# hadolint ignore=DL3008
RUN apt-get update && \
    apt-get install --no-install-recommends -y \
        ca-certificates \
        clang \
        curl \
        git \
        lld \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# Download and install Blood (the installer verifies the release's SHA-256 checksum)
RUN curl -fsSL -o /tmp/install.sh https://raw.githubusercontent.com/anomalyco/blood/v0.0.19/tools/install/install.sh \
    && sh /tmp/install.sh --version 0.0.19 --root /opt/blood \
    && rm /tmp/install.sh

# Add Blood to PATH
ENV PATH="/opt/blood/bin:${PATH}"

# Ensures the container is re-built if dependency files change
ENV CODECRAFTERS_DEPENDENCY_FILE_PATHS="package.blood,package.lock"

WORKDIR /app

# .git & README.md are unique per-repository. We ignore them on first copy to prevent cache misses
COPY --exclude=.git --exclude=README.md . /app

# This runs blood build
RUN .codecrafters/compile.sh

# Cache build directory
RUN mkdir -p /app-cached
RUN mv /app/.blood /app-cached/.blood
