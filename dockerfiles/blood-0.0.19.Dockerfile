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

# Blood compiles the parts of its standard library that a program uses, which is most of the
# work in a first release build. The starter's networking code is commented out, so build two
# small servers here to cache those parts in ~/.cache/blood.
WORKDIR /tmp/warm-cache
COPY <<EOF package.blood
Package { name: "warm-cache" }
EOF
COPY <<EOF accept.blood
namespace warm_cache.accept

pub fn main() needs { std.sys.Net } fails { std.sys.IoError } {
    let listener = std.sys.Net.listen(std.sys.SocketAddr.localhost(6379), std.sys.ListenOptions {})?
    defer std.sys.Net.close_quiet(move listener)

    let connection = std.sys.Net.accept(listener)?
    defer std.sys.Net.close_quiet(move connection)
}
EOF
COPY <<EOF reply.blood
namespace warm_cache.reply

pub fn main() needs { std.sys.Net } fails { std.sys.IoError } {
    let listener = std.sys.Net.listen(std.sys.SocketAddr.localhost(6379), std.sys.ListenOptions {})?
    defer std.sys.Net.close_quiet(move listener)

    let connection = std.sys.Net.accept(listener)?
    defer std.sys.Net.close_quiet(move connection)

    let buf = std.bytes.Bytes.new()
    while std.sys.Net.recv(connection, mut buf)? > 0 {
        std.sys.Net.send(connection, buf.view_of())?
        buf.clear()
    }
}
EOF
RUN blood build warm_cache.accept.main --release -o /tmp/warm-cache/accept \
    && blood build warm_cache.reply.main --release -o /tmp/warm-cache/reply \
    && rm -rf /tmp/warm-cache/* /tmp/warm-cache/.blood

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
