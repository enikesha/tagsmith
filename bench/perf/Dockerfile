# Reproducible multi-engine performance benchmark container for Tagsmith vs TagLib C++ vs Mutagen.
#
# Build from repository root:
#   docker build -f bench/perf/Dockerfile -t tagsmith-perf:2.3.2 .
#
# Or use the convenience wrapper:
#   ./bench/perf/run-in-docker.sh

FROM debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0 AS builder
ARG TAGLIB_VERSION=2.3.2

RUN apt-get update && apt-get install -y --no-install-recommends \
        build-essential ca-certificates cmake git libutfcpp-dev pkg-config zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

RUN git clone --depth 1 --branch "v${TAGLIB_VERSION}" https://github.com/taglib/taglib.git /tmp/taglib \
    && cmake -S /tmp/taglib -B /tmp/taglib/build \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX=/usr/local \
        -DBUILD_SHARED_LIBS=ON \
        -DBUILD_TESTING=OFF \
    && cmake --build /tmp/taglib/build -j"$(nproc)" \
    && cmake --install /tmp/taglib/build \
    && ldconfig \
    && rm -rf /tmp/taglib

COPY bench/perf/taglib_bench.cpp /tmp/taglib_bench.cpp
RUN g++ -O3 -std=c++17 -Wall /tmp/taglib_bench.cpp \
        $(pkg-config --cflags --libs taglib) \
        -o /usr/local/bin/taglib_bench \
    && printf '%s\n' "${TAGLIB_VERSION}" > /usr/local/share/taglib-version \
    && rm -f /tmp/taglib_bench.cpp

FROM debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
ARG TAGLIB_VERSION=2.3.2
ARG MUTAGEN_VERSION=1.48.1

RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates ffmpeg git libstdc++6 python3 python3-pip sbcl zlib1g \
    && rm -rf /var/lib/apt/lists/* \
    && pip3 install --no-cache-dir --break-system-packages "mutagen==${MUTAGEN_VERSION}"

COPY --from=builder /usr/local/lib/libtag* /usr/local/lib/
COPY --from=builder /usr/local/bin/taglib_bench /usr/local/bin/taglib_bench
COPY --from=builder /usr/local/share/taglib-version /usr/local/share/taglib-version
RUN ldconfig

ENV TAGSMITH_PERF_CONTAINER=1 \
    TAGLIB_BENCH_BIN=/usr/local/bin/taglib_bench \
    TAGLIB_VERSION=${TAGLIB_VERSION} \
    XDG_CACHE_HOME=/tmp/sbcl-cache \
    PYTHONDONTWRITEBYTECODE=1

WORKDIR /repo
ENTRYPOINT ["/bin/sh", "/repo/bench/perf/container-entrypoint.sh"]
