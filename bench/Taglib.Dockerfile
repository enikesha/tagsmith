FROM debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0 AS builder
ARG TAGLIB_VERSION=2.3.2
ARG PYTAGLIB_VERSION=3.2.0
RUN apt-get update && apt-get install -y --no-install-recommends \
        build-essential ca-certificates cmake cython3 git libutfcpp-dev \
        python3-dev python3-pip python3-setuptools python3-wheel zlib1g-dev \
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
RUN TAGLIB_HOME=/usr/local pip3 install --no-cache-dir --break-system-packages --no-build-isolation --no-binary pytaglib \
        "pytaglib==${PYTAGLIB_VERSION}"

FROM debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
RUN apt-get update && apt-get install -y --no-install-recommends \
        libstdc++6 python3 zlib1g \
    && rm -rf /var/lib/apt/lists/*
COPY --from=builder /usr/local/lib/libtag* /usr/local/lib/
COPY --from=builder /usr/local/lib/python3* /usr/local/lib/python3/
RUN ldconfig \
    && python3 -c "import pathlib, sys; sp = [p for p in sys.path if p.endswith('dist-packages')][0]; print(sp)" \
    && ln -sf /usr/local/lib/python3/dist-packages/* /usr/lib/python3/dist-packages/ 2>/dev/null || true
ENTRYPOINT ["python3", "/repo/bench/ref/taglib_prebuilt.py"]
