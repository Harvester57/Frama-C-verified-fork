# syntax=docker/dockerfile:1
#
# Ready-to-use Frama-C container supporting both:
#   - BUILD_FLAVOR=official : clean upstream Frama-C baseline (master)
#   - BUILD_FLAVOR=verified : Frama-C verified fork (verified-main, 46 Rocq
#                             cores + 8 built-in verified Eva domains)
#
# Both flavors share the exact same `base` stage (OCaml 5.5, opam deps, Why3,
# Alt-Ergo 2.6.4, Z3, CVC5) for fast layer reuse and side-by-side comparison.
#
# Example local builds:
#   docker build -f verified/docker/Dockerfile --build-arg BUILD_FLAVOR=verified -t frama-c-verified:latest .
#   docker build -f verified/docker/Dockerfile --build-arg BUILD_FLAVOR=official -t frama-c-official:latest <official-tree>

ARG OPAM_BASE=ocaml/opam:debian-13-ocaml-5.5
FROM ${OPAM_BASE} AS base

USER root
ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
    autoconf \
    automake \
    build-essential \
    ca-certificates \
    clang \
    cvc5 \
    git \
    graphviz \
    libgmp-dev \
    libmpfr-dev \
    pkg-config \
    python3 \
    time \
    util-linux \
    z3 \
    zlib1g-dev

USER opam
ENV OPAMYES=1
ENV OPAMCONFIRMLEVEL=unsafe-yes
ENV LANG=C.UTF-8
ENV LC_ALL=C.UTF-8
ENV PATH="/home/opam/.opam/5.5/bin:${PATH}"

WORKDIR /home/opam/frama-c-deps
COPY --chown=opam:opam opam ./opam

# Install Frama-C OCaml dependencies and SMT provers once in the shared base layer.
RUN opam install -y ocamlgraph ppx_sexp_conv alt-ergo.2.6.4 why3.1.8.2 \
    && opam install -y --deps-only . \
    && opam clean --all-switches --download-cache --logs --repo-cache \
    && sudo rm -rf /var/lib/apt/lists/* \
    && why3 config detect

FROM base AS final

ARG BUILD_FLAVOR=verified
ARG GIT_REVISION=unknown

LABEL org.opencontainers.image.source="https://github.com/Harvester57/Frama-C-verified-fork"
LABEL org.opencontainers.image.title="Frama-C (${BUILD_FLAVOR})"
LABEL org.opencontainers.image.description="Ready-to-use Frama-C 35.0~~dev container (${BUILD_FLAVOR} build with Eva, WP, RTE, E-ACSL, Why3, Alt-Ergo, Z3, and CVC5)"
LABEL org.opencontainers.image.revision="${GIT_REVISION}"
LABEL io.framac.verified.flavor="${BUILD_FLAVOR}"

WORKDIR /tmp/frama-c-src
COPY --chown=opam:opam . /tmp/frama-c-src

RUN dune build --release @install \
    && dune install --release --prefix /home/opam/.opam/5.5 \
    && rm -rf /tmp/frama-c-src /home/opam/frama-c-deps /home/opam/opam-repository

# Built-in sanity checks during image build.
RUN frama-c -version \
    && printf 'int g;\n/*@ assigns g; */\nvoid f(void) { g = 1; }\nint main(void) { f(); return g; }\n' > /tmp/smoke.c \
    && frama-c -no-unicode -eva -wp -report /tmp/smoke.c \
    && rm -f /tmp/smoke.c \
    && if [ "${BUILD_FLAVOR}" = "verified" ]; then \
         frama-c -no-unicode -eva-domains help > /tmp/domains.txt; \
         for d in verified-sign verified-equality verified-taint verified-symbolic-locs verified-octagon verified-gauges verified-bitwise verified-multidim; do \
           grep -q "${d}" /tmp/domains.txt || { echo "Missing built-in domain: ${d}" >&2; exit 1; }; \
         done; \
         rm -f /tmp/domains.txt; \
       fi

RUN sudo mkdir -p /workspace && sudo chown opam:opam /workspace
WORKDIR /workspace

CMD ["frama-c", "-version"]
