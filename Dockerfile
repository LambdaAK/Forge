# syntax=docker/dockerfile:1.7

ARG OCAML_SWITCH=5.1.1

FROM ubuntu:24.04 AS builder

ARG OCAML_SWITCH
ENV DEBIAN_FRONTEND=noninteractive
SHELL ["/bin/bash", "-lc"]

RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        opam \
        m4 \
        pkg-config \
        libgmp-dev \
        clang \
        build-essential \
        ca-certificates \
        git \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /opt/forge

RUN opam init -a --disable-sandboxing --bare \
    && opam switch create "${OCAML_SWITCH}" \
    && eval "$(opam env --switch="${OCAML_SWITCH}")" \
    && opam install -y dune

COPY . .

RUN eval "$(opam env --switch="${OCAML_SWITCH}")" \
    && dune build bin/forge.exe

FROM ubuntu:24.04 AS runtime

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        clang \
        libgc-dev \
        pkg-config \
        libgmp10 \
        ca-certificates \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /work

COPY --from=builder /opt/forge/programs /opt/forge/programs
COPY --from=builder /opt/forge/examples /opt/forge/examples
COPY --from=builder /opt/forge/_build/default/bin/forge.exe /usr/local/bin/forge

ENTRYPOINT ["/usr/local/bin/forge"]
CMD ["help"]
