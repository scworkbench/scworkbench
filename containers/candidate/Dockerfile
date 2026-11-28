ARG BASE_IMAGE=docker.io/bioconductor/bioconductor_docker@sha256:41ed449aa2181f330cdc8d0499a11a7435b04827ff926dc141584a34f65a12cb
FROM ${BASE_IMAGE}

ARG TARGETARCH
ARG BASE_IMAGE
ENV LC_ALL=C.UTF-8 LANG=C.UTF-8 \
    PATH=/opt/pyenv/bin:/usr/local/bin:${PATH} \
    PYTHONUNBUFFERED=1 PYTHONDONTWRITEBYTECODE=1 \
    RETICULATE_PYTHON=/opt/pyenv/bin/python \
    PYBENCH_MATRIX_READ_CHUNK_CELLS=1 \
    SCWB_LATENT_PYTHON=/opt/pyenv/bin/python \
    SCWORKBENCH_PYBENCH_PYTHON=/opt/pyenv/bin/python \
    SCWORKBENCH_RUNTIME_KIND=docker SCWORKBENCH_RUNTIME_ARCH=${TARGETARCH} \
    SCWORKBENCH_BUILD_NCPUS=2 OMP_NUM_THREADS=2 OPENBLAS_NUM_THREADS=2 MKL_NUM_THREADS=2

RUN --mount=type=bind,source=fullstack,target=/build \
    bash -c 'set -e; \
      test "$2" = amd64 && test "$(uname -m)" = x86_64 || exit 1; \
      export SCWORKBENCH_BASE_IMAGE_DIGEST="${1##*@}"; \
      export R_MAKEVARS_USER=/opt/build-tools/containers/docker/Makevars; \
      cp -a /build/scworkbench /build/pybench /build/build-tools /opt/; \
      bash /build/install_fullstack.sh' bash "$BASE_IMAGE" "$TARGETARCH"

ARG PIPELINE_COMMIT
LABEL org.opencontainers.image.title="scworkbench CUDA candidate" \
      org.opencontainers.image.source="https://github.com/scworkbench/scworkbench" \
      org.opencontainers.image.revision=${PIPELINE_COMMIT}
COPY sources.json source-receipt.json activate.R installed.py smoke.R gpu-smoke.R /opt/scworkbench-image/
RUN --mount=type=bind,target=/build bash /build/install.sh
WORKDIR /work
USER 65534:65534
ENTRYPOINT []
CMD ["R", "--vanilla"]
