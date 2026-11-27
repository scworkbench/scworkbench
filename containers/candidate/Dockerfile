ARG BASE_IMAGE
FROM ${BASE_IMAGE}

ARG TARGETARCH
ARG BASE_IMAGE
ARG PIPELINE_COMMIT
LABEL org.opencontainers.image.title="scworkbench CPU candidate" \
      org.opencontainers.image.source="https://gitlab.liu.se/hende58/scworkbench" \
      org.opencontainers.image.revision=${PIPELINE_COMMIT}

ENV LC_ALL=C.UTF-8 LANG=C.UTF-8 \
    PATH=/opt/pyenv/bin:/usr/local/bin:${PATH} \
    PYTHONUNBUFFERED=1 PYTHONDONTWRITEBYTECODE=1 \
    RETICULATE_PYTHON=/opt/pyenv/bin/python \
    PYBENCH_MATRIX_READ_CHUNK_CELLS=1 \
    SCWB_LATENT_PYTHON=/opt/pyenv/bin/python \
    SCWORKBENCH_PYBENCH_PYTHON=/opt/pyenv/bin/python \
    SCWORKBENCH_RUNTIME_KIND=docker SCWORKBENCH_RUNTIME_ARCH=${TARGETARCH} \
    SCWORKBENCH_BUILD_NCPUS=2 OMP_NUM_THREADS=2 OPENBLAS_NUM_THREADS=2 MKL_NUM_THREADS=2

COPY sources.json source-receipt.json activate.R installed.py smoke.R /opt/scworkbench-image/
RUN --mount=type=bind,target=/build bash /build/install.sh "$BASE_IMAGE" "$TARGETARCH"
WORKDIR /work
USER 65534:65534
ENTRYPOINT []
CMD ["R", "--vanilla"]
