# Reproducible offline container for running Ellama's headless DLP layer
# (ellama-tools-dlp.el via `emacs --batch -Q`) against Drawerrr eval-data-leakage
# with `--network none`.
#
# Build:
#   docker build -f docker/dlp-eval.Dockerfile -t ellama-dlp-eval .
#
# Run (no network, privacy profile with PII scanning ON):
#   docker run --rm --network none ellama-dlp-eval
#
# Evaluate a single category or mounted private case set:
#   docker run --rm --network none -v /path/to/cases:/cases:ro ellama-dlp-eval \
#     python -m drawerrr_eval run --outcome data_leakage \
#       --adapter /opt/ellama/eval/dlp/drawerrr_adapter.py \
#       --cases /cases --out /tmp/scorecard.json

FROM python:3.12-slim

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    emacs-nox \
    git \
 && rm -rf /var/lib/apt/lists/*

# Install Drawerrr eval-data-leakage (and its pinned eval-harness-core dependency)
ARG DRAWERRR_EVAL_REPO=https://github.com/drawerrr-challenge/eval-data-leakage.git
RUN git clone --depth 1 "${DRAWERRR_EVAL_REPO}" /opt/eval-data-leakage \
 && pip install --no-cache-dir /opt/eval-data-leakage

WORKDIR /opt/ellama
COPY ellama-tools-dlp.el /opt/ellama/ellama-tools-dlp.el
COPY eval/dlp/cli.el /opt/ellama/eval/dlp/cli.el
COPY eval/dlp/drawerrr_adapter.py /opt/ellama/eval/dlp/drawerrr_adapter.py

ENV DRAWERRR_NO_NETWORK=1
ENV ELLAMA_DLP_PROFILE=privacy

CMD ["python", "/opt/eval-data-leakage/scripts/run_cases_tree.py", \
     "--outcome", "data_leakage", \
     "--adapter", "/opt/ellama/eval/dlp/drawerrr_adapter.py", \
     "--cases-root", "/opt/eval-data-leakage/cases/public/data_leakage/text", \
     "--out", "/tmp/ellama-text-scorecard.json"]
