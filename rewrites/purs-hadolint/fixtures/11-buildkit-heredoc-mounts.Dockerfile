# syntax=docker/dockerfile:1.7
# Modern BuildKit features: cache mounts, heredocs, pipe handling
FROM debian:12-slim AS cache-demo
WORKDIR /app

RUN --mount=type=cache,target=/var/lib/apt/lists \
    --mount=type=cache,target=/var/cache/apt \
    apt-get update && apt-get install -y --no-install-recommends curl=7.88.1-10+deb12u5

RUN --mount=type=cache,target=/root/.cache/pip \
    pip3 install flask==3.0.3

RUN --mount=type=cache,target=/root/.cache/yarn \
    yarn install --frozen-lockfile

RUN <<EOF bash
set -euxo pipefail
echo "hello buildkit heredoc" | tr '[:lower:]' '[:upper:]'
EOF

RUN <<EOF sh
set -eu
echo "plain sh heredoc with pipe" | cat
EOF

RUN <<EOF
echo "default shell heredoc"
EOF

COPY <<'CFG' /app/config.toml
[server]
port = 8080
host = "0.0.0.0"
CFG

USER 1000
EXPOSE 8080
CMD ["/bin/true"]
