# Security & compliance audit fixture covering DL3061, DL3063, DL3064, DL3066, DL3048
ENV EARLY_VAR=1
FROM alpine:3.19 AS scratch
WORKDIR /app

ARG AWS_SECRET_ACCESS_KEY=dummy
ARG DB_PASSWORD_FILE=/run/secrets/db_password
ARG NORMAL_BUILD_ARG=ok
ENV STRIPE_API_KEY=sk_test_123
ENV PUBLIC_ENDPOINT=https://api.example.com

LABEL org.opencontainers.image.version="1.0.0" \
      bad..label="dots" \
      trailing-dash-="dash" \
      io.docker.internal="reserved"

USER appuser
CMD ["/bin/true"]
