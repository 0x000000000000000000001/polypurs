# Multi-stage Alpine Go build exercising apk, go install, and stage rules
FROM golang:1.22-alpine AS gobuilder
WORKDIR /workspace

RUN apk add git make musl-dev
RUN go install github.com/golangci/golangci-lint/cmd/golangci-lint
RUN go install github.com/swaggo/swag/cmd/swag@latest
RUN go install github.com/air-verse/air@v1.52.3

COPY go.mod go.sum ./
RUN go mod download

COPY . .
RUN CGO_ENABLED=0 go build -o /bin/worker ./cmd/worker

FROM alpine:3.19 AS gobuilder
WORKDIR /app

COPY --from=gobuilder /bin/worker /app/worker
COPY --from=nonexistent /etc/ssl/certs /etc/ssl/certs
COPY --from=0 /bin/worker /app/worker-zero

RUN apk add --no-cache ca-certificates=20240226-r0 tzdata=2024a-r0

USER nobody
EXPOSE 8000-8010/tcp
ENTRYPOINT ["/app/worker"]
