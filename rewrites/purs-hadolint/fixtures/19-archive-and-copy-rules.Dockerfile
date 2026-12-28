# Complex COPY/ADD, trailing continuations, multi-source paths, and stage indexes
FROM alpine:3.19 AS stage-a
WORKDIR /src
RUN apk add --no-cache curl=8.5.0-r0

FROM alpine:3.19 AS stage-b
WORKDIR /dst
COPY --from=stage-a /etc/hosts\
  /dst/hosts
COPY a.txt b.txt\
  c.txt /dst/dir/
COPY a.txt b.txt /dst/no-slash
COPY --from=0 /etc/hosts /dst/hosts0
COPY --from=1 /dst/hosts /dst/hosts1
COPY --from=5 /dst/hosts /dst/hosts5

USER 1000
CMD ["/bin/true"]
