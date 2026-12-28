# escape=`
# hadolint global ignore=DL3006
# Testing parser escape directive, global/stage/inline ignore pragmas

FROM ubuntu AS stage-one
WORKDIR /app
# hadolint ignore=DL3000 # allow relative workdir for legacy tool
WORKDIR relative/subdir
RUN echo "line one" `
    && echo "line two" `
    && echo "line three"

# hadolint stage ignore=DL3011,DL3002
FROM ubuntu AS stage-two
EXPOSE 70001
USER root

FROM ubuntu AS stage-three
EXPOSE 70002
USER 1000
# hadolint ignore=DL3020
ADD plain.txt /app/plain.txt
CMD ["echo", "done"]
