# Legacy Debian service with classic apt, user, workdir, and shell issues
FROM debian:latest
MAINTAINER ops-legacy@example.com

WORKDIR app/backend
ENV APP_USER=root
ENV BASE_DIR=/srv/app LOG_DIR=$BASE_DIR/logs
ENV API_SECRET_KEY=hardcoded-dev-key

RUN apt-get update && apt-get install curl jq
RUN apt install -y vim
RUN cd /tmp && sudo echo "bootstrapping legacy environment"
RUN ssh -V && top -b -n 1
RUN ln -sf /bin/bash /bin/sh
RUN useradd -u 234567 legacyuser
RUN wget https://example.com/archive.tar.gz -O /tmp/archive.tar.gz
RUN curl -fsSL https://example.com/health -o /tmp/health.txt
RUN echo "status=ok" | grep "ok"

ADD config.ini /srv/app/config.ini
COPY file1.txt file2.txt /srv/app

EXPOSE 8080 99999
USER $APP_USER
ENTRYPOINT /srv/app/start.sh
ENTRYPOINT ["/srv/app/start2.sh"]
CMD echo "starting"
CMD ["--port", "8080"]
