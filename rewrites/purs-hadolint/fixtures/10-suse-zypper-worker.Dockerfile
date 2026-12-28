# openSUSE Leap zypper worker image
FROM opensuse/leap:15.6 AS suse-worker
WORKDIR /opt/suse

RUN zypper install curl
RUN zypper dist-upgrade -y
RUN zypper install -y git=2.43.0 jq=1.7.1 && zypper clean
RUN zypper --non-interactive in vim=9.1 && zypper cc
RUN --mount=type=cache,target=/var/cache/zypp zypper install -y ca-certificates=20240203

COPY worker.sh /opt/suse/worker.sh
USER 1000
CMD ["/opt/suse/worker.sh"]
