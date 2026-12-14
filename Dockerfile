# Image for running restcheck in CI. Built by GoReleaser,
# which places the prebuilt static binary for each platform in the build
# context.
FROM alpine:3

ARG TARGETPLATFORM
COPY $TARGETPLATFORM/restcheck /usr/local/bin/restcheck

RUN adduser -D -H -u 10001 restcheck
USER restcheck
WORKDIR /work

ENTRYPOINT ["/usr/local/bin/restcheck"]
