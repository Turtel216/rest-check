# Image for running restcheck in CI (design §11.3). Built by GoReleaser,
# which places the prebuilt static binary for each platform in the build
# context; it is not meant for `docker build` from a source checkout.
#
# Alpine rather than scratch: it ships CA certificates for HTTPS, and CI
# systems such as GitLab need a shell inside the job image.
FROM alpine:3

ARG TARGETPLATFORM
COPY $TARGETPLATFORM/restcheck /usr/local/bin/restcheck

RUN adduser -D -H -u 10001 restcheck
USER restcheck
WORKDIR /work

ENTRYPOINT ["/usr/local/bin/restcheck"]
