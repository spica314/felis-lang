ARG NECO_RS_IMAGE=localhost/neco-rs:dev
FROM ${NECO_RS_IMAGE} AS builder
COPY projects/finite-model-checking/ projects/finite-model-checking/
RUN neco-rs build projects/finite-model-checking -o /main

FROM gcr.io/distroless/cc-debian13@sha256:732d2fe38bb1996cb47f8218b48dc840967684d73c5483894ff2ed638068c1b6
COPY LICENSE-MIT LICENSE-APACHE std/std_unicode/UNICODE-LICENSE.txt /usr/share/doc/felis/
COPY --from=builder /main /usr/local/bin/main
USER 65532:65532
ENTRYPOINT ["/usr/local/bin/main"]
