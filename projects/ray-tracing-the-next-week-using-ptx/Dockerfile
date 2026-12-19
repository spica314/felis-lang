ARG NECO_RS_IMAGE=localhost/neco-rs:dev
FROM ${NECO_RS_IMAGE} AS builder
COPY projects/ray-tracing-the-next-week-using-ptx/ projects/ray-tracing-the-next-week-using-ptx/
RUN neco-rs build projects/ray-tracing-the-next-week-using-ptx -o /main

FROM gcr.io/distroless/cc-debian13@sha256:732d2fe38bb1996cb47f8218b48dc840967684d73c5483894ff2ed638068c1b6
COPY LICENSE-MIT LICENSE-APACHE std/std_unicode/UNICODE-LICENSE.txt /usr/share/doc/felis/
COPY --from=builder /main /usr/local/bin/main
USER 65532:65532
ENTRYPOINT ["/usr/local/bin/main"]
