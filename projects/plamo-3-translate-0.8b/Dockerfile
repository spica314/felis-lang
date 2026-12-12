# Linux/amd64. Use the small staging directory described in OPENAI.md.
FROM gcr.io/distroless/cc-debian13@sha256:732d2fe38bb1996cb47f8218b48dc840967684d73c5483894ff2ed638068c1b6 AS cc

FROM scratch
COPY --from=cc /usr/lib/x86_64-linux-gnu/ld-linux-x86-64.so.2 /lib64/ld-linux-x86-64.so.2
COPY --from=cc /usr/lib/x86_64-linux-gnu/libc.so.6 \
    /usr/lib/x86_64-linux-gnu/libdl.so.2 \
    /usr/lib/x86_64-linux-gnu/libm.so.6 \
    /usr/lib/x86_64-linux-gnu/libpthread.so.0 \
    /usr/lib/x86_64-linux-gnu/librt.so.1 \
    /usr/lib/x86_64-linux-gnu/libgcc_s.so.1 /lib/x86_64-linux-gnu/
COPY --from=cc /usr/share/doc/libc6/copyright /usr/share/doc/libc6/copyright
COPY --from=cc /usr/share/doc/gcc-14-base/copyright /usr/share/doc/gcc-14-base/copyright
COPY --from=cc /usr/share/common-licenses/ /usr/share/common-licenses/
COPY LICENSE-MIT LICENSE-APACHE UNICODE-LICENSE.txt /usr/share/doc/plamo-openai/
COPY plamo-openai /usr/local/bin/plamo-openai

# NVIDIA CDI supplies the host driver. Keep the PTX JIT cache writable.
ENV CUDA_CACHE_PATH=/tmp/ComputeCache
USER 65532:65532
ENTRYPOINT ["/usr/local/bin/plamo-openai", "/model/native-vocab.plt2", "/model/model.safetensors"]
CMD ["en", "-", "8080"]
