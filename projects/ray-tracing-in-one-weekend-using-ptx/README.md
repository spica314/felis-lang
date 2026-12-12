# ray-tracing-in-one-weekend-using-ptx

[Ray Tracing in One Weekend](https://raytracing.github.io/) implementation using Felis and PTX.

The project keeps the PTX kernel path compiled from Felis with `#compile_ptx`.
The executable currently writes the PPM stream on the host side, while the PTX
path mirrors the same ray/background color math as the GPU rendering surface
continues to grow.

## Current Stage

This project implements chapter 14, "Where Next?", through the book's Image 23
final scene. It renders the procedural ground and random small-sphere field
with Lambertian, fuzzy metal, and dielectric materials, plus the three large
final-scene spheres. The camera uses `lookfrom = (13, 2, 3)`,
`lookat = (0, 0, 0)`, `vup = (0, 1, 0)`, `vfov = 20`,
`defocus_angle = 0.6`, and `focus_dist = 10`. The PTX kernel renders a 6016x3384
`P3` image with 100 samples per pixel and gamma-corrected output.

The host carries framebuffer and output-buffer owners through loops. Pixel
formatting returns `(buffer, length)` without IO; writing remains IO. PTX kernels
and helpers return DeviceView, with no source references or local alloca.
Launch and transfer synchronize before returning owners, so the host cannot
reuse or free a buffer while the kernel is running. This context-wide wait may
reduce overlap compared with asynchronous launch; no race-free guarantee is
added for threads accessing a shared view.

## Build and Render

Run these commands from `felis-lang/`. Felis emits the host ELF directly, so building needs no C toolchain, CUDA
SDK or development `libcuda.so` link. Rendering requires Linux x86-64/glibc,
`/lib64/ld-linux-x86-64.so.2`, the runtime Driver `libcuda.so.1` and a working
CUDA device. Rust compiler builds still require Rust's host toolchain. The compiler applies ownership checking by
default.

The regular Rust tests lower the complete project (including PTX generation)
and execute the host pixel formatter without CUDA. These checks do not render
the full image.

```sh
cargo run -p neco-rs -- build projects/ray-tracing-in-one-weekend-using-ptx
projects/ray-tracing-in-one-weekend-using-ptx/ray-tracing-in-one-weekend-using-ptx-bin/.neco/main > image.ppm
```

## References

- <https://raytracing.github.io/>

`CC` and C linker search settings do not affect Felis builds. Driver libraries
and symbols are resolved by the runtime loader; missing dependencies fail at
execution. A successful build does not guarantee CUDA availability. Musl, other
interpreters and cross targets are outside the supported dynamic target.
