# ray-tracing-the-next-week-using-ptx

This independent Felis/PTX project renders a moving-sphere scene inspired by
[Ray Tracing: The Next Week](https://raytracing.github.io/books/RayTracingTheNextWeek.html).
The One Weekend project remains separate.

## Volumes and final scene

Run from `felis-lang/` after building as described below:

```sh
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main smoke quick > smoke.ppm
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main final-scene quick > final-scene.ppm
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main final-scene book > final-scene-book.ppm
```

The second argument is `quick` (64×36, 16 samples per pixel, 10 bounces) or
`final` (256×144, 100 samples, 50 bounces). Omitting it selects `final` and
preserves the earlier scenes' output settings. All presets need a working CUDA
device and driver. Building and ordinary `next_week` tests generate PTX without
running a GPU. The `final-scene` mode uses the same local `assets/earth.ppm`
described below; `smoke` needs no asset.

For `final-scene`, the `book` preset uses the source book's final render settings:
800×800 pixels, 10,000 samples per pixel, and a maximum depth of 40. It renders
32 rows at a time to fit the existing GPU framebuffer layout and writes one P3
PPM image to standard output. This render can take a long time. The project uses
a reduced, deterministic scene, so the image will not match the book pixel for
pixel: the ground has 16 boxes and the transformed sphere group has 100 spheres,
compared with 400 boxes and 1,000 spheres in the book.

`smoke` places two rotated, translated constant-density box volumes in the
Cornell room. The final scene combines 16 ground boxes (96 BVH leaves), an
emissive quad, a moving sphere, glass and metal spheres, an Earth sphere, a
Perlin marble sphere, a glass boundary with a colored spherical medium, a thin
global spherical medium, and 100 spheres sharing a Y rotation and translation.
It uses 205 of the existing 512 BVH leaves. Its camera is at `(478,278,-600)`
looking at `(278,278,0)`; both scenes use a black background.

A medium row contains its own spherical or axis-aligned box boundary, positive
finite density, texture/color attenuation, and an optional flattened instance
transform. The GPU intersects both boundary sides, clamps the entry to ray
parameter 0.001 and the exit to the nearest surface, then samples a free path
in world distance using `-ln(u)/density`. An inside ray starts at the clamped
entry. The random value comes from the path seed and row index; the logarithm
uses a normalized atanh series. A sampled medium event scatters uniformly over
the sphere, preserves the ray shutter time, and evaluates attenuation through
the existing texture path. The host rejects densities that are not positive and finite;
the current scenes use only fixed densities. Medium rows share the existing
owner and BVH, and the 512-leaf limit still applies. The numerical CUDA probe
checks sphere and box entry/inside/miss cases, fixed-seed distance, near-zero
density, albedo, and time preservation.

## Instances and boxes

Pass `boxes` to render a Cornell Box containing two rotated white boxes:

```sh
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main boxes > boxes.ppm
```

An axis-aligned box is six outward-facing quads. Primitive row slot 14 names a
Y-rotation/translation entry; slot 15 remains the sphere/quad tag. Entry zero
is identity. Before a hit, the GPU subtracts the translation and inversely
rotates the ray. It then rotates the local hit point and outward normal back to
world coordinates and recomputes `front_face` against the original ray. UV
coordinates stay local to the primitive. Existing checker, Perlin and marble
textures evaluate the resulting world hit point; image UV remains local. The
host rotates all four quad corners, or both endpoints of a moving sphere's
full-shutter bounds, to make world-space BVH bounds. Quad bounds retain the
0.0001 padding. The box faces are ordinary BVH leaves, so the 512-leaf limit
still applies.

Nested transforms are composed on the host into one table entry before upload.
The second box uses a translated parent and a negatively rotated child; the
first uses a positive Y rotation. Scene construction uses fixed row and table
indices and no recursive device references. The scene is asset-free and uses
the same 256×144 P3 output, 100 samples per pixel, black background and 40-degree
Cornell camera as `cornell`.

## Quads and lights

Pass `cornell` for an empty Cornell Box with five diffuse quads and a ceiling
light, or `light` for a diffuse sphere, light quad, and light sphere. Both scenes use a black
background and need no asset. Build as below, then run from `felis-lang/`:

```sh
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main cornell > cornell.ppm
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main light > light.ppm
```

A quad is `Q + alpha*U + beta*V` with both coordinates in `[0,1]`; its UV is
`(alpha,beta)`. Rays can hit either side. The outward normal is `unit(U×V)`;
the hit normal faces against the incoming ray. The four corners form its AABB,
expanded by 0.0001 world units on each axis so planar bounds retain thickness.
Quads and spheres share the 512-leaf BVH and nearest-hit traversal. A diffuse
light emits its constant linear RGB only when hit from the outward-normal side,
and terminates the path without scattering. The ceiling quad faces downward.
Other materials still scatter; on a miss the scene background is black for
`cornell` and `light`, and the original sky gradient for older scenes. The
camera is centered at `(278,278,-800)` for the new scenes, with 40-degree
vertical field of view and no defocus blur. The output remains 256×144 P3 with
100 samples per pixel.

## Current scene

The 256×144 `P3` image uses 100 samples per pixel. The host builds 488 spheres:
a stationary ground sphere, three large stationary spheres, and a deterministic
22×22 grid of small diffuse, metal, and glass spheres. Small diffuse spheres
move upward by at most 0.5 world units during shutter time [0, 1]. No external
scene assets are needed. The ground uses a 3D checker texture with 0.5
world-unit cells and alternating linear RGB colors `(0.2, 0.3, 0.1)` and
`(0.9, 0.9, 0.9)`. Other spheres retain constant texture colors.
Small-sphere albedos and metal fuzz are derived from
deterministic per-sphere values, giving each material varied color. The grid is
jittered using the original cell seed and xorshift sequence. It remains a
22×22 grid rather than an unconstrained scatter. This host scene keeps all
484 grid cells, including cells near the large metal sphere. The camera uses
`lookfrom = (13, 2, 3)`, `lookat = (0, 0, 0)`, `vup = (0, 1, 0)`,
`vfov = 20`, `defocus_angle = 0.6`, and `focus_dist = 10`.

The host creates typed `SceneSphere` values, then writes packed sphere rows
and full-shutter AABBs into one contiguous `f32`
array. A complete binary BVH has 512 leaves and 1023 nodes; unused leaves have
empty boxes. Each internal node encloses its two children. Stable row-major
sphere order fixes the median partition and tie order. The GPU traverses the
flat node array with integer indices, climbing to the next right sibling after
an exhausted subtree. This uses no dynamic traversal stack. Slab tests handle
zero direction components, boundary contact, and empty boxes explicitly.
The GPU uses the same array owner for the framebuffer and scene data because
launch currently accepts one `DeviceView` owner. The transfer and launch calls
synchronize before returning that owner. The source does not edit generated
PTX or ELF.

## Perlin turbulence and marble scenes

Pass `turbulence` or `marble` to render two diffuse spheres (ground and raised
sphere) with the chosen procedural texture. Neither scene needs an asset:

```sh
# From felis-lang/ after the build above.
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main marble > marble.ppm
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main turbulence > turbulence.ppm
```

The host generates 256 unit gradients and three independent 256-element
Fisher-Yates permutations once from seed 17321, storing them after the optional
image payload in the existing `f32` owner. Each permutation index uses the
nonnegative remainder modulo 256, including for negative lattice coordinates.
The GPU floors each coordinate, hashes the three permutation values with XOR,
and interpolates gradient dot products at eight corners with cubic Hermite
weights `t*t*(3-2*t)`. Seven octaves use doubled position and halved weight;
the absolute weighted sum is turbulence. The marble shade is
`0.5*(1+sin(4*z+10*turbulence(4*p)))`. The local sine approximation reduces
the angle to `[-pi,pi]` and uses an odd Taylor polynomial. Texture evaluation
only reads the owner. Texture ID 3 selects marble and ID 4 selects grayscale
turbulence; IDs 0, 1, and 2 keep their constant, checker, and image meanings.
The PTX probe compares integer and
negative lattice points, a fractional point, a nearby point, turbulence, and
marble against independent values; the CUDA test requires a GPU.

Each sample takes its pixel jitter from the sample seed, then rejection samples
the defocus disk from the next state. One further xorshift step after the
accepted disk sample supplies the shutter time in [0, 1). The scattering stream
starts from a fixed number of xorshift steps from the sample seed, independent
of how many disk candidates were rejected. Scattered rays retain the camera
ray's time. Repeated renders on the same PTX runtime produce the same image
bytes, as checked by the CUDA image test.

## Build and render

Run from `felis-lang/` on Linux x86-64. Felis emits ELF directly without a C toolchain, CUDA SDK or development
`libcuda.so` link. Rendering requires glibc, `/lib64/ld-linux-x86-64.so.2`,
the runtime Driver `libcuda.so.1` and a working CUDA device. Building the
Rust compiler itself still requires Rust's host toolchain.

```sh
cargo run -p neco-rs -- build projects/ray-tracing-the-next-week-using-ptx
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main > image.ppm
```

The ordinary `next_week` Rust tests parse the source and generate render,
motion-probe, BVH-probe, texture-probe, image-probe, perlin-probe, quad-probe,
instance-probe, and medium-probe PTX without a GPU. On a CUDA host, run:

```sh
cargo test -p neco-rs next_week -- --ignored
```

The CUDA tests compare BVH and linear hits for empty, static, moving, tied,
488-sphere, and transformed-quad scenes. They check shutter-time hits and
scattered-ray time and compare two full image renders byte for byte. The texture probe checks constant
RGB and checker cells at positive, negative, and boundary coordinates.
The Earth image scene is described below.

## Earth image scene

Pass `earth` to render a single diffuse sphere using a P6 image texture:

```sh
# From felis-lang/. The PNG and PPM are local assets and are gitignored.
mkdir -p projects/ray-tracing-the-next-week-using-ptx/assets
curl -L --fail --show-error \
  'https://thumb.wikimedia.org/wikipedia/commons/thumb/2/23/Blue_Marble_2002.png/960px-Blue_Marble_2002.png' \
  -o projects/ray-tracing-the-next-week-using-ptx/assets/earth-source.png
convert projects/ray-tracing-the-next-week-using-ptx/assets/earth-source.png \
  -depth 8 -define ppm:format=raw \
  ppm:projects/ray-tracing-the-next-week-using-ptx/assets/earth.ppm
cargo run -p neco-rs -- build projects/ray-tracing-the-next-week-using-ptx
projects/ray-tracing-the-next-week-using-ptx/ray-tracing-the-next-week-using-ptx-bin/.neco/main earth > earth-render.ppm
```

Run from `felis-lang/`. The binary reads `assets/earth.ppm` only for `earth`;
without an argument it keeps the asset-free 488-sphere scene. A missing or invalid
P6 image reports `Earth P6 asset missing or invalid` and exits before CUDA setup.
The source image is [NASA Blue Marble 2002 on Wikimedia Commons](https://commons.wikimedia.org/wiki/File:Blue_Marble_2002.png),
credited there to NASA Goddard Space Flight Center, Reto Stöckli and Robert
Simmon. Commons marks this NASA-created image public domain in the United States;
check its file page for the full source and reuse information. Neither image
file is committed.

The loader accepts P6 RGB8 with max value 255, positive width up to 2048 and
height up to 1024, comments between header tokens, and exactly `3×width×height`
payload bytes. It rejects short reads, extra bytes, and invalid dimensions.
Pixels are stored in top-to-bottom row order. Spherical UV follows the book:
`theta=acos(-y)` and `phi=atan2(-z,x)+pi` from the outward unit normal;
`u=phi/(2pi)`, `v=theta/pi`. At `(+1,0,0)`, UV is `(0.5,0.5)`;
`v=1` is the north pole and `v=0` the south pole. The seam at `(-1,0,0)`
uses `u=1`. Sampling clamps each coordinate to `[0,1]`, flips `v` for the
image row, and clamps the final integer pixel index. RGB8 components are
divided by 255 and used directly as linear albedo (no sRGB decoding).
The GPU owner stores width, height, and expanded RGB values after the BVH.
A million-point sample on the reduced interval measured a maximum angle
error of 0.003761 radians; UV near a pixel boundary can select either adjacent pixel.

Building generates ELF directly. Rendering and ignored CUDA tests need Linux
x86-64/glibc, the runtime loader, `libcuda.so.1` and a working NVIDIA GPU.
The ordinary `next_week` test generates PTX without a GPU; the CUDA image probe
checks the UV reference points, a 2×2 image's corners and clamp behavior.

`CC` and C linker search settings do not affect Felis builds. Driver libraries
and symbols are resolved by the runtime loader; missing dependencies fail at
execution. A successful build does not guarantee CUDA availability. Musl, other
interpreters and cross targets are outside the supported dynamic target.
