# RayTracing

Functional ray tracer in Haskell: triangle meshes, a pinhole camera and PPM output.

![Three shaded cubes: green, orange and blue](docs/render.png)

## How it works

- **Shapes** are functions from a ray to an intersection result. Both `Shape` and `IntersectResult` are
  monoids, so a scene is traced with a single `foldMap` that keeps the closest hit.
- **Meshes** are indexed triangles, intersected with the Möller–Trumbore algorithm.
- **Shading** depends on how directly the surface faces the camera.

## Build and run

Requires GHC 9.10 and cabal.

```bash
cabal run
```

This renders the scene from [`app/Main.hs`](app/Main.hs) to `out.ppm`.

## Structure

| Module | Role |
|---|---|
| `Algebra` | vector algebra |
| `Ray`, `Camera` | rays and primary-ray generation |
| `Triangle`, `Mesh` | triangle and mesh intersection |
| `Shape`, `Scene` | the shape abstraction and scene tracing |
| `Image` | PPM output |

## License

[MIT](LICENSE)
