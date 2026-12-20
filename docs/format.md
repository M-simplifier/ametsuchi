# World and edit JSON

This world places a four-metre-wide block with its base at the origin. Its source ID `platform` is also the ID of the compiled block, so an edit can refer to it by name.

```json
{
  "version": 1,
  "seed": 1,
  "nodes": [
    {
      "id": "platform",
      "at": [0, 0, 0],
      "form": {"type": "block", "size": [4, 1, 4]},
      "colour": "#334455",
      "use": "solid"
    }
  ]
}
```

`version`, `seed` and `nodes` are required. Use version `1`. The `seed` is an integer that controls generated forms. The optional `touches` list defaults to `[]`.

## Place a node

| Key | Value |
| --- | --- |
| `id` | Unique source node ID. |
| `at` | `[x, y, z]` in metres, measured from the parent's pivot when a parent is supplied. |
| `form` | An object with a `type` and the properties listed below. |
| `colour` | Six hexadecimal sRGB digits prefixed by `#`. |
| `use` | `solid`, `scenic` or `trigger`. |
| `parent` | An existing source node ID or visible generated part ID. Omit it or pass `null` to place the node in world space. |
| `yaw` | Rotation in radians, positive from local +Z towards +X. Defaults to `0`. A child's yaw is relative to its parent's yaw. |
| `tags` | An array of strings. Defaults to `[]`. |

Y points up. A shape's pivot is at the centre of its base. A ball of radius `r` extends from its base to `2r` above it. Rotating a group turns its descendant nodes around the group's pivot.

| `type` | Required properties | Geometry |
| --- | --- | --- |
| `group` | None | A pivot for child nodes. |
| `block` | `size` | A box with full extents `[width, height, depth]`. |
| `cylinder` | `radius`, `height` | An upright cylinder. |
| `ball` | `radius` | A sphere anchored at its bottom. |
| `ramp` | `size` | A wedge rising from local −Z towards +Z. |
| `roof` | `size` | A gable with its ridge parallel to local X. |
| `house` | `size`, `storeys` | A house with the given wall extents and floor count. |
| `grove` | `width`, `depth`, `count` | Trees in a footprint with the given width and depth. |
| `bridge` | `from`, `to`, `width` | A bridge with two local `[x, y, z]` endpoints and a width in metres. |
| `linked-bridge` | `from`, `to`, `width` | Each endpoint is an object such as `{"anchor":"west","offset":[2,1,0]}`. Offsets are local and default to zero. The node itself requires a zero pose and no parent. See [moving a bridge](world.md). |
| `terrain` | `size`, `subdivisions` | A terrain footprint sized `[width, relief, depth]`, with the given subdivision count along each horizontal axis. |
| `street` | `count`, `pitch` | Houses spaced by `pitch` metres along local X. |

## Adjust a compiled part

Each primitive compiles to a part with its node's ID. A generated form produces named parts beneath its node ID. Inspect the compiled parts to find the `id` for an individual part and the `owner` for its source node.

A part object has `id`, `owner`, `at`, `yaw`, `shape`, `colour`, `use` and `tags`. Its pose is in world coordinates. The `shape` object uses the same properties as one of the five primitive forms. Bounds use `lower` and `upper` vectors in world coordinates.

To lift `platform` by 25 centimetres and change its colour, save this object in the world's `touches` list.

```json
{"target":"platform","offset":[0,0.25,0],"tint":"#647588"}
```

`target` is the part ID. `offset` is measured in the generated part's frame, so its horizontal axes turn with the part. It defaults to `[0,0,0]`. Omit `tint` or set it to `null` to use the part's generated colour. `hidden` is a boolean that defaults to `false`. A hidden part keeps its ID for later edits.

## Send a single edit

This edit places the source node `platform` at `[3,0,0]` with a yaw of `0`.

```json
{"op":"move","id":"platform","at":[3,0,0]}
```

| `op` | Payload properties |
| --- | --- |
| `put` | `node`, a complete node object. |
| `remove` | `id`, the source node ID. |
| `move` | `id`, `at` and optional `yaw`, with the same coordinate frame and default as a node. |
| `repaint` | `id`, the source node ID, and `colour`. |
| `retouch` | `target` and optional `offset`, `tint` and `hidden`, with the same defaults as a touch. |
| `clear` | `id`, the part ID whose touch to clear. |
| `reseed` | `seed`, the new world seed. |

## Input checks

Object keys and enum values are case-sensitive. Input rejects unknown or duplicate properties, trailing data and unpaired Unicode surrogates. A JSON value may contain up to 128 nested arrays and objects. A number literal may have up to 1,024 characters. Numbers are read as finite binary64 values. A nonzero literal must retain a nonzero value after conversion. The integer fields `seed`, `storeys`, `count` and `subdivisions` use the range −2,147,483,647 to 2,147,483,647. Compilation checks the allowed dimensions, counts and references in the world.

For Haskell callers, `Ametsuchi.Json.decode` reads the JSON text and `Ametsuchi.Codec.parseWorld` reads the source world. Their error messages give a character position or a property path. Use `encode . worldJson` to write a source world.
