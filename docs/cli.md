# Working with worlds from a terminal

Use `ametsuchi` on PATH, `.\ametsuchi.exe` in the unpacked Windows directory, or `cabal run ametsuchi --offline --` from a source checkout. Run `ametsuchi --help` for the command list. Files and streams use UTF-8. On Windows use PowerShell 7 for redirection. Output paths must be new files inside existing directories. Give simultaneous writers different paths. Most queries emit a single JSON value. A failed command exits with nonzero status and an error on stderr.

## Find an object, check its surroundings and change it

```sh
ametsuchi inspect examples/harbour.json
ametsuchi inspect examples/harbour.json inn/front/0/left/glass
ametsuchi query examples/harbour.json examples/near-lamp.json
ametsuchi probe examples/harbour.json -3 2 3
ametsuchi sight examples/harbour.json 21 9 15 21 9 4
ametsuchi propose examples/harbour.json examples/paint.json > tint.json
ametsuchi apply examples/harbour.json tint.json town.json
ametsuchi diff examples/harbour.json town.json
ametsuchi review examples/harbour.json compare.html town.json
```

* `inspect WORLD [ID]` reports source nodes, or the requested part's authoring node, ancestry, pose, bounds and touch. Summaries and lists of part IDs show at most 100 entries.
* `query WORLD BOX.json` reads `lower`, `upper`, optional `tag`, `offset` and `limit` (default 100, maximum 1,000). It tests world-space bounding boxes. Follow `nextOffset` until it is null.
* `probe WORLD X Y Z` reports surfaces at X,Z, the highest solid support at or below Y and solids containing the point. `sight WORLD X Y Z X Y Z` reports the first blocking part on a segment, with position and owner. Solids and scenic geometry can block a sightline. Triggers are ignored.
* `audit WORLD REQUEST.json [OTHER]` checks named support and standing room at specified samples. Add a second world to compare revisions. [Check a path](audit.md).
* `trail WORLD STEPS.json [OTHER]` deposits ordered steps on solid block tops in the first world and projects the live marks into the second. [Move a crate](trails.md).
* `wind WORLD SECONDS X Y Z` samples the example wind field with the world's seed and the default sun direction. For wind around buildings, compose your own field using [buildingLee](field.md).
* `mcp WORLD` serves six [MCP tools](mcp.md) over stdio for one preloaded world. All previews are in memory.

## Propose, compare and adopt

`propose` accepts `{"edits":[...]}` and checks an optional `revision`. It returns the base `revision`, `edits`, `newRevision`, the compiled part `delta` and the resulting source `world`. Feed that response to `apply`. You can also supply a browser download containing just the base revision and edits. `apply` rebuilds from the supplied edits, always checks the base revision and verifies the predicted revision if provided. It never copies the embedded world blindly.

To combine independent changes, use `ametsuchi merge WORLD LEFT.json RIGHT.json NEW.json` with proposals against the same revision. A conflict, stale proposal, missing attachment or unresolved touch stops the command. [Move a bridge and follow the changes](world.md) · [Edit operations](format.md)

`diff WORLD OTHER` gives total counts and up to 100 IDs per change kind. `review WORLD OUT.html [OTHER]` embeds one or two worlds in an offline review. Append `#part=inn%2Froof` to the review URL to point another author at a particular roof. The file contains the source worlds, so share it only with the intended readers. [Review controls](review.md)

## Ask for an experience

`solve`, `baseline` and `witness` work with the supplied train experiment. `trace WORLD REQUEST.json` tests a path in any compiled world. `search WORLD REQUEST.json` tries combinations of proposed edits and routes, returning matching observations and replay inputs. [Guide and example requests](experience.md)

## Export

```sh
ametsuchi plan examples/harbour.json map.svg
ametsuchi gltf examples/harbour.json town.gltf
ametsuchi obj examples/harbour.json town.obj
ametsuchi cliff headland.obj
```

The first three commands export the visible parts. The final command extracts an independent [sea cliff with a tunnel](landform.md) as a closed mesh. [Export details](export.md)

Use a single dash in place of one input file to read JSON from stdin. The MCP server reserves stdin for messages and needs a named world file.
