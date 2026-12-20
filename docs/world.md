# Move both ends of a bridge

A player walks down from the orchard on the east bank. The path crosses a river and arrives by a ticket window. Move the crossing thirty metres upstream. Which things should follow it?

```powershell
.\ametsuchi.exe propose examples/crossing.json examples/upstream.json > proposal.json
.\ametsuchi.exe apply examples/crossing.json proposal.json upstream.json
.\ametsuchi.exe review examples/crossing.json crossing.html upstream.json
.\ametsuchi.exe diff examples/crossing.json upstream.json
.\ametsuchi.exe probe examples/crossing.json 0 2 0
.\ametsuchi.exe probe upstream.json 0 2 30
```

Use PowerShell 7 or a shell writing UTF-8. The [source](../examples/crossing.json) keeps the ticket window, boat and orchard in place. The [single edit](../examples/upstream.json) moves the `crossing` pivot. The landing on each bank and the signal attached to the west landing move with it. The span uses two anchors and reaches the two new landings. A hand-painted plank (`span/plank/2`) keeps its golden stripe. This example changes 46 parts. Both probes find the centre of the deck 1.9 metres above the river.

Change just the east landing, for instance to `[7.6,2,5]`. The deck turns and lengthens to meet it. Move it closer to the west bank and the deck shortens. If a shortened deck cannot retain a hand-painted plank, the edit fails with that plank's name. Make a decision about that plank explicitly.

## What has a name?

A `World` stores the seed, source nodes and individual touches. Each node has a stable name and a form. Its pose is expressed in its parent's coordinates, or in world coordinates when there is no parent. A group has a frame but no geometry.

* A primitive's part has the same ID as the source node. References to that ID follow the authored pivot. Moving the node moves its children. A retouch on just the primitive leaves the pivot where it was.
* Generated parts have role names below the node. `inn/roof` has a frame of its own. A child of that frame follows the roof even when the roof has an offset. Hiding that roof requires an explicit decision about its children.
* A linked bridge uses `from` and `to` frames. Its source pose is the identity, with no parent. The compiled frame begins at the first anchor and its +Z points towards the second anchor in the horizontal plane. A child can attach to that frame, to `span/deck` or to a specific plank. The deck's local +Z follows the uphill direction. Planks count from the lower end on a slope.

IDs and tags contain 1–192 characters without spaces, control characters, slash or backslash. The slash is reserved for generated paths. A source can have up to 32,768 nodes, 250,000 expanded parts including hidden parts, 250,000 touches and 64 tags per node. Keep hierarchy depth under 256. [Form dimensions and counts](generator.md) · [JSON reference](format.md)

## Use the build as a value

```haskell
import Ametsuchi.Compile
import Ametsuchi.Types

moveCrossing :: Build -> Either [String] (Build, Delta)
moveCrossing before = do
  after <- apply before [Move "crossing" (Pose (V3 0 0 30) 0)]
  pure (after, difference before after)
```

`compile` resolves frames, checks for cycles and missing anchors, expands the generators, applies part edits, and supplies a spatial index. `apply` first updates the source as one transaction. Only the final world needs to have all its references intact. Use `rebuild` for a new source produced by a Haskell function. Both operations reuse raw outputs of unchanged generators and expose the keys they recomputed through `changedGenerators`. A changed world seed invalidates that cache. Each snapshot has its own lazily built spatial index.

A `revision` is a compact precondition over the canonical serialization of the source. Node and touch array order matters. Use a trusted source and retain the tool version. The revision alone cannot authenticate an author or protect a file from tampering.

`difference` compares visible compiled parts by ID. A changed source can produce an empty part delta. `merge` checks each proposal independently and tries the two orders together. If the resulting sources disagree, make the choice yourself. Even changes that commute can block a view together. Re-run important observations on the merged world.

## Build or invent a form

`Group` and a list of nodes are enough for a new vocabulary in Haskell. Define functions from a neighbourhood's parameters to named nodes. Keep any persistent key tied to a role rather than a global number. [Walk.hs](../examples/Walk.hs) repeats a template along a path. [Harbour.hs](../examples/Harbour.hs) composes a whole town. Emit a version 1 source with `encode . worldJson` for the CLI and other authors. Keep the generating Haskell functions alongside their source parameters. A JSON file stores the resulting forms and their edits, without attempting to reconstruct arbitrary code.
