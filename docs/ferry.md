# Follow a ferry from one chart to the next

Run [Ferry.hs](../examples/Ferry.hs) from the source tree.

```sh
runghc -XGHC2021 -isrc examples/Ferry.hs
```

The ferry leaves Cove at station 1023.5. Half a second later it arrives at station −5.5 in Pier. Cove ends at 1024 and Pier begins at −6. The deck moved one metre. The first line prints that distance and the passenger's velocity in metres per second.

```text
(1.0,(0.0,0.0,2.0))
(-1.682941969615793,0.0)
```

The second line compares two ways to measure a wave. The water falls by about 0.84 m beside a fixed post in half a second. The passenger moving with the wave sees no change in height.

## Transfer the whole step

Use `Ametsuchi.Atlas.Seam` for charts that share axes and units. X is across, Y is up and Z measures distance along the route. `pair atlas a b` requires that B immediately follow A in travel order. Use `inverse` on the way back. `pairAt` accepts matching landmarks on two local surveys, including auxiliary sheets. The caller checks the landmarks and decides which neighbouring stops share terrain.

1. Express the old foot, camera and deck in the receiving frame with `point` and `surface`. For Z alone, use `station`. These functions work on either side of the cut. They subtract the nearby landmark before adding the destination landmark.
2. Leave velocity, orientation, the deck key and the local foot coordinates alone. Call `Surface.follow` with both decks in the same frame. Subtracting positions on different charts would manufacture a large impulse.
3. Use `arrival` for ownership of a proposed station. The forward side owns the cut. A tiny backward overrun can round onto an excluded endpoint. Only in that case does the result move to its representable predecessor. A step that has not crossed, a non-finite input or an unrepresentable result gives `Nothing`. Check the destination extent before accepting the step. Handle additional crossings in order.

`layout` concatenates each stop's continuous local span in travel order, starting at zero. Provide a single increasing coordinate for any stop with multiple surveys. `project` draws both ends, so adjacent strokes meet. `unproject` gives each shared endpoint to the next stop and excludes the final exit. Use Double for long itineraries. The constructor rejects a span if its endpoints collapse together in the chosen precision. Floating-point translations are reversible up to rounding.

## Land on a moving sheet

`Ametsuchi.Surface.Ride.step h t0 t1 p q` calls the same `h time x z` that places the visible surface. Positive gaps mean the foot is above the sheet. `lands penetration separation` tests the two gaps with explicit tolerances in metres. For bounded regions use `stepMaybe` and return `Nothing` off the sheet. Check the footprint, the identity of the sheet, continued support and jump intent in the controller.

The average vertical rate `rise` includes motion along the slope. For the instantaneous rate, supply the world horizontal velocity, height, upward normal and material velocity to `tangentRise`. It solves the condition that the foot's velocity relative to the surface has zero component along the normal. A travelling crest alone does not carry the passenger horizontally. Track the same deck point or material coordinates when the surface should carry the rider.

Two sampled heights cannot rule out a missed crest. For a foot at height 0.5 above the datum and a sheet at `sin(pi*t)^2`, both ends of the second are clear. The half-second sample catches the wave. Split steps according to the motion, or use a bounded continuous solver if missing any crossing is unacceptable. [Tests](../test/SeamTests.hs) cover this case, reverse rounding and tangential speed with material drift.

## Design references

- [Chris Thorne on floating origins](https://doi.org/10.1109/CW.2005.94) explains the loss of precision far from the origin. Here the reference points are authored landmarks. [Valve's account of Portal](https://www.gamedeveloper.com/design/thinking-with-portals-creating-valve-s-new-ip) motivated testing the passenger and the supporting object together.
- [Mark Finch on water in Uru](https://developer.nvidia.com/gpugems/gpugems/part-i-natural-effects/chapter-1-effective-water-simulation-physical-models) derives surface orientation from a height function. [Wave Particles](https://cemyuksel.com/research/waveparticles/waveparticles.pdf) uses a shared field for visible waves and interactions. The library accepts the author's field and leaves the wave model open.
- [Real-Time Triangle-SDF Continuous Collision Detection](https://www.alexandremercieraubin.com/Work/papers/RealTimeTriSDFCCD/) treats the first instant of contact as part of the geometric problem. The two-sample foot test makes the narrower guarantee demonstrated above.
