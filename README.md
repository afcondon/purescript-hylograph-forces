# hylograph-forces

d3-force's forces written in PureScript, with no JavaScript for any
algorithm, held to d3-force 3.0.0 bit for bit and timed beside it; and the
forces the Rust/WASM kernel has that d3 does not, held bit for bit to that
kernel built at 64 bits; and, under `Hylograph.Forces.ThreeD`, d3-force's
seven forces in three dimensions, held bit for bit to d3-force-3d 3.0.6 (see
[Three dimensions](#three-dimensions)). It is the default kernel of
`purescript-hylograph-simulation`. (It began as a spike, under another name; the log
further down is from then.)

Licence: MIT AND ISC. The modules ported from d3-force and d3-quadtree say
so at their heads, and `LICENSE` carries d3's ISC notice; the
three-dimensional modules are ported from d3-force-3d and d3-octree (MIT,
Vasco Asturiano), whose notice `LICENSE` carries too.

The question behind it: can Hylograph stop depending on d3-force without
going to the Rust/WASM kernel? The answer measured here is in
[Results](#results).

## What is in it

| Module | d3 source | What |
|---|---|---|
| `Hylograph.Forces` | `simulation.js` | one `Force` type over all seven, `applyForces`, and `tick` (cool, apply, move) |
| `…Forces.ManyBody` | `manyBody.js` | Barnes-Hut many-body: theta, distanceMin, distanceMax, per-node strength |
| `…Forces.Link` | `link.js` | springs: d3's degree-based strength and bias, per-link distance and strength, iterations |
| `…Forces.Collide` | `collide.js` | circle collisions: per-node radius, strength, iterations |
| `…Forces.Center` | `center.js` | centring |
| `…Forces.Position` | `x.js`, `y.js` | pull towards an x or a y |
| `…Forces.Radial` | `radial.js` | pull towards a circle |
| `…Forces.Tick` | `simulation.js` | alpha decay; velocity decay and position update, honouring `fx` / `fy` |
| `…Forces.Quadtree` | d3-quadtree | the quadtree both tree forces are built on |
| `…Forces.Random` | `lcg.js`, `jiggle.js` | d3's seeded generator and its jiggle |
| `…Forces.Linkage` | `link.js` | links joined to their nodes, by place or by id (d3's error for a missing node) |
| `…Forces.Node` | | the node type, and the package's only foreign code |
| `…Forces.Towards` | kernel | a spring from each node to its own target point |
| `…Forces.RectCollide` | kernel | axis-aligned rectangles pushed apart along the axis of least overlap, or the other axis when both are held on that one; a pinned one is never moved; a filter and pairs by group; optionally a squeezed rectangle goes through |
| `…Forces.Contain` | kernel | keep nodes (circles, rectangles, rounded rectangles) inside a rectangle, circle or convex polygon: soft force, optional hard clamp, region per node |
| `…Forces.Cohesion` | kernel | pull each node toward its group's centroid |
| `…Forces.ManyBody` (`Scope`) | kernel | many-body within groups only, or between groups only |
| `…Forces.Directional` | kernel | keep each link's target a gap beyond its source along an axis: a soft force, and optionally a hard projection that keeps the gap exactly |
| `…Forces.Collide` (`include`, `alphaScaled`) | kernel | a collision that leaves some nodes out, or weakens as the simulation cools |
| `…Forces.Snapshot`, `…Forces.Measure` | kernel | snapshot and restore; kinetic energy, largest displacement, largest acceleration, `settled` |
| `…Forces.Group` | | which group a node is in |

"kernel" means the rule is the one written on the matching `apply_*`
function in [hylograph-force-kernel](https://github.com/afcondon/hylograph-force-kernel)'s `src/forces.rs`.
`…Forces.Tick` also has d3's `initializeNodes` (index, pins, phyllotaxis for
a node with no position) and the cooling step as `ForceEngine.Core` has it.

It fits the loop `Hylograph.ForceEngine.Core` already runs round d3's
functions: nodes are the same records (`x`, `y`, `vx`, `vy`, optionally `fx`,
`fy`), updated in place; a force is initialized against the node array and
then applied once per tick with alpha.

2,899 lines of PureScript, 1,839 of them code (the d3 part was 1,490 and 921). Four lines of JavaScript.

### The foreign code

```js
export const writeVelocity = (node, vx, vy) => { node.vx = vx; node.vy = vy; };
export const writePosition = (node, x, y) => { node.x = x; node.y = y; };
export const writePin = (node, fx, fy) => { node.fx = fx; node.fy = fy; };
export const writeIndex = (node, index) => { node.index = index; };
```

The forces use the first two. `writePin` is for restoring a snapshot and
`writeIndex` for `initializeNodes`.

PureScript can read a record field and cannot assign one, and I found
nothing in package set 80.8.0 that assigns one in place either (`Record.ST`
left the `record` package at 4.0). Everything else, every sum, comparison, square root and draw from
the random source, is PureScript.

## Checking it

```bash
spago build                          # the type check, and ./output
npm install && npm run build:es      # ./output-es, through purs-backend-es
npm run build:kernel                 # the Rust kernel at f64 from its current source, into test/kernel-f64
node test/differential.mjs           # against d3-force and the kernel, bit for bit
                                     #   --output output-es   --quick   --only d3 | kernel
node test/held-axis.mjs              # rectangles held on one axis part along the other
node test/timing.mjs --output output,output-es
node test/timing-new.mjs             # the forces d3 does not have, beside the WASM kernel
node test/differential-3d.mjs        # the 3D kernel against d3-force-3d, bit for bit
                                     #   --output output-es   --quick
node test/timing-3d.mjs --output output,output-es
```

`npm install` brings d3-force 3.0.0 and d3-force-3d 3.0.6 (with
d3-octree 1.1.0), which the scripts read from this
package's own `node_modules`. The kernel half of the test
(`test/kernel-oracle.mjs`) needs the Rust kernel built at 64 bits: clone
[hylograph-force-kernel](https://github.com/afcondon/hylograph-force-kernel),
set `FORCE_KERNEL` to the clone, and `npm run build:kernel` builds it into
`test/kernel-f64` (it needs Rust's `wasm32-unknown-unknown` target and
wasm-pack). Without that the kernel half is skipped, and the script says
so; `--only d3` runs the d3 half alone.

## Results

### Agreement with d3-force

`test/differential.mjs` runs the same nodes, links and settings through
d3-force's functions and through the compiled PureScript and compares `x`,
`y`, `vx`, `vy` of every node after every tick with `Object.is`: no
tolerance, and `-0` is not `+0`.

| Force | Scenarios | Largest | Values compared | Stock `purs` | `purs-backend-es` |
|---|---|---|---|---|---|
| many-body | 352 | 12,000 nodes | 93,696,000 | identical | identical |
| link | 210 | 1,000 | 56,095,200 | identical | identical |
| collide | 212 | 12,000 | 56,299,200 | identical | identical |
| centre | 140 | 1,000 | 37,396,800 | identical | identical |
| x | 140 | 1,000 | 37,396,800 | identical | identical |
| y | 140 | 1,000 | 37,396,800 | identical | identical |
| radial | 140 | 1,000 | 37,396,800 | identical | identical |
| combinations (incl. many-body + link + centre at 10,000) | 352 | 10,000 | 109,492,000 | identical | identical |
| random graphs, fixed seed | 400 | 150 | 34,872,000 | identical | identical |
| against `d3.forceSimulation` | 45 | 1,000 | 19,980,000 | identical | identical |
| `initializeNodes` + links by id, against `d3.forceSimulation` | 6 | 1,000 | 2,006,166 | identical | identical |

2,137 scenarios and 522 million values per backend, and no tick at which any
value differs (re-run in full after the second half was added: nothing
regressed). Almost all of those values are finite: the only `NaN`s are in
the two scenarios that put one node at `NaN` on purpose (the script counts
them).

Every scenario is 300 ticks, except the two with 12,000 nodes on one spot
(3 ticks) and the 10,000-node run with collisions (100). The layouts include all nodes on
one spot, an integer lattice (many nodes exactly coincident, many pairs with
exactly equal x or y), a horizontal line and coincident pairs, so the jiggle
and the draws from the seeded generator are exercised in every force that
has them; the random graphs allow self-links and repeated links, pinned
nodes, a non-zero alpha target and other velocity decays. The last group
uses the real `d3.forceSimulation` as the reference rather than a loop round
d3's force functions.

### Time per tick

run.mjs's graph and forces (ring with chords on d3's spiral; many-body +
link + centre), 300 ticks, Node 22 on an M1 Pro that was never idle (load
average 8 to 50 from other work over the morning; about 10 for the run
below). To survive that, each contender's 300 ticks are timed in blocks of
ten over several interleaved runs and each block counts at its fastest;
d3-force is measured the same way in the same process. The WASM column is
the figure quoted for `wasm-kernel/run.mjs`; two single runs of it on the
same morning gave 0.05 to 0.07, 0.85 to 0.88 and 13.1 to 13.5 ms.

| Nodes | d3-force | this, stock `purs` | this, `purs-backend-es` | Rust/WASM kernel |
|---|---|---|---|---|
| 100 | 0.138 ms | 0.162 ms (1.18×) | 0.094 ms (0.68×) | 0.04 ms |
| 1,000 | 2.73 ms | 2.56 ms (0.94×) | 1.59 ms (0.58×) | 0.8 ms |
| 10,000 | 45.3 ms | 42.0 ms (0.93×) | 28.3 ms (0.62×) | 12 ms |

In brackets, time over d3-force's. Both builds of the port end the 300
ticks with every node where d3-force puts it, to the bit; the timing script
checks.

The collision force alone (radius 3 to 7, with the position update), same
method, three runs:

| Nodes | d3-force | this, stock `purs` | this, `purs-backend-es` |
|---|---|---|---|
| 1,000 | 0.90 ms | 0.98 ms (1.09×) | 0.51 ms (0.57×) |
| 10,000 | 12.8 ms | 15.2 ms (1.19×) | 8.9 ms (0.69×) |

So: under the stock backend the port is level with d3-force (a little
faster on the many-body force that dominates a tick, a little slower on
collisions and at a hundred nodes); under the optimising backend it takes
six tenths of d3-force's time; the WASM kernel takes a little over a quarter
of it.

### Agreement with the Rust kernel

For the forces d3 does not have, the oracle is the Rust kernel built at f64.
Same inputs through both; after every tick `Object.is` on x, y, vx, vy of
every node and on kinetic energy, largest displacement, largest
acceleration and `settled`. Every scenario
also snapshots a third of the way through on both sides, runs to 300 ticks,
restores, runs the same ticks again and must end in the same place.

| Force | Scenarios | Largest | Values compared | Nothing moved in | Stock `purs` | `purs-backend-es` |
|---|---|---|---|---|---|---|
| towards | 210 | 1,000 nodes | 94,004,652 | 8 | identical | identical |
| rectangle collision (with holds, filter, pairs by group, the squeeze, crowded wide boxes) | 902 | 1,000 | 282,376,688 | 216 | identical | identical |
| containment (circles and rectangles) | 840 | 1,000 | 376,018,608 | 185 | identical | identical |
| cohesion | 210 | 1,000 | 94,004,652 | 71 | identical | identical |
| scoped many-body | 490 | 1,000 | 219,344,188 | 91 | identical | identical |
| yielding collide (filter, strength following alpha) | 280 | 1,000 | 125,339,536 | 99 | identical | identical |
| directional (soft) | 210 | 1,000 | 94,004,652 | 39 | identical | identical |
| new and d3 forces combined (with hard directional, and the labels problem) | 675 | 10,000 | 269,298,140 | 68 | identical | identical |
| random graphs, fixed seed, any of twelve kinds of force | 400 | 150 | 61,507,048 | 2 | identical | identical |
| random graphs, fixed seed, the options added 2026-11-18 | 400 | 150 | 62,582,122 | 4 | identical | identical |

4,617 scenarios and 1.68 billion values per backend, none of them `NaN` or
infinite, and no tick at which any value differs. Snapshot and restore, and
the four measures, are checked inside every one of them. The kernel was built
from its source as it stood on 2026-11-18 with the changes described under
"What four demos found" below (uncommitted in the crate at the time of
writing; its last commit was `794aa17`).

Rectangles that stay crowded for a whole run (pulled together, or kept in a
box too small for them) cost a million pairs an iteration at a thousand
nodes; those scenarios run up to 100 nodes, and at a thousand the crowd is
run on the layouts that let it come apart.

The inputs are chosen to be awkward: every node on one spot; an integer
lattice with region edges and polygon vertices on lattice points (nodes
exactly on a boundary and exactly on a vertex); rectangles of zero width
and zero area, both as collision boxes and as regions; a polygon of zero
area and one of two points; a disc smaller than the nodes kept in it; a
rectangle given corner-for-corner backwards; group numbers with gaps, one
group, no groups; a zero axis; pinned nodes fighting a hard region.
"Nothing moved" counts the scenarios where the forces had nothing to do, in
which agreement is no evidence.

Kept out of the inputs, because there the kernel deliberately departs from
d3 and the port follows d3: positions or velocities that are not finite,
`NaN` strengths for many-body, `NaN` targets for x, y and radial.

**No case was found where the Rust departs from its written rule.** Scoped
many-body does depend on order (the random source is drawn from as the
trees are walked): groups in ascending order of their number, each group's
nodes in node order, each over its own quadtree in d3's visiting order; for
"between", the pass over all nodes first. That is the order the Rust
documents and the order used here.

Where the written rule was not enough and the Rust code had to be read:

- `NaN` handling is in helper functions, not in the rules: a `NaN`
  strength, radius or half-extent counts as zero; a link whose gap or
  strength is `NaN` is skipped by the directional constraint.
- Rectangle regions are normalised (corners in either order) by the
  constructor; `project`'s rule assumes `x0 <= x1`.
- A polygon edge of zero length is dropped; only "fewer than three
  vertices or zero area" is written down.
- Rectangle collision's share is written as "1/2 if A_i + A_j = 0"; the
  code is "1/2 unless A_i + A_j > 0", which differs for negative
  half-extents.
- The order of a tick (hard containment after the position update, then
  pins again) and that forces see the alpha from *before* cooling are in
  `lib.rs`'s header, not with the rules. d3 cools first, so the kernel's
  n-th tick runs at d3's (n-1)-th alpha; the test starts the kernel one
  cooling step ahead to line them up.

The five things the kernel gained after the first six (a collision with a
node filter, a collision whose strength follows alpha, `max_acceleration`,
`settled`, and `velocity_retention` as the name of what a velocity keeps)
are ported and in the table above ("yielding collide"; the two measures are
compared after every tick of every scenario).

### What four demos found (2026-11-18)

Three rules changed, in both kernels at once, and the table above is of the
kernels as they now are.

**Rectangle collision** has a filter (`include`) and can be restricted to
pairs within a group or between groups (`pairs`, `group`). It respects pins:
a rectangle held on an axis is never pushed along it, and what overlaps it
takes the whole correction on that axis instead of its share by area. *This
changes what the force does for anyone who had pinned rectangles*: before, a
big label on a small pinned dot was given a sliver of the push it needed and
never cleared the dot.

And it has an answer to the jam (`squeezed: goesThrough`, off by default). A
wide rectangle nearly always overlaps another least vertically, so between
two things that do not give way its pushes cancel and nothing resolves. The
rule: over one application of the force, a rectangle that was pushed both
ways on an axis goes with one side and has the other side's pushes undone;
it goes the way it was already moving, if its velocity is more than a
thousandth of what pushed it, and otherwise with the stronger side. It is
stated in full at the top of `RectCollide.purs`.

That rule was arrived at by trying the alternatives on the problem that
found the jam, 180 labelled nations in a scatterplot, on a plain-JavaScript
copy of the force that reproduced this one to the digit:

- *Push the cancelled part sideways, away from whatever is squeezing* (the
  suggestion that came with the report). It frees a label caught between
  two dots, and then never rests: in a packed column every label is
  squeezed a little, every label is pushed sideways a little, and the
  picture boils. Labels in a pocket of dots too small for them go round in
  it for ever.
- *The same, but only where the squeeze is backed by something held*
  (through a chain of rectangles, to a fixed point). Shorter leaders, and
  it leaves ten to forty pairs overlapping at rest.
- *Push along the line between centres, just far enough to clear*: labels
  are left standing on dots (twelve to twenty of them), and it does not
  rest either. *Take the largest push on each side instead of the sum*
  changes little. (Choosing the axis by overlap relative to extent was not
  tried.)
- *Go through, the direction chosen by comparing the two sides only*: it
  turns round as soon as it is deeper into the weaker side, and sits.
- *Go through, the way it is already moving* (this rule): every one of the
  four years comes to rest with no rectangle overlapping any other or any
  dot, from every setting tried. The threshold on the velocity is there
  because a velocity of 1e-13 left over from a movement long finished, or
  the last of a pull, would otherwise choose the direction, and can choose
  the side that is only touching: the rectangle then stands still on the
  dot for hundreds of ticks.

Its price is that it resolves a crowd by walking rectangles out of it: they
end further from where they started than a placement that looked for the
nearest gap would put them (see the labels demo's figures, in
`purescript-hylograph-demos/force-labels`), and under a force that keeps
pressing it does not hold at all. It is a finisher for when the pulls have
cooled, not a constraint to lean on.

**Containment** keeps a rectangle inside by its half-extents (`halfWidth`,
`halfHeight`), as well as a circle by its radius: exactly, for a rectangular
or polygonal region; by the circle round the rectangle, for a circular one.
With half-extents of zero the arithmetic is what it was, to the bit.

**The directional constraint** can be hard (`hard: true`): after the nodes
have moved, each link short of its gap has its target moved along the axis
by the shortfall (its source back, if the target is pinned along the axis
and the source is not), in passes, until one moves nothing. Asked for 78 px
as a force, it had kept as little as 46; hard, the gap asked for is the gap
kept, to the rounding of one addition. The soft force is unchanged.

`Forces.constrain` now runs the hard directional constraints with the hard
containments, in the order the forces are listed, before the pins.

One thing the optimising backend found: the reach of a rectangle towards a
polygon's edge was first written `r + (|n.x| * w + |n.y| * h)`, and
`purs-backend-es` prints a sum of sums without its brackets, which is a
different rounding (two random graphs in 400 differed in the last digit).
The rule is now `(r + |n.x| * w) + |n.y| * h` in both kernels, which no
backend can regroup. It is the third time that backend has reordered
arithmetic here; see the traps below.

The timings in the next table were measured before these changes and have
not been taken again.

### Time per tick, the forces d3 does not have

Each force alone with the position update, run.mjs's graph, first 100
ticks, three interleaved runs, each block of ten ticks at its fastest; the
WASM kernel is the shipped f32 build. Two differential runs were going on
the same machine at the time.

ms per tick at 100 / 1,000 / 10,000 nodes:

| Force | WASM kernel (f32) | this, stock `purs` | this, `purs-backend-es` |
|---|---|---|---|
| towards | 0.002 / 0.009 / 0.07 | 0.005 / 0.05 / 0.47 | 0.001 / 0.012 / 0.11 |
| rectangle collision | 0.02 / 0.44 / 5.6 | 0.09 / 1.4 / 22 | 0.06 / 0.88 / 16 |
| containment (disc, soft + hard) | 0.002 / 0.018 / 0.18 | 0.02 / 0.15 / 1.6 | 0.007 / 0.06 / 0.71 |
| cohesion (8 groups) | 0.002 / 0.019 / 0.19 | 0.01 / 0.08 / 0.88 | 0.003 / 0.03 / 0.35 |
| many-body within 8 groups | 0.02 / 0.52 / 7.7 | 0.12 / 1.9 / 30 | 0.06 / 1.0 / 18 |
| many-body between 8 groups | 0.06 / 1.25 / 18 | 0.30 / 4.5 / 69 | 0.16 / 2.6 / 48 |
| directional | 0.002 / 0.02 / 0.20 | 0.007 / 0.08 / 0.72 | 0.006 / 0.04 / 0.41 |
| all seven together | 0.18 / 3.1 / 43 | 0.95 / 16 / 220 | 0.58 / 9.7 / 145 |

The WASM kernel is 2 to 4 times faster than the port under the optimising
backend, and 4 to 9 times faster than it under the stock backend. None of these loops has had the attention the
many-body walk had in the first half; rectangle collision in particular
sorts a list per node.

## Three dimensions

`Hylograph.Forces.ThreeD` is d3-force's seven forces in three dimensions,
ported from **d3-force-3d 3.0.6** (vasturiano's generalisation of d3-force
to 1, 2 or 3 dimensions) at `numDimensions(3)`, over **d3-octree 1.1.0**. It
sits beside the two-dimensional kernel and changes nothing in it: no 2D
module was edited, and the 2D differential gives the same result as before.

| Module | d3-force-3d source | What |
|---|---|---|
| `Hylograph.Forces.ThreeD` | `simulation.js` | one `Force` type over the eight below, `applyForces`, `tick` (cool, apply, move) |
| `…ThreeD.ManyBody` | `manyBody.js` | Barnes-Hut over the octree: theta, distanceMin, distanceMax, per-node strength |
| `…ThreeD.Link` | `link.js` | springs: degree-based strength and bias, per-link distance and strength, iterations |
| `…ThreeD.Collide` | `collide.js` | sphere collisions: per-node radius, strength, iterations |
| `…ThreeD.Center` | `center.js` | centring |
| `…ThreeD.Position` | `x.js`, `y.js`, `z.js` | pull towards an x, a y or a z |
| `…ThreeD.Radial` | `radial.js` | pull towards a sphere |
| `…ThreeD.Tick` | `simulation.js` | the position update honouring `fx`, `fy`, `fz`; `initializeNodes` |
| `…ThreeD.Octree` | d3-octree | the octree both tree forces are built on |
| `…ThreeD.Node` | | the node type (`x y z vx vy vz`, optional `fx fy fz`) and its writes |

Shared with the 2D kernel, because they have no dimension: the random
source (`Hylograph.Forces.Random`: d3-force-3d's `lcg.js` and `jiggle.js` are
d3-force's), the cooling step (`Tick.cool`, `defaultAlphaDecay`,
`defaultVelocityRetention`), and links joined to nodes by place or by id with
their degrees and bias (`Hylograph.Forces.Linkage`; a 3D node is a 2D node
with `z` and `vz` besides). The many-body and collide modules have the 2D
ones' shape (tree built without mutation, threaded into a chain, a
stackless pure walk) and none of their code; the eight octants make the
pieces wider, not different. 1,742 lines of PureScript, 1,137 of them code (lines that are neither blank nor comment).

The foreign code is `ThreeD/Node.js`, the 2D file's four assignments with a
third coordinate, and one line more: `ThreeD/Tick.js` binds `Math.cbrt`,
which d3-force-3d's initial placement calls and which the `numbers`
package does not bind (`pow x (1/3)` is a different number). It is a
primitive bound exactly as `Data.Number` binds `sqrt`, `sin` and `cos`, not
an algorithm, but it is the one foreign line that is not a write to a node.

### Agreement with d3-force-3d

`test/differential-3d.mjs` is `test/differential.mjs` in three dimensions:
the same nodes, links and settings through d3-force-3d's own functions
(initialized with `numDimensions` 3) and through the compiled PureScript,
`Object.is` on `x`, `y`, `z`, `vx`, `vy`, `vz` of every node after every
tick, no tolerance. Layouts: d3-force-3d's own spherical spiral, a scattered
cube, every node on one spot (at the origin and elsewhere), an integer
lattice (many nodes exactly coincident, many pairs equal on one or two
axes), a line along x, the diagonal, a plane (the last three make flat and
one-cell-wide octree cubes), and coincident pairs. Each force alone, still
and moving; six combinations, with and without pinned nodes (`fx`, `fy`,
`fz` independently); per-node and per-link parameters; 400 random graphs
(any subset of the eight forces in any order, self-links and repeated
links, pins, alpha targets, other velocity decays); nodes with `x`, `z` or
`y` and `z` at `NaN`; a node at `NaN` with strength zero, which exerts
nothing but still shapes the octree; 10,000 nodes for many-body, link and
two combinations; 12,000 nodes on one spot for many-body and collide. The
last two groups use the real `forceSimulation` as the reference:
`forceSimulation(nodes).numDimensions(3)`, and, for `initializeNodes` with
links by id, `forceSimulation(nodes, 3)`.

| Group | Scenarios | Largest | Values compared | Not finite | Stock `purs` | `purs-backend-es` |
|---|---|---|---|---|---|---|
| many-body | 475 | 12,000 nodes | 203,662,800 | 411,402 | identical | identical |
| link | 274 | 10,000 | 126,453,600 | 1,200 | identical | identical |
| collide | 274 | 12,000 | 108,669,600 | 1,200 | identical | identical |
| centre | 183 | 1,000 | 72,392,400 | 1,200 | identical | identical |
| x | 180 | 1,000 | 72,122,400 | 0 | identical | identical |
| y | 180 | 1,000 | 72,122,400 | 0 | identical | identical |
| z | 183 | 1,000 | 72,392,400 | 1,800 | identical | identical |
| radial | 183 | 1,000 | 72,392,400 | 1,200 | identical | identical |
| combinations (incl. 10,000 nodes) | 542 | 10,000 | 240,367,200 | 0 | identical | identical |
| random graphs, fixed seed | 400 | 150 | 55,762,200 | 0 | identical | identical |
| against `forceSimulation(...).numDimensions(3)` | 72 | 1,000 | 47,952,000 | 0 | identical | identical |
| `initializeNodes` + links by id, against `forceSimulation(nodes, 3)` | 6 | 1,000 | 2,808,632 | 0 | identical | identical |

2,952 scenarios and 1.147 billion values per backend, and no tick at which
any value differs. Every scenario is 300 ticks except the 12,000-node heaps
(3 ticks), the many-body + link + centre + collide run at 10,000 (100) and
the heap with a `NaN` node of strength zero (30). The full run takes 44
minutes per backend on an M1 Pro; `--quick` (sizes 2, 10, 100; 60 random
graphs) about two.

The `NaN` values are those of the scenarios that put a node at `NaN` on
purpose (in d3-force-3d the `NaN` spreads: on the heap it reaches every
node). The quick run also passed with the compiled `sqrt(4 / 8)` of the
many-body force changed to 1 (163 scenarios differ, at tick 0), and with
the `|| 0` of the radial and centring forces taken out (both differ in the
`NaN` scenarios), so the test does see these rules.

### Where d3-force-3d is more than d3-force with a third coordinate

- **Many-body scales clusters by depth.** `accumulate` multiplies the summed
  strength of every cube with octants by `Math.sqrt(4 / numChildren)`, which
  is 1 for a quadtree and `sqrt(1/2)` for an octree, at every level. A far
  cluster therefore pulls with less than the sum of its nodes' strengths,
  less the further it is from the leaves.
- **`|| 0` where d3-force has none.** Many-body reads a child's centre as
  `q.x || 0`; centring sums `node.x || 0` and moves an axis only `if (sx)`
  (so a `NaN` or zero shift moves nothing, and a `-0` coordinate stays
  `-0`); radial reads `(node.y || 0)` and `(node.z || 0)`, though not x.
- **d3-octree puts a node at `NaN` into the tree.** `addAll` keeps
  coordinates in `Float64Array`s and skips a point with a `NaN` coordinate
  when filling them, so its slots stay 0: it is left out of the extent and
  then inserted at (0, 0, 0). (d3-quadtree's arrays leave `undefined`, and
  the point is dropped.) Where it is the leaf a later point meets, its own
  `NaN` coordinates are read again, so where it ends up depends on
  insertion order. `ThreeD.Octree` builds the tree top-down as the 2D one
  does when every point is valid, and point by point, as d3-octree does,
  when one is not.
- **Initial placement** is a spherical spiral: radius `10 * Math.cbrt(0.5 +
  i)`, two angles (the golden angle, and `Math.PI * 20 / (9 +
  Math.sqrt(221))`), and a node missing any of x, y, z is placed whole,
  losing the coordinate it had. `ThreeD.Tick.initialAngleYaw` is a value of
  its own for the reason `initialAngle` is in 2D.
- **`numDimensions(3)` on a running simulation re-initializes the forces
  but not the nodes**: nodes without a position keep the flat spiral's
  place and no z. Give the dimension to the constructor,
  `forceSimulation(nodes, 3)`, for the 3D placement; the test does both.

The octree is otherwise d3-quadtree with a third axis: octant index `deep
<< 2 | bottom << 1 | right`, visited in that order; the extent a cube
grown from the unit cube at the floor of the minimum, its side measured
on x alone (`x1 - x0 || 1`).

### Time per tick, three dimensions

`test/timing-3d.mjs`, the method of `test/timing.mjs` in three dimensions:
run.mjs's ring with chords, laid out on d3-force-3d's spherical spiral;
many-body + link + centre; 300 ticks timed in blocks of ten over three
interleaved runs, each block at its fastest; d3-force-3d's functions run the
same way in the same process (Node 22, M1 Pro, load average about 5 from
other work, 2026-11-19, after the full differential runs had finished).

| Nodes | d3-force-3d | this, stock `purs` | this, `purs-backend-es` |
|---|---|---|---|
| 100 | 0.222 ms | 0.204 ms (0.92×) | 0.123 ms (0.56×) |
| 1,000 | 5.51 ms | 3.92 ms (0.71×) | 2.57 ms (0.47×) |
| 10,000 | 88.3 ms | 63.7 ms (0.72×) | 42.3 ms (0.48×) |

Collisions alone (radius 3 to 7, with the position update), same method:

| Nodes | d3-force-3d | this, stock `purs` | this, `purs-backend-es` |
|---|---|---|---|
| 1,000 | 3.19 ms | 2.18 ms (0.68×) | 1.26 ms (0.39×) |
| 10,000 | 44.4 ms | 36.6 ms (0.83×) | 20.8 ms (0.47×) |

Every contender ended its 300 ticks with every node where d3-force-3d put
it, to the bit (the script checks). The port is relatively faster in three
dimensions than in two; one likely reason, not measured, is that
d3-force-3d's `apply` builds an array per visited cube
(`[arg1, arg2, arg3][nDim-1]`, and six arguments into an array in
collide) and tests `nDim` at every step, where the port has neither.

### Not done in three dimensions

- The six forces d3 does not have (towards, rectangle collision,
  containment, cohesion, scoped many-body, directional), snapshots and
  measures, and `constrain`: the 3D `tick` is d3-force-3d's, cool, apply,
  move.
- One and two dimensions of d3-force-3d (at two it is d3-force, which the
  2D kernel is).
- `hylograph-simulation` does not use the 3D kernel yet, and there is no
  Rust kernel to hold it to.
- No optimisation pass beyond the 2D kernel's lessons applied as written.

## How it is built, and why

**The tree is built without mutation.** d3 inserts points one at a time into
a mutable quadtree. `Quadtree.build` deals the points into quarters from the
top down, which arrives at the same tree: d3 splits a square exactly when a
second location lands in it, so the shape does not depend on insertion order.
The two things that do depend on it are kept: a leaf's coincident points run
newest first, and the extent grows from the unit square at the floor of the
smallest coordinates.

**The walk has no stack.** Each tree force turns the tree into a chain of
squares in d3's visiting order, where every square knows the square to go to
if it has to be opened and the one to go to when it is done with. d3's
"visit, and skip the children if the callback returns true" becomes a
tail-recursive function that follows one pointer or the other, and both
backends compile that to a `while` loop over local variables. Building the
chain is also where d3's `visitAfter` pass (summed strength and centre for
many-body, largest radius for collide) is done.

**The walks are pure.** The random source is a seed threaded through the
loop, so a many-body walk is a function from a node and the chain to a new
velocity. A collide walk returns the node's new velocity and the new
velocities of the nodes it pushed; that is the same as d3 writing them as it
goes, because a walk meets each other node once and never reads back what it
changed.

**Nodes are mutable behind the type system's back,** so two rules are kept
and can be checked in the generated JavaScript. A mutable field is read
where its value is used, in the arguments of the write that replaces it or
inside a pure function that returns before anything is written. And reading
the nodes is part of the effect: `apply force alpha` builds nothing until
the effect runs. (The first version let-bound the tree outside the effect,
and both backends duly built it when the application was described rather
than when it ran.)

**Records, not arrays.** This is the main thing the spike found out. The
stock compiler emits a native field read for a record or a constructor, but
every array read is a call to `Data.Array.unsafeIndex`: curried, through a
library function whose one indexing instruction is shared with every other
array read in the program. So the hot structures are constructors with positional fields and
the hot loop touches no array at all. Typed arrays were ruled out sooner:
the `arraybuffer` package can copy an array in or fill a range, but has no
plain store of one element.

## Optimisation log

Ratios are time per tick over d3-force's in the same process, 10,000 nodes,
many-body + link + centre, first 100 ticks; lower is better.

| Step | stock | purs-backend-es |
|---|---|---|
| 1. Straightforward port: tree as an ADT, chain of clusters holding a record each, curried walk | 1.07 | 0.58 |
| 2. Tried: the chain as columns (struct of arrays, read by `unsafeIndex`). Not kept | 1.39 | 0.55 |
| 3. Cluster fields in the constructor instead of a record inside it; walk taken as `Fn9` | 0.89 | 0.58 |
| 4. Walk loop cut down to its three common cases, the rest handed to two helpers; `thread` and `cell` as `Fn4` / `Fn6`; the parent's sums as scalars rather than four records | 0.83 | 0.51 |
| 5. Same treatment for collide, link (no thunk per link in the common case), integrate (two null tests per node, not four) | see below | see below |
| 6. Collide walk split in two: `seek`, a loop whose only variable is the place in the chain, finds the next overlapping leaf; the outer loop runs once per collision | see below | see below |

Steps 5 and 6, each force alone at 10,000 nodes (with the position update),
ms per tick, first 100 ticks: collide 22.1 → 17.0 → 15.2 stock and 11.0 →
8.5 es, where step 6 changed nothing (d3 12.9); link 1.02 → 0.75 and 0.54 → 0.44 (d3 0.29); centre
0.83 → 0.66 and 0.24 → 0.14 (d3 0.07).

What the steps showed:

- **Step 2** was the surprise. Flat columns were meant to be the fast
  layout; under the optimising backend, where `unsafeIndex` is a bare
  `xs[i]`, they bought 4% in all (the walk itself 16%, less the cost of
  filling the columns), and under the stock backend they cost 30%. The walk
  is not waiting on memory: at about 90 squares visited per node it spends
  its time on the two divisions d3's arithmetic requires and on a branch
  that cannot be predicted.
- **Step 3** is the stock backend's one large gain: a record inside a
  constructor is a second object behind a second pointer, and nine curried
  arguments are nine closures per node.
- **Steps 4 and 6**: the stock backend compiles a tail-recursive loop as a
  function called once per turn, which copies every loop variable back to
  the enclosing scope on every turn, and V8 only inlines that function
  while it is small. So a stock-backend loop wants a small body and few
  variables. The optimising backend's loops do not care.
- **purs-backend-es** turns `STRef`s into `let`, `foreachE` into `for … of`,
  `Ref` reads and writes into field accesses, and uncurries what it can.
  It is worth about 1.5× over the stock backend on this code with no change
  to the source. One trap: it folds a recursive
  `if … then recurse else false` into `&&` and then does not make it a loop,
  so a function that was stack-safe under the stock backend overflowed at
  twelve thousand coincident nodes. `Quadtree.elsewhere` is written to avoid
  that, and the differential test now has that scenario.
- **Not done**: the tree build still allocates a list cell per point per
  level, and garbage collection is 11 to 14% of a tick. The cheap forces
  (link, centre, x, y, radial) are 2 to 10 times slower than d3 per node
  under the stock backend, because `foreachE` calls a closure per element;
  they are a few percent of a tick beside many-body.

### A second trap in the optimising backend

`purs-backend-es` treats multiplication of `Number`s as associative. It
compiled `toNumber index * (pi * (3.0 - sqrt 5.0))` as
`index * 3.141592653589793 * (3.0 - sqrt(5.0))`, which is a different
number, and d3's phyllotaxis placement came out wrong in the thirteenth
digit under that backend only. The differential test caught it; the fix is
to give the inner product a name of its own (`Tick.initialAngle`), as d3
does. No other expression in the package has the shape `a * (b * c)` or
`a + (b + c)`, and both backends pass the whole test, but anything added
later is exposed to it.

## Where it departs from d3

- A node's index is its place in the array (what `d3.forceSimulation` sets
  `node.index` to); the `index` field is written by `initializeNodes` and
  not read by the forces.
- Accessors (`strength`, `radius`, `distance`, …) take the node or link
  only, not d3's `(d, i, data)`.
- Links name their nodes by place (`Link.initialize`: a link naming a place
  outside the array is dropped) or by id (`Link.initializeById`: d3's
  `node not found: <id>` as a `Left`, where d3 throws).
- Like d3, the collision force looks only at the newest of several nodes at
  exactly the same place.

## In hylograph-simulation

This is the default kernel of `purescript-hylograph-simulation` (a path
dependency there until this package is published): its
`Hylograph.ForceEngine.Core` wraps a `Force` as a recipe and a handle, and
`Hylograph.ForceEngine.Setup.recipe` turns each force of a `Setup` into one.
That library's `test/engine-parity.mjs` holds this kernel and the WASM kernel
to each other through the one `Setup` vocabulary, and its README has the
timings through its own loop.
