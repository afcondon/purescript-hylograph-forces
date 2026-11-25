// Rectangle collision with a held axis: does a pair that cannot move along
// its axis of least overlap come apart along the other one?
//
//   node test/held-axis.mjs [--output output|output-es]
//
// Found 2026-11-22: two wide boxes on one rank, both held in y, overlap
// least in y, and were never separated. Each check below prints its name
// and passes or fails; the exit code is the number of failures.
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const at = process.argv.indexOf('--output');
const outputDirectory = at < 0 ? 'output' : process.argv[at + 1];
const compiled = (module) => import(pathToFileURL(join(here, '..', outputDirectory, module, 'index.js')));
const Pure = await compiled('Hylograph.Forces');
const PureRect = await compiled('Hylograph.Forces.RectCollide');
const PureNode = await compiled('Hylograph.Forces.Node');
const PureGroup = await compiled('Hylograph.Forces.Group');

const always = (value) => () => value;
const wide = { halfWidth: always(40), halfHeight: always(5) };

const collide = (nodes, { heldX = PureNode.pinnedX, heldY = PureNode.pinnedY, iterations = 1, through = false } = {}) =>
  Pure.rectCollide({
    ...wide, strength: 1, iterations, include: always(true), pairs: PureRect.everyPair, group: always(PureGroup.ungrouped),
    heldX, heldY, squeezed: through ? PureRect.goesThrough : PureRect.staysPut,
  })(nodes);

const run = (nodes, options, ticks = 100) => {
  const forces = [collide(nodes, options)];
  let alpha = 1;
  for (let t = 0; t < ticks; t++) alpha = Pure.tick(Pure.defaultSettings)(forces)(nodes)(alpha)();
  return nodes;
};

const once = (nodes, options) => {
  Pure.applyForce(1)(collide(nodes, options))();
  return nodes;
};

const overlaps = (a, b) => 80 - Math.abs(a.x - b.x) > 1e-9 && 10 - Math.abs(a.y - b.y) > 1e-9;
const node = (index, x, y, pins = {}) => ({ index, x, y, vx: 0, vy: 0, fx: null, fy: null, ...pins });

let failures = 0;
const check = (name, ok, detail) => {
  console.log(`${ok ? 'pass' : 'FAIL'}  ${name}${ok ? '' : `: ${detail}`}`);
  if (!ok) failures++;
};

// The bug: both held in y by pins, on one rank.
{
  const [a, b] = run([node(0, 0, 0, { fy: 0 }), node(1, 10, 0, { fy: 0 })], {});
  check('two wide boxes on one rank, pinned in y, come apart in x', !overlaps(a, b) && a.y === 0 && b.y === 0, JSON.stringify({ a, b }));
}

// The same, held by the config's predicate rather than by a pin; their y
// must not be pushed.
{
  const [a, b] = run([node(0, 0, 2), node(1, 10, 3)], { heldY: always(true) });
  check('two wide boxes held in y by the predicate come apart in x', !overlaps(a, b) && a.y === 2 && b.y === 3, JSON.stringify({ a, b }));
}

// The same with the squeeze option, and with several iterations.
{
  const [a, b] = run([node(0, 0, 0, { fy: 0 }), node(1, 10, 0, { fy: 0 })], { through: true, iterations: 3 });
  check('the same with goesThrough and three iterations', !overlaps(a, b), JSON.stringify({ a, b }));
}

// Three in a row on one rank.
{
  const nodes = run([node(0, 0, 0, { fy: 0 }), node(1, 5, 0, { fy: 0 }), node(2, 10, 0, { fy: 0 })], {}, 300);
  const any = nodes.some((p, i) => nodes.some((q, j) => i < j && overlaps(p, q)));
  check('three wide boxes on one rank, pinned in y, come apart in x', !any, JSON.stringify(nodes));
}

// One push, the free axis: both held in y, each takes half of the x overlap
// (equal areas), away from the other.
{
  const [a, b] = once([node(0, 0, 0, { fy: 0 }), node(1, 10, 0, { fy: 0 })], {});
  check('one push along x when both are held in y', a.vx === -35 && b.vx === 35 && a.vy === 0 && b.vy === 0, JSON.stringify({ a, b }));
}

// Unchanged: nothing held, the push is along the axis of least overlap.
{
  const [a, b] = once([node(0, 0, 0), node(1, 10, 1)], {});
  check('nothing held: pushed along y, the axis of least overlap', a.vx === 0 && b.vx === 0 && a.vy === -4.5 && b.vy === 4.5, JSON.stringify({ a, b }));
}

// Unchanged: only one of the pair held in y; the other takes the whole
// correction along y, and nothing moves in x.
{
  const [a, b] = once([node(0, 0, 0, { fy: 0 }), node(1, 10, 1)], {});
  check('one held in y: the other takes all of it along y', a.vx === 0 && a.vy === 0 && b.vx === 0 && b.vy === 9, JSON.stringify({ a, b }));
}

// Both held on both axes: nothing to do.
{
  const [a, b] = once([node(0, 0, 0), node(1, 10, 0)], { heldX: always(true), heldY: always(true) });
  check('both held on both axes: no push', a.vx === 0 && a.vy === 0 && b.vx === 0 && b.vy === 0, JSON.stringify({ a, b }));
}

// Both held in x, least overlap in x: pushed along y instead.
{
  const tall = (nodes) => Pure.rectCollide({
    halfWidth: always(5), halfHeight: always(40), strength: 1, iterations: 1, include: always(true), pairs: PureRect.everyPair,
    group: always(PureGroup.ungrouped), heldX: always(true), heldY: always(false), squeezed: PureRect.staysPut,
  })(nodes);
  const nodes = [node(0, 0, 0), node(1, 0, 10)];
  Pure.applyForce(1)(tall(nodes))();
  const [a, b] = nodes;
  check('two tall boxes in one column, held in x: one push along y', a.vx === 0 && b.vx === 0 && a.vy === -35 && b.vy === 35, JSON.stringify({ a, b }));
}

console.log(failures === 0 ? '\nall passed' : `\n${failures} failed`);
process.exit(failures);
