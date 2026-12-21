// Run a rule map without the page, as fast as node goes, and print what
// the particles did: counts per colour, mean speed and clusters, once a
// simulated second. Build the library first:
//
//   npx shadow-cljs release lab
//   node scripts/lab.mjs rules.edn --seconds 60
//   node scripts/lab.mjs 'https://dfornika.github.io/async-life/#rules=...'
//   node scripts/lab.mjs --random 5 --particles 3000 --json
//
// Options: --seconds N (30), --every N (1), --particles N, --aspect N
// (width / height, 1), --random K (a fresh random map with K colours
// instead of a file or link), --json (everything, for other programs).
import { readFileSync, existsSync } from 'node:fs';
import { createRequire } from 'node:module';

const require = createRequire(import.meta.url);
const lab = require('../out/lab.js');

const args = process.argv.slice(2);
const opt = (name) => { const i = args.indexOf(`--${name}`); return i >= 0 ? args[i + 1] : undefined; };
const num = (name) => (opt(name) === undefined ? undefined : Number(opt(name)));
const flags = new Set(['--json']);
const valued = new Set(['--seconds', '--every', '--particles', '--aspect', '--random']);
const source = args.find((a, i) => !a.startsWith('--') && !valued.has(args[i - 1]) && !flags.has(a));

let text;
if (opt('random')) text = lab.presetEdn(Number(opt('random')));
else if (source && existsSync(source)) text = readFileSync(source, 'utf8');
else if (source) text = source;
else { console.error('Give a rule file, a share link, or --random K'); process.exit(2); }

const t0 = performance.now();
let out;
try {
  out = lab.runEdn(text, {
    seconds: num('seconds') ?? 30, every: num('every') ?? 1,
    ...(num('particles') ? { particles: num('particles') } : {}),
    ...(num('aspect') ? { aspect: num('aspect') } : {}),
  });
} catch (e) {
  console.error(e.message);
  process.exit(1);
}
const wall = (performance.now() - t0) / 1000;

if (args.includes('--json')) {
  console.log(JSON.stringify({ ...out, wallSeconds: wall }, null, 1));
} else {
  console.log(`${out.rules}: ${out.particles} particles, ${out.colors} colours` +
    (out['script-ignored'] ? ' (its script is ignored here)' : ''));
  console.log('   t  counts' + ' '.repeat(Math.max(0, out.colors * 5 - 6)) + '  speed  clusters  clumped  biggest');
  for (const r of out.readings) {
    console.log(`${r.t.toFixed(0).padStart(4)}  ${r.counts.map(c => String(c).padStart(4)).join(' ')}  ` +
      `${r.speed.toFixed(3).padStart(5)}  ${String(r.clusters).padStart(8)}  ` +
      `${(100 * r.clumped).toFixed(0).padStart(6)}%  ${r.biggest.join(' ')}`);
  }
  const sim = out.readings.at(-1).t;
  console.log(`${sim.toFixed(0)} s simulated in ${wall.toFixed(1)} s (${(sim / wall).toFixed(1)}× real time)`);
}
