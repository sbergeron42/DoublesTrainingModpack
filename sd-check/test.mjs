// Runs the page's scan and rules on real plugin files.
//   node sd-check/test.mjs <folder of official release files> <folder with L/ (ladder pack) and M/ (known good set)>
// The plugin files aren't in the repo (they belong to other projects), so the two folders are arguments.
import fs from 'node:fs';
import path from 'node:path';
import assert from 'node:assert/strict';

const html = fs.readFileSync(new URL('./index.html', import.meta.url), 'utf8');
const code = html.match(/<script id="engine">([\s\S]*?)<\/script>/)[1];
const { scan, judge, readNro, identify, report } = new Function(code + '\nreturn { scan, judge, readNro, identify, report };')();

const [rel, sets] = process.argv.slice(2);
const L = n => path.join(sets, 'L', `lib${n}.nro`), M = n => path.join(sets, 'M', `lib${n}.nro`);
const file = (name, src) => ({ name, kind: 'file', size: async () => src.length, bytes: async () => new Uint8Array(src) });
const tree = (name, o) => Buffer.isBuffer(o) ? file(name, o) : { name, kind: 'dir', children: async () => Object.entries(o).map(([k, v]) => tree(k, v)) };
const X = Buffer.from('x');
function card(files, { skyline = true, partner = true, ...top } = {}) {
  const plugins = Object.fromEntries(Object.entries(files).map(([n, p]) => [n.endsWith('.nro') ? n : `lib${n}.nro`, Buffer.isBuffer(p) ? p : fs.readFileSync(p)]));
  return { atmosphere: { contents: { '01006a800016e000': { exefs: skyline ? { subsdk9: X, 'main.npdm': X } : {}, romfs: { skyline: { plugins } } } } },
    ultimate: partner ? { TrainingModpack: { partner: { hurt: { a: X }, kit: { a: X } } } } : {}, ...top };
}
const run = async (o, name = 'D') => { const r = await scan(tree(name, o)); return { r, f: r.error ? [] : judge(r) }; };
const todo = f => f.filter(x => x.level !== 'note').map(x => `${x.level} ${x.act} ${x.file}`).sort();
const pick = (from, ...names) => Object.fromEntries(names.map(n => [n, from(n)]));

const base = { ...pick(L, 'arcropolis', 'imgui_smash', 'nro_hook', 'nx_over', 'param_hook', 'smashline_plugin') };
const ladder = { ...base, ...pick(L, 'smash_present', 'ssbu_pia_manager', 'training_modpack', 'ultimate_latency') };
const dtm = pick(M, 'dubs_training_modpack'), mgr = pick(M, 'ssbu_pia_manager'), od = pick(M, 'ssbu_online_deluxe', 'ssbusync');
const PM = 'libssbu_pia_manager.nro', UL = 'libultimate_latency.nro', SP = 'libsmash_present.nro';
let n = 0;
const test = async (name, fn) => { await fn(); n++; console.log('ok', name); };

await test('ladder pack alone: add the mod, replace the manager, remove two', async () =>
  assert.deepEqual(todo((await run(card(ladder))).f), ['bad Add libdubs_training_modpack.nro', `bad Remove ${SP}`, `bad Remove ${UL}`, `bad Replace ${PM}`].sort()));
await test('ladder pack + mod (X did nothing)', async () =>
  assert.deepEqual(todo((await run(card({ ...ladder, ...dtm }))).f), [`bad Remove ${SP}`, `bad Remove ${UL}`, `bad Replace ${PM}`].sort()));
await test('the set that crashed with left 3 right 2', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present', 'ultimate_latency') }))).f), [`bad Remove ${SP}`, `bad Remove ${UL}`].sort()));
await test('the same without Ultimate Latency still flags smash_present', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present') }))).f), [`bad Remove ${SP}`]));
await test('fixed sets are ready', async () => {
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od }))).f), []);
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr }))).f), []);
});
await test('MORTALITY\'s folder is ready; its three unknown plugins are only a note', async () => {
  const all = Object.fromEntries(fs.readdirSync(path.join(sets, 'M')).map(x => [x, path.join(sets, 'M', x)]));
  const { f } = await run(card(all));
  assert.deepEqual(todo(f), []); assert.equal(f.filter(x => x.level === 'note').length, 1);
});
await test('a renamed plugin is still recognised', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, 'present_fix.nro': L('smash_present') }))).f), ['bad Remove present_fix.nro']));
await test('copies of one plugin', async () =>
  assert.ok(todo((await run(card({ ...base, ...dtm, ...mgr, 'libdubs_training_modpack (1).nro': M('dubs_training_modpack') }))).f).some(x => x.startsWith('bad Keep only one of'))));
await test('a cut-off file and macOS leftovers', async () => {
  const half = fs.readFileSync(M('ssbu_pia_manager')).subarray(0, 40000);
  const { r, f } = await run(card({ ...base, ...dtm, 'libssbu_pia_manager.nro': half, '._libnro_hook.nro': X }));
  assert.ok(todo(f).includes(`warn Check ${PM}`)); assert.ok(todo(f).some(x => x.startsWith('bad Add libssbu_pia_manager'))); assert.ok(!r.plugins.some(p => p.file.startsWith('._')));
});
await test('missing Skyline, partner files and helpers', async () =>
  assert.deepEqual(todo((await run(card({ ...dtm, ...mgr }, { skyline: false, partner: false }))).f),
    ['bad Add Skyline', 'bad Add libnro_hook.nro', 'bad Add libparam_hook.nro', 'warn Add the partner files'].sort()));
await test('zip extracted one folder too deep', async () => {
  assert.equal((await run({ sd: card(dtm) })).r.error, 'nested-only');
  assert.ok(todo((await run(card({ ...base, ...mgr }, { sd: card(dtm) }))).f).some(x => x.startsWith('bad Move')));
});
await test('wrong folder, atmosphere folder, plugins folder, no Smash folder', async () => {
  assert.equal((await run({ Music: {} })).r.error, 'no-atmosphere');
  const c = card({ ...base, ...dtm, ...mgr });
  let x = await run(c.atmosphere, 'atmosphere'); assert.equal(x.r.partial, true); assert.deepEqual(todo(x.f), []);
  x = await run(c.atmosphere.contents['01006a800016e000'].romfs.skyline.plugins, 'plugins'); assert.equal(x.r.skyline, null); assert.deepEqual(todo(x.f), []);
  assert.ok(todo((await run({ atmosphere: {} })).f).includes('bad Add Skyline'));
});
await test('every official release reads as what it is', async () => {
  const rows = JSON.parse(fs.readFileSync(path.join(rel, 'rows.json'), 'utf8')).filter(r => !r[2].startsWith('._'));
  const want = [[/pia_manager/, 'manager'], [/dubs_training/, 'dubs'], [/training_modpack/, 'utm'], [/online_deluxe/, 'deluxe'], [/ssbusync/, 'sync'], [/nro_hook/, 'nro'], [/param_hook/, 'param'], [/latency_slider/, 'slider'], [/arcropolis/, 'arcropolis'], [/smashline/, 'smashline'], [/imgui/, 'imgui']];
  for (const [repo, tag, name, , sha] of rows) {
    const b = new Uint8Array(fs.readFileSync(path.join(rel, sha.slice(0, 12) + '.nro'))), nro = readNro(b);
    assert.ok(nro, `${name} ${tag} unreadable`);
    const p = identify(name, nro), k = want.find(([r]) => r.test(name))[1];
    assert.equal(p.kind, k, `${repo} ${name} ${tag}`);
    if (k === 'manager') assert.equal(p.pia >= 3, tag === 'v2.0.0', tag);
    if (k === 'deluxe') { assert.equal(p.wantsPia, tag === 'v2.0.0' ? 3 : 2, tag); assert.equal(p.wantsSync, tag === 'v2.0.0' ? 3 : 2, tag); }
    if (k === 'dubs') assert.equal(p.online, tag === 'v2.0.0', tag);
    if (k === 'sync') assert.ok(p.sync < 3, tag);
  }
  console.log('   ', rows.length, 'files');
});
await test('report text', async () => { const { r, f } = await run(card({ ...ladder, ...dtm })); const t = report(r, f); assert.match(t, /Remove libsmash_present\.nro/); assert.match(t, /pia-manager 1\.x/); });
console.log(n, 'tests passed');
