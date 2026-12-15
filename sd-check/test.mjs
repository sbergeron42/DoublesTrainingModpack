// Runs the page's scan and rules on real plugin files.
//   node sd-check/test.mjs <folder of official release files> <folder with L/ (ladder pack) and M/ (known good set)> [folder to write a fixed card to]
// The plugin files aren't in the repo (they belong to other projects), so the two folders are arguments. The fix tests use the
// hosted files: run make_files.py first.
import fs from 'node:fs';
import path from 'node:path';
import assert from 'node:assert/strict';

const html = fs.readFileSync(new URL('./index.html', import.meta.url), 'utf8');
const code = ['engine', 'fixer'].map(id => html.match(new RegExp(`<script id="${id}">([\\s\\S]*?)<\\/script>`))[1]).join('\n');
const { scan, judge, readNro, identify, report, planFix, applyFix, undoFix, lastFix, deluxeConfig, FILES, PLUGINS, OLD_CLOCK, DELUXE_CONFIG, PARTNER, BACKUP } = new Function(code +
  '\nreturn { scan, judge, readNro, identify, report, planFix, applyFix, undoFix, lastFix, deluxeConfig, FILES, PLUGINS, OLD_CLOCK, DELUXE_CONFIG, PARTNER, BACKUP };')();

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
const PM = 'libssbu_pia_manager.nro', UL = 'libultimate_latency.nro', SP = 'libsmash_present.nro', UTM = 'libtraining_modpack.nro';
let n = 0;
const test = async (name, fn) => { await fn(); n++; console.log('ok', name); };

await test('ladder pack alone: add the mod, replace the manager, remove two', async () =>
  assert.deepEqual(todo((await run(card(ladder))).f), ['bad Add libdubs_training_modpack.nro', `bad Remove ${SP}`, `bad Remove ${UL}`, `bad Remove ${UTM}`, `bad Replace ${PM}`].sort()));
await test('ladder pack + mod (X did nothing)', async () =>
  assert.deepEqual(todo((await run(card({ ...ladder, ...dtm }))).f), [`bad Remove ${SP}`, `bad Remove ${UL}`, `bad Remove ${UTM}`, `bad Replace ${PM}`].sort()));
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
  assert.deepEqual(todo(f), []); assert.equal(f.filter(x => /Not tested/.test(x.why)).length, 1);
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

// ---- The fix. A card in memory with the browser's file API, which can fail at the nth write or removal.
class Disk {
  constructor(o) { this.o = o; this.left = Infinity; this.dead = false; }
  tick() { if (this.dead || this.left-- <= 0) { if (this.unplug) this.dead = true; throw new Error('The card stopped answering'); } }
  dir(name, o) {
    const disk = this;
    return { kind: 'directory', name,
      async *values() { if (disk.dead) throw new Error('The card stopped answering'); for (const [k, v] of Object.entries(o)) yield Buffer.isBuffer(v) ? disk.file(k, o) : disk.dir(k, v); },
      async getDirectoryHandle(k, { create } = {}) { if (!o[k]) { assert.ok(create); o[k] = {}; } return disk.dir(k, o[k]); },
      async getFileHandle(k, { create } = {}) { if (!o[k]) { assert.ok(create); o[k] = Buffer.alloc(0); } return disk.file(k, o); },
      async removeEntry(k) { disk.tick(); assert.ok(Buffer.isBuffer(o[k])); delete o[k]; } };
  }
  file(k, o) {
    const disk = this;
    return { kind: 'file', name: k, async getFile() { if (disk.dead) throw new Error('The card stopped answering'); const b = o[k]; return { size: b.length, async arrayBuffer() { return new Uint8Array(b).buffer; } }; },
      async createWritable() { let b; return { async write(x) { b = Buffer.from(x); }, async close() { disk.tick(); o[k] = disk.corrupt ? b.subarray(1) : b; }, async abort() {} }; } };
  }
  get root() { return this.dir('D', this.o); }
}
const copy = o => Object.fromEntries(Object.entries(o).map(([k, v]) => [k, Buffer.isBuffer(v) ? Buffer.from(v) : copy(v)]));
const flat = (o, at = '') => Object.entries(o).flatMap(([k, v]) => k === BACKUP ? [] : Buffer.isBuffer(v) ? [[at + k, v.toString('latin1')]] : flat(v, at + k + '/')).sort((a, b) => a[0] < b[0] ? -1 : 1);
const hosted = async key => new Uint8Array(fs.readFileSync(new URL('./files/' + FILES[key].name, import.meta.url)));
const names = o => Object.keys(o.atmosphere.contents['01006a800016e000'].romfs.skyline.plugins).sort();
const UL_CONFIG = Buffer.from(fs.readFileSync(path.join(sets, 'ul-config-original.toml')));
const full = files => { const c = card(files, { partner: false }); c.atmosphere.contents['00FF0000A11CE0FF'] = { 'exefs.nsp': X, flags: { 'boot2.flag': Buffer.from('f') } }; c.ultimate = { ultimate_latency: { 'config.toml': UL_CONFIG }, mods: { skin: { a: X } } }; return c; };
async function fixed(c, opt) {
  const disk = new Disk(c), r = await scan(tree('D', c)), plan = planFix(r, opt), res = await applyFix(disk.root, plan, hosted);
  return { disk, plan, res, after: await run(c) };
}

await test('fix: the ladder pack becomes ready and keeps a delay slider', async () => {
  const c = full(ladder), { plan, after } = await fixed(c);
  assert.deepEqual(todo(after.f), []); assert.equal(plan.offersDelay, true);
  assert.deepEqual(names(c), ['arcropolis', 'dubs_training_modpack', 'imgui_smash', 'nro_hook', 'param_hook', 'smashline_plugin', 'ssbu_online_deluxe', 'ssbu_pia_manager', 'ssbusync'].map(x => `lib${x}.nro`));
  const cfg = c.ultimate.ssbu_online_deluxe['config.toml'].toString();
  assert.match(cfg, /^\[render_config\]\noverclocker = false\n\n\[render_config\.render_profile_config\]\n/); assert.match(cfg, /online_match\.singles = "LLUltra"/); assert.match(cfg, /online_match\.doubles = "LLDoubles"/);
  assert.equal(c.atmosphere.contents['00FF0000A11CE0FF'].flags['boot2.flag'], undefined); assert.ok(c.atmosphere.contents['00FF0000A11CE0FF']['exefs.nsp']);
  const p = c.ultimate.TrainingModpack.partner; assert.equal(Object.keys(p.hurt).length, 91); assert.equal(Object.keys(p.kit).length, 77);
  assert.ok(c.ultimate.mods.skin.a);
  console.log('    ' + plan.say.join('; '));
});
await test('fix: without the delay slider', async () => {
  const c = full(ladder), { after } = await fixed(c, { delay: false });
  assert.deepEqual(todo(after.f), []); assert.ok(!names(c).some(x => /deluxe|ssbusync/.test(x))); assert.equal(c.ultimate.ssbu_online_deluxe, undefined);
});
await test('fix: the friend\'s crashing set, and an old Online Deluxe 1.4.3 set', async () => {
  let c = full({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present', 'ultimate_latency') }), x = await fixed(c);
  assert.deepEqual(todo(x.after.f), []); assert.equal(x.plan.offersDelay, false); assert.match(c.ultimate.ssbu_online_deluxe['config.toml'].toString(), /LLUltra/);
  const old = h => path.join(rel, h + '.nro');
  c = full({ ...base, ...pick(L, 'ssbu_pia_manager'), ssbu_online_deluxe: old('a1a652ff751d'), ssbusync: old('0cb264000c6f') }); x = await fixed(c);
  assert.deepEqual(todo(x.after.f), []);
});
await test('fix: a ready card has nothing to do, and MORTALITY\'s own overclock helper stays', async () => {
  const all = Object.fromEntries(fs.readdirSync(path.join(sets, 'M')).map(x => [x, path.join(sets, 'M', x)]));
  assert.deepEqual(planFix((await run(card(all))).r).ops, []);
});
await test('fix: an existing new-style Online Deluxe config is kept', async () => {
  const c = full({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'ultimate_latency') }), mine = Buffer.from('[render_config]\noverclocker = true\n');
  c.ultimate.ssbu_online_deluxe = { 'config.toml': mine }; await fixed(c); assert.equal(c.ultimate.ssbu_online_deluxe['config.toml'].toString(), mine.toString());
});
await test('fix: copies and renamed files leave one of each', async () => {
  const c = full({ ...ladder, ...dtm, 'old_present.nro': L('smash_present'), 'libdubs_training_modpack (1).nro': M('dubs_training_modpack'), 'manager.nro': L('ssbu_pia_manager') });
  delete c.atmosphere.contents['01006a800016e000'].romfs.skyline.plugins['libssbu_pia_manager.nro'];
  const { after } = await fixed(c); assert.deepEqual(todo(after.f), []); assert.equal(names(c).filter(x => /dubs|manager/.test(x)).length, 2);
});
await test('undo puts every file back', async () => {
  const c = full(ladder), was = flat(c), { disk, res } = await fixed(c); assert.notDeepEqual(flat(c), was);
  const f = await lastFix(disk.root); assert.equal(f.folder, res.folder);
  assert.deepEqual((await undoFix(disk.root, f.folder)).left, []); assert.deepEqual(flat(c), was); assert.equal(await lastFix(disk.root), null);
});
await test('undo leaves a file alone that changed after the fix', async () => {
  const c = full(ladder), { disk, res } = await fixed(c), pl = c.atmosphere.contents['01006a800016e000'].romfs.skyline.plugins;
  pl['libssbu_pia_manager.nro'] = Buffer.from('newer'); const { left } = await undoFix(disk.root, res.folder);
  assert.deepEqual(left, [PLUGINS + '/libssbu_pia_manager.nro']); assert.equal(pl['libssbu_pia_manager.nro'].toString(), 'newer');
});
await test('a failure at any step puts the card back by itself', async () => {
  const small = () => { const c = full(ladder); c.ultimate.TrainingModpack = { partner: { hurt: { a: X }, kit: { a: X } } }; return c; };
  let steps = 0;
  for (let at = 0; at < 200; at++) {
    const c = small(), was = flat(c), disk = new Disk(c), plan = planFix(await scan(tree('D', c))); disk.left = at;
    const tick = disk.tick.bind(disk); let hit = false; disk.tick = () => { if (!hit && disk.left-- <= 0) { hit = true; throw new Error('The card stopped answering'); } };
    const e = await applyFix(disk.root, plan, hosted).then(() => null, x => x);
    if (!e) { steps = at; break; }
    assert.deepEqual(flat(c), was, 'step ' + at); assert.match(e.message, /stopped answering/);
  }
  assert.ok(steps > 15); console.log('    ', steps, 'steps');
});
await test('card pulled out at any step: Undo works when it is back', async () => {
  for (let at = 0; at < 200; at++) {
    const c = full(ladder); c.ultimate.TrainingModpack = { partner: { hurt: { a: X }, kit: { a: X } } };
    const was = flat(c), disk = new Disk(c), plan = planFix(await scan(tree('D', c))); disk.left = at; disk.unplug = true;
    const e = await applyFix(disk.root, plan, hosted).then(() => null, x => x); if (!e) break;
    const again = new Disk(c), f = await lastFix(again.root);
    if (f) assert.deepEqual((await undoFix(again.root, f.folder)).left, [], 'step ' + at);
    assert.deepEqual(flat(c), was, 'step ' + at);
  }
});
await test('a damaged download or a bad copy changes nothing', async () => {
  let c = full(ladder), was = flat(c), disk = new Disk(c), plan = planFix(await scan(tree('D', c)));
  await assert.rejects(applyFix(disk.root, plan, async k => (await hosted(k)).slice(1)), /damaged\. Nothing was changed/); assert.deepEqual(flat(c), was); assert.equal(c[BACKUP], undefined);
  disk.corrupt = true; await assert.rejects(applyFix(disk.root, plan, hosted), /copy correctly/); assert.deepEqual(flat(c), was);
});
await test('blocked when the folder isn\'t the whole card, Skyline is missing or files are nested', async () => {
  const c = full(ladder);
  for (const r of [(await run(c.atmosphere, 'atmosphere')).r, (await run(card(ladder, { skyline: false }))).r, (await run(card(ladder, { sd: card(dtm) }))).r]) { const p = planFix(r); assert.ok(p.blocked); assert.deepEqual(p.ops, []); }
});
console.log(n, 'tests passed');
if (process.argv[4]) {                                  // write the fixed ladder pack to a folder, for a test on a Switch
  const c = full(ladder); await fixed(c);
  const save = (o, d) => { for (const [k, v] of Object.entries(o)) { const p = path.join(d, k); if (Buffer.isBuffer(v)) fs.writeFileSync(p, v); else { fs.mkdirSync(p, { recursive: true }); save(v, p); } } };
  fs.mkdirSync(process.argv[4], { recursive: true }); save(c, process.argv[4]); console.log('wrote', process.argv[4]);
}
