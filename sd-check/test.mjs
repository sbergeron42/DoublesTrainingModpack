// Runs the page's scan and rules on real plugin files.
//   node sd-check/test.mjs <folder of official release files> <folder with L/ (ladder pack) and M/ (known good set)> [folder to write a fixed card to]
// On Sean's PC both are in Dev/Doubles Training Mod/sd-check-fixtures (rel/, and L/ and M/ in the folder itself).
//   node sd-check/test.mjs      without the folders: only the tests that need nothing but the hosted files (GitHub runs these)
// The plugin files aren't in the repo (they belong to other projects), so the two folders are arguments. The fix tests use the
// hosted files: run make_files.py first.
import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';
import assert from 'node:assert/strict';

const html = fs.readFileSync(new URL('./index.html', import.meta.url), 'utf8');
const code = ['engine', 'fixer'].map(id => html.match(new RegExp(`<script id="${id}">([\\s\\S]*?)<\\/script>`))[1]).join('\n');
// Each load is a separate copy, so a test can give one other hosted files.
const load = () => new Function(code + '\nreturn { delayPair, scan, judge, readNro, identify, report, planFix, applyFix, undoFix, lastFix, FILES, MOD_RELEASES, PLUGINS, BACKUP };')();
const { scan, judge, readNro, identify, report, planFix, applyFix, undoFix, lastFix, FILES, PLUGINS, BACKUP } = load();
const sha = b => crypto.createHash('sha256').update(b).digest('hex');

const [rel = '', sets = ''] = process.argv.slice(2);
const L = n => path.join(sets, 'L', `lib${n}.nro`), M = n => path.join(sets, 'M', `lib${n}.nro`);
const file = (name, src) => ({ name, kind: 'file', size: async () => src.length, bytes: async () => new Uint8Array(src) });
const tree = (name, o) => Buffer.isBuffer(o) ? file(name, o) : { name, kind: 'dir', children: async () => Object.entries(o).map(([k, v]) => tree(k, v)) };
const X = Buffer.from('x');
function card(files, { skyline = true, partner = true, ...top } = {}) {
  const plugins = Object.fromEntries(Object.entries(files).map(([n, p]) => [n.endsWith('.nro') ? n : `lib${n}.nro`, Buffer.isBuffer(p) ? p : fs.readFileSync(p)]));
  return { atmosphere: { contents: { '01006a800016e000': { exefs: skyline ? { subsdk9: X, 'main.npdm': X } : {}, romfs: { skyline: { plugins } } } } },
    ultimate: partner ? { TrainingModpack: { partner: { hurt: { a: X }, kit: { a: X } } } } : {}, ...top };
}
const pluginsOf = c => (c.atmosphere.contents['01006a800016e000'] || c.atmosphere.contents['01006A800016E000']).romfs.skyline.plugins;
const run = async (o, name = 'D') => { const r = await scan(tree(name, o)); return { r, f: r.error ? [] : judge(r) }; };
const todo = f => f.filter(x => x.level !== 'note').map(x => `${x.level} ${x.act} ${x.file}`).sort();
const pick = (from, ...names) => Object.fromEntries(names.map(n => [n, from(n)]));

const base = { ...pick(L, 'arcropolis', 'imgui_smash', 'nro_hook', 'nx_over', 'param_hook', 'smashline_plugin') };
const ladder = { ...base, ...pick(L, 'smash_present', 'ssbu_pia_manager', 'training_modpack', 'ultimate_latency') };
const DTM = fs.readFileSync(new URL('./files/' + FILES.dubs.path, import.meta.url));
const dtm = { dubs_training_modpack: DTM }, mgr = pick(M, 'ssbu_pia_manager'), od = pick(M, 'ssbu_online_deluxe', 'ssbusync');
const PM = 'libssbu_pia_manager.nro', UL = 'libultimate_latency.nro', SP = 'libsmash_present.nro', UTM = 'libtraining_modpack.nro';
const mortality = () => ({ ...Object.fromEntries(fs.readdirSync(path.join(sets, 'M')).map(x => [x, path.join(sets, 'M', x)])), 'libdubs_training_modpack.nro': DTM });
let n = 0;
const releaseTest = async (name, fn) => { await fn(); n++; console.log('ok', name); };
const test = async (name, fn) => { if (sets) await releaseTest(name, fn); };   // needs the two folders

await test('ladder pack alone: add the mod, replace the manager, patch Ultimate Latency', async () =>
  assert.deepEqual(todo((await run(card(ladder))).f), ['bad Add libdubs_training_modpack.nro', `bad Patch ${UL}`, `bad Replace ${PM}`].sort()));
await test('ladder pack + mod (X did nothing)', async () =>
  assert.deepEqual(todo((await run(card({ ...ladder, ...dtm }))).f), [`bad Patch ${UL}`, `bad Replace ${PM}`].sort()));
await test('the set that crashed with left 3 right 2', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present', 'ultimate_latency') }))).f), [`bad Patch ${UL}`, "bad Remove libssbu_online_deluxe.nro", "bad Remove libssbusync.nro"].sort()));
await test('the same without Ultimate Latency still flags smash_present', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present') }))).f), [`bad Remove ${SP}`]));
await test('fixed sets are ready', async () => {
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, ...od }))).f), []);
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr }))).f), []);
});
await test('MORTALITY\'s folder is ready; its three unknown plugins are only a note', async () => {
  const all = mortality();
  const { f } = await run(card(all));
  assert.deepEqual(todo(f), []); assert.equal(f.filter(x => /Not tested/.test(x.why)).length, 1);
});
await test('a renamed plugin is still recognised', async () =>
  assert.deepEqual(todo((await run(card({ ...base, ...dtm, ...mgr, 'present_fix.nro': L('smash_present') }))).f), ['bad Remove present_fix.nro']));
await test('copies of one plugin', async () =>
  assert.ok(todo((await run(card({ ...base, ...dtm, ...mgr, 'libdubs_training_modpack (1).nro': DTM }))).f).some(x => x.startsWith('bad Keep only one of'))));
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
  x = await run(pluginsOf(c), 'plugins'); assert.equal(x.r.skyline, null); assert.deepEqual(todo(x.f), []);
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
    if (k === 'dubs') assert.equal(p.online, !/^v1\./.test(tag), tag);
    if (k === 'sync') assert.ok(p.sync < 3, tag);
  }
  console.log('   ', rows.length, 'files');
});
await test('Ultimate Latency kept: the note gives its Arena controls', async () => {
  const { f } = await run(card(ladder)); assert.ok(f.some(x => x.level === 'note' && /ZL\+ZR\+D-pad Down/.test(x.why)));
  assert.ok(!(await run(card({ ...base, ...dtm, ...mgr, ...od }))).f.some(x => /ZL\+ZR/.test(x.why)));
});
await test('report text', async () => { const { r, f } = await run(card({ ...ladder, ...dtm })); const t = report(r, f); assert.match(t, /Patch libultimate_latency\.nro/); assert.match(t, /pia-manager 1\.x/); });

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
const hosted = async key => new Uint8Array(fs.readFileSync(new URL('./files/' + FILES[key].path, import.meta.url)));
const names = o => Object.keys(pluginsOf(o)).sort();
const UL_CONFIG = sets ? fs.readFileSync(path.join(sets, 'ul-config-original.toml')) : X;
const full = files => { const c = card(files, { partner: false }); c.atmosphere.contents['00FF0000A11CE0FF'] = { 'exefs.nsp': X, flags: { 'boot2.flag': Buffer.from('f') } }; c.ultimate = { ultimate_latency: { 'config.toml': UL_CONFIG }, mods: { skin: { a: X } } }; return c; };
async function fixed(c, opt) {
  const disk = new Disk(c), r = await scan(tree('D', c)), plan = planFix(r, opt), res = await applyFix(disk.root, plan, hosted);
  return { disk, plan, res, after: await run(c) };
}

const PATCHED = 'da9ac9e4977b858509c66962b918a451e454494fcb5e661da5234d7b63096af3';
// The same plugin with one byte of its padding changed: a build the page doesn't know.
const otherUl = () => { const b = Buffer.from(fs.readFileSync(L('ultimate_latency'))); b[b.length - 1] ^= 1; return b; };
const otherLadder = sets ? { ...ladder, ultimate_latency: otherUl() } : {};
await test('fix: the ladder pack keeps Ultimate Latency, patched, with its smash_present', async () => {
  const c = full(ladder), was = flat(c), { disk, plan, res, after } = await fixed(c);
  assert.deepEqual(todo(after.f), []); assert.equal(plan.offersDelay, true); assert.equal(plan.keepsUltlat, true);
  assert.deepEqual(names(c), ['arcropolis', 'dubs_training_modpack', 'imgui_smash', 'nro_hook', 'param_hook', 'smash_present', 'smashline_plugin', 'ssbu_pia_manager', 'training_modpack', 'ultimate_latency'].map(x => `lib${x}.nro`));
  assert.equal(sha(pluginsOf(c)[UL]), PATCHED); assert.equal(sha(pluginsOf(c)[SP]), sha(fs.readFileSync(L('smash_present'))));
  assert.equal(c.ultimate.ultimate_latency['config.toml'].toString(), UL_CONFIG.toString().replace('overclocker = true', 'overclocker = false'));
  assert.equal(c.atmosphere.contents['00FF0000A11CE0FF'].flags['boot2.flag'], undefined); assert.equal(c.ultimate.ssbu_online_deluxe, undefined);
  for (const delay of [true, false]) assert.deepEqual(planFix(after.r, { delay }).ops, []);   // a second run changes nothing, whatever the box says
  console.log('    ' + plan.say.join('; '));
  assert.deepEqual((await undoFix(disk.root, res.folder)).left, []); assert.deepEqual(flat(c), was);
});
await test('fix: a patched card that gained other delay plugins, copies, or lost its smash_present', async () => {
  const c = full(ladder); await fixed(c);
  const ul = pluginsOf(c)[UL], set = { ...base, ...dtm, ...mgr, ...pick(L, 'smash_present'), ultimate_latency: ul };
  for (const extra of [{ ultimate_latency2: L('ultimate_latency') }, { present2: L('smash_present') }, pick(M, 'ssbusync'), od]) {
    const x = full({ ...set, ...extra }), y = await fixed(x);
    assert.ok(todo((await run(full({ ...set, ...extra }))).f).some(t => t.startsWith('bad'))); assert.deepEqual(todo(y.after.f), []);
    assert.ok(UL in pluginsOf(x)); assert.ok(!names(x).some(f => /deluxe|ssbusync/.test(f)));
  }
  const { ['smash_present']: _, ...alone } = set, x = full(alone); assert.deepEqual(todo((await fixed(x)).after.f), []); assert.ok(!(UL in pluginsOf(x)));
});
await test('fix: Ultimate Latency that changes after the check is left alone', async () => {
  const c = full(ladder), disk = new Disk(c), plan = planFix(await scan(tree('D', c))); pluginsOf(c)[UL] = otherUl(); const was = flat(c);
  await assert.rejects(applyFix(disk.root, plan, hosted), /changed since/); assert.deepEqual(flat(c), was);
});
await test('fix: another Ultimate Latency build is swapped for Online Deluxe', async () => {
  const c = full(otherLadder), { plan, after } = await fixed(c);
  assert.deepEqual(todo(after.f), []); assert.equal(plan.offersDelay, true);
  assert.deepEqual(names(c), ['arcropolis', 'dubs_training_modpack', 'imgui_smash', 'nro_hook', 'param_hook', 'smashline_plugin', 'ssbu_online_deluxe', 'ssbu_pia_manager', 'ssbusync', 'training_modpack'].map(x => `lib${x}.nro`));
  const cfg = c.ultimate.ssbu_online_deluxe['config.toml'].toString();
  assert.match(cfg, /^\[render_config\]\noverclocker = false\n\n\[render_config\.render_profile_config\]\n/); assert.match(cfg, /online_match\.singles = "LLUltra"/); assert.match(cfg, /online_match\.doubles = "LLDoubles"/);
  assert.equal(c.atmosphere.contents['00FF0000A11CE0FF'].flags['boot2.flag'], undefined); assert.ok(c.atmosphere.contents['00FF0000A11CE0FF']['exefs.nsp']);
  const p = c.ultimate.TrainingModpack.partner; assert.ok(Object.keys(p.hurt).length >= 91); assert.ok(Object.keys(p.kit).length >= 77);
  assert.ok(c.ultimate.mods.skin.a);
  console.log('    ' + plan.say.join('; '));
});
await test('fix: without the delay slider', async () => {
  const c = full(ladder), { after } = await fixed(c, { delay: false });
  assert.deepEqual(todo(after.f), []); assert.ok(!names(c).some(x => /deluxe|ssbusync/.test(x))); assert.equal(c.ultimate.ssbu_online_deluxe, undefined);
});
await test('fix: the friend\'s crashing set, and an old Online Deluxe 1.4.3 set', async () => {
  let c = full({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'smash_present', 'ultimate_latency') }), x = await fixed(c);
  assert.deepEqual(todo(x.after.f), []); assert.equal(x.plan.offersDelay, false); assert.equal(sha(pluginsOf(c)[UL]), PATCHED); assert.ok(!names(c).some(f => /deluxe|ssbusync/.test(f)));
  const old = h => path.join(rel, h + '.nro');
  c = full({ ...base, ...pick(L, 'ssbu_pia_manager'), ssbu_online_deluxe: old('a1a652ff751d'), ssbusync: old('0cb264000c6f') }); x = await fixed(c);
  assert.deepEqual(todo(x.after.f), []);
});
await test('fix: a ready card has nothing to do, and MORTALITY\'s own overclock helper stays', async () => {
  const all = mortality();
  assert.deepEqual(planFix((await run(card(all))).r).ops, []);
});
await test('fix: an existing new-style Online Deluxe config is kept', async () => {
  const c = full({ ...base, ...dtm, ...mgr, ...od, ...pick(L, 'ultimate_latency') }), mine = Buffer.from('[render_config]\noverclocker = true\n');
  c.ultimate.ssbu_online_deluxe = { 'config.toml': mine }; await fixed(c); assert.equal(c.ultimate.ssbu_online_deluxe['config.toml'].toString(), mine.toString());
});
await test('fix: copies and renamed files leave one of each', async () => {
  const c = full({ ...ladder, ...dtm, 'old_present.nro': L('smash_present'), 'libdubs_training_modpack (1).nro': DTM, 'manager.nro': L('ssbu_pia_manager') });
  delete pluginsOf(c)['libssbu_pia_manager.nro'];
  const { after } = await fixed(c); assert.deepEqual(todo(after.f), []); assert.equal(names(c).filter(x => /dubs|manager/.test(x)).length, 2);
});
await test('undo puts every file back', async () => {
  const c = full(ladder), was = flat(c), { disk, res } = await fixed(c); assert.notDeepEqual(flat(c), was);
  const f = await lastFix(disk.root); assert.equal(f.folder, res.folder);
  assert.deepEqual((await undoFix(disk.root, f.folder)).left, []); assert.deepEqual(flat(c), was); assert.equal(await lastFix(disk.root), null);
});
await test('undo leaves a file alone that changed after the fix', async () => {
  const c = full(ladder), { disk, res } = await fixed(c), pl = pluginsOf(c);
  pl['libssbu_pia_manager.nro'] = Buffer.from('newer'); const { left } = await undoFix(disk.root, res.folder);
  assert.deepEqual(left, [PLUGINS + '/libssbu_pia_manager.nro']); assert.equal(pl['libssbu_pia_manager.nro'].toString(), 'newer');
});
// A page whose hosted partner files are two small ones, and whose mod can be a later release than the real one.
function page({ next = false } = {}) {
  const names = ['hurt/a.bin', 'kit/1.kit'], parts = [], dirs = []; let at = 0;
  for (const name of names) {
    const body = Buffer.from('new ' + name), l = Buffer.alloc(30), c = Buffer.alloc(46), n = Buffer.from(name);
    l.writeUInt32LE(0x04034b50); l.writeUInt16LE(n.length, 26); c.writeUInt32LE(0x02014b50); c.writeUInt32LE(body.length, 20); c.writeUInt32LE(body.length, 24); c.writeUInt16LE(n.length, 28); c.writeUInt32LE(at, 42);
    parts.push(l, n, body); dirs.push(c, n); at += 30 + n.length + body.length;
  }
  const end = Buffer.alloc(22); end.writeUInt32LE(0x06054b50); end.writeUInt16LE(names.length, 10); end.writeUInt32LE(at, 16);
  const own = { partner: Buffer.concat([...parts, ...dirs, end]) }, p = load();
  p.FILES.partner = { ...p.FILES.partner, sha: sha(own.partner) };
  if (next) { own.dubs = Buffer.concat([DTM, X]); p.FILES.dubs = { ...p.FILES.dubs, version: '99.0.0', sha: sha(own.dubs) }; p.MOD_RELEASES[sha(own.dubs).slice(0, 16)] = '99.0.0'; }
  return { ...p, own, get: async k => own[k] ? new Uint8Array(own[k]) : hosted(k) };
}
const small = files => { const c = full(files); c.ultimate.TrainingModpack = { partner: { hurt: { 'a.bin': Buffer.from('old'), 'b.bin': X }, kit: { '1.kit': X } } }; return c; };

await releaseTest('install: from scratch, on a card with nothing but Atmosphere', async () => {
  for (const c of [{ atmosphere: {} }, { atmosphere: { contents: { '01006A800016E000': { exefs: { subsdk9: X } } } } }]) {
    const was = flat(c), { disk, plan, res, after } = await fixed(c), t = c.atmosphere.contents['01006A800016E000'];
    assert.equal(plan.goal, 'install'); assert.equal(plan.say[0], 'Add Skyline, which loads plugins'); assert.deepEqual(after.f, []);
    assert.equal(sha(t.exefs.subsdk9), FILES.subsdk.sha); assert.equal(sha(t.exefs['main.npdm']), FILES.npdm.sha);
    assert.equal(Object.keys(t.romfs.skyline.plugins).length, 4);
    await undoFix(disk.root, res.folder); assert.deepEqual(flat(c), was);
  }
});
await test('a Skyline that is already there is left alone', async () => {
  const c = card(ladder); await fixed(c); assert.equal(c.atmosphere.contents['01006a800016e000'].exefs.subsdk9.toString(), 'x');
});
await releaseTest('install: a card with only Skyline gets everything the mod needs', async () => {
  const c = card({}, { partner: false }), was = flat(c), { disk, plan, res, after } = await fixed(c);
  assert.equal(plan.goal, 'install'); assert.deepEqual(todo(after.f), []); assert.equal(after.f.length, 0);
  assert.deepEqual(names(c), ['libdubs_training_modpack.nro', 'libnro_hook.nro', 'libparam_hook.nro', PM]);
  assert.ok(Object.keys(c.ultimate.TrainingModpack.partner.kit).length >= 77);
  console.log('    ' + plan.say.join('; '));
  await undoFix(disk.root, res.folder); assert.deepEqual(flat(c), was);
});
await releaseTest('install: no plugins folder yet', async () => {
  const c = card({}, { partner: false }); delete c.atmosphere.contents['01006a800016e000'].romfs;
  const { after } = await fixed(c); assert.deepEqual(todo(after.f), []);
});
await test('update: an online version that is out of date gets the new one and its partner files', async () => {
  const p = page({ next: true }), c = small({ ...base, ...dtm, ...mgr }), was = flat(c), disk = new Disk(c), r = await p.scan(tree('D', c)), plan = p.planFix(r);
  assert.equal(plan.goal, 'update'); assert.deepEqual(todo(p.judge(r)), ['warn Update libdubs_training_modpack.nro']);
  assert.deepEqual(plan.say, [`Replace Doubles Training Modpack ${FILES.dubs.version} with 99.0.0`, 'Update the Practice Partner files']);
  const { folder } = await p.applyFix(disk.root, plan, p.get), now = await p.scan(tree('D', c)), hurt = c.ultimate.TrainingModpack.partner.hurt;
  assert.deepEqual(todo(p.judge(now)), []); assert.equal(p.planFix(now).goal, 'fix'); assert.deepEqual(p.planFix(now).ops, []);
  assert.equal(hurt['a.bin'].toString(), 'new hurt/a.bin'); assert.ok(hurt['b.bin']);
  assert.deepEqual((await p.undoFix(disk.root, folder)).left, []); assert.deepEqual(flat(c), was);
});
await releaseTest('update: a card this page installed gets the next release', async () => {
  const c = card({}, { partner: false }); await fixed(c);
  const p = page({ next: true }), disk = new Disk(c), r = await p.scan(tree('D', c)), plan = p.planFix(r); assert.equal(plan.goal, 'update');
  await p.applyFix(disk.root, plan, p.get); assert.deepEqual(p.judge(await p.scan(tree('D', c))), []);
});
await test('update: version 1.x, also under another file name', async () => {
  const old = path.join(rel, '3800993c9ccf.nro');
  for (const name of ['dubs_training_modpack', 'libdubs_training_modpack (2).nro']) {
    const c = small({ ...base, ...mgr, [name]: old }), r = (await run(c)).r, plan = planFix(r); assert.equal(plan.goal, 'update');
    const { after } = await fixed(c); assert.deepEqual(todo(after.f), []); assert.equal(names(c).filter(x => /dubs/.test(x)).length, 1);
  }
});
await test('update: a build that is not a release is left alone', async () => {
  const { r, f } = await run(small({ ...base, ...mgr, dubs_training_modpack: Buffer.concat([DTM, X]) }));
  assert.deepEqual(todo(f), []); assert.equal(planFix(r).goal, 'fix'); assert.deepEqual(planFix(r).ops, []); assert.ok(f.some(x => /Not a released version/.test(x.why)));
});
await releaseTest('the hosted mod is the newest release and works with the hosted pia-manager', async () => {
  const d = identify('libdubs_training_modpack.nro', readNro(await hosted('dubs'))), m = identify(PM, readNro(await hosted('manager')));
  assert.equal(load().MOD_RELEASES[FILES.dubs.sha.slice(0, 16)], FILES.dubs.version); assert.ok(d.online); assert.equal(m.pia, 3);
});
await test('a failure at any step puts the card back by itself', async () => {
  const p = page();
  let steps = 0;
  for (let at = 0; at < 200; at++) {
    const c = small(ladder), was = flat(c), disk = new Disk(c), plan = p.planFix(await p.scan(tree('D', c))); disk.left = at;
    const tick = disk.tick.bind(disk); let hit = false; disk.tick = () => { if (!hit && disk.left-- <= 0) { hit = true; throw new Error('The card stopped answering'); } };
    const e = await p.applyFix(disk.root, plan, p.get).then(() => null, x => x);
    if (!e) { steps = at; break; }
    assert.deepEqual(flat(c), was, 'step ' + at); assert.match(e.message, /stopped answering/);
  }
  assert.ok(steps > 15); console.log('    ', steps, 'steps');
});
await test('card pulled out at any step: Undo works when it is back', async () => {
  const p = page();
  for (let at = 0; at < 200; at++) {
    const c = small(ladder), was = flat(c), disk = new Disk(c), plan = p.planFix(await p.scan(tree('D', c))); disk.left = at; disk.unplug = true;
    const e = await p.applyFix(disk.root, plan, p.get).then(() => null, x => x); if (!e) break;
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
await test('blocked when the folder isn\'t the whole card or files are nested', async () => {
  const c = full(ladder);
  for (const r of [(await run(c.atmosphere, 'atmosphere')).r, (await run(card(ladder, { sd: card(dtm) }))).r]) { const p = planFix(r); assert.ok(p.blocked); assert.deepEqual(p.ops, []); }
});
const previousBuilds = {
  '2.0.0': '2ce75baf071ff74c202a92aee1c39e514659f4c26f0487435cad87c88eaeff83',
  '2.0.0 (Jugeeya compatible)': '978b41c89a625ca404d1693c51d0bb4dacb3fcff641c138d81285e0a3470c1d9',
  '2.0.1': '4ffbfb8743914f197d241e4379f71a8125f81fac0b08e51d2a0932e62161d2d1',
};
for (const [version, digest] of Object.entries(previousBuilds)) {
  await releaseTest(`version ${version} upgrades to the current release`, async () => {
    const { r } = await run(card(dtm));
    const old = r.plugins.find(p => p.kind === 'dubs');
    old.digest = digest;
    old.sha = digest.slice(0, 16);
    assert.equal(load().MOD_RELEASES[old.sha], version);
    const plan = planFix(r);
    assert.equal(plan.goal, 'update');
    assert.ok(plan.ops.some(o => o.key === 'dubs'));
  });
  const pin = digest.slice(0, 12), old = path.join(rel, pin + '.nro');
  // Additional binaries are optional in older fixture folders. The digest checks above always run.
  if (version !== '2.0.0' && !fs.existsSync(old)) continue;
  for (const withUtm of [false, true]) await test(`upgrade ${pin} with Jugeeya=${withUtm}, rescan and undo`, async () => {
    assert.equal(sha(fs.readFileSync(old)), digest);
    const c = card({ ...(withUtm ? ladder : base), dubs_training_modpack: old }), was = flat(c);
    const original = withUtm && sha(pluginsOf(c)[UTM]);
    const { plan, res, disk, after } = await fixed(c);
    assert.equal(plan.goal, 'update');
    if (withUtm) assert.equal(sha(pluginsOf(c)[UTM]), original);
    assert.equal(sha(pluginsOf(c)[FILES.dubs.name]), FILES.dubs.sha);
    assert.deepEqual(planFix(after.r).ops, []);
    assert.deepEqual(todo(after.f), []);
    assert.deepEqual((await undoFix(disk.root, res.folder)).left, []);
    assert.deepEqual(flat(c), was);
  });
}
await test('a custom Doubles build alongside Jugeeya requires manual review', async () => {
  const c = card({ ...ladder, dubs_training_modpack: Buffer.concat([DTM, X]) });
  const { r, f } = await run(c);
  assert.match(planFix(r).blocked, /unrecognized/);
  assert.ok(f.some(x => x.level === 'bad' && x.act === 'Check'));
});
await test('never authorize a changed training plugin for coexistence', async () => {
  const c=card(ladder), disk=new Disk(c), plan=planFix((await run(c)).r);
  pluginsOf(c)[UTM]=Buffer.concat([pluginsOf(c)[UTM],X]);
  const was=flat(c);
  await assert.rejects(applyFix(disk.root,plan,hosted),/changed/);
  assert.deepEqual(flat(c),was);
  const fresh=planFix((await run(c)).r);
  assert.ok(!fresh.keep && fresh.ops.some(o => o.do === 'out' && o.path.endsWith(UTM)));
});
await test('ordinary install uses the original released file', async () => {
  const c=card({});await fixed(c);
  assert.equal(sha(pluginsOf(c)[FILES.dubs.name]),FILES.dubs.sha);
  assert.ok(!(UTM in pluginsOf(c)));
});

const pickPair = async (ul = fs.readFileSync(L('ultimate_latency'))) => load().delayPair([
  file(UL, ul), file(SP, fs.readFileSync(L('smash_present')))
]);
await test('fresh card gets the PIA patch and exact companion, undo restores original', async () => {
  const c = { atmosphere: {} }, was = flat(c);
  const { disk, res, after } = await fixed(c, { delay: 'ultimate', pair: await pickPair() });
  assert.equal(sha(pluginsOf(c)[UL]), PATCHED);
  assert.equal(sha(pluginsOf(c)[SP]), sha(fs.readFileSync(L('smash_present'))));
  assert.equal(c.ultimate.ultimate_latency['config.toml'].toString(), 'overclocker = false\n');
  assert.ok(!names(c).some(f => /deluxe|ssbusync/.test(f)));
  assert.deepEqual(todo(after.f), []);
  assert.deepEqual(planFix(after.r, {delay:'ultimate'}).ops, []);
  await undoFix(disk.root, res.folder);
  assert.deepEqual(flat(c), was);
});
await test('strict default asks for missing plugins and rejects changed imports before writes', async () => {
  const c = card(mortality()), disk = new Disk(c), was = flat(c), r = (await run(c)).r;
  const wrong = await pickPair(otherUl());
  assert.equal(wrong, null);
  const blocked = planFix(r, { delay: 'ultimate', pair: wrong });
  assert.match(blocked.blocked, /ladder pack/);
  await assert.rejects(applyFix(disk.root, blocked, hosted));
  const pair = await pickPair();
  pair.present.bytes[0] ^= 1;
  await assert.rejects(applyFix(disk.root, planFix(r, { delay: 'ultimate', pair }), hosted), /smash_present/);
  assert.deepEqual(flat(c), was);
  assert.ok(!(BACKUP in c));
});
await test('Online Deluxe user with a backup automatically gets the exact recovered pair', async () => {
  const c = card(mortality());
  c[BACKUP] = { '2026-12-17_102523': card(pick(L, 'ultimate_latency','smash_present')),
                '2026-12-18_102523': card({ ultimate_latency: otherUl(), ...pick(L,'smash_present') }) };
  const before = copy(c[BACKUP]);
  const { plan, after } = await fixed(c, { delay:'ultimate' });
  assert.ok(plan.keepsUltlat);
  assert.equal(sha(pluginsOf(c)[UL]), PATCHED);
  assert.ok(!names(c).some(f => /deluxe|ssbusync/.test(f)));
  assert.deepEqual(todo(after.f), []);
  for (const key in before) assert.deepEqual(before[key], c[BACKUP][key]);
});
await test('migrate Deluxe and unknown UL with selected files, then undo exactly', async () => {
  const c = full({ ...base, ...dtm, ...mgr, ...od, ultimate_latency: otherUl(), ...pick(L,'smash_present') });
  const was = flat(c), {disk, res, after} = await fixed(c, { delay:'ultimate', pair:await pickPair() });
  assert.ok(!names(c).some(f => /deluxe|ssbusync/.test(f)));
  assert.equal(sha(pluginsOf(c)[UL]), PATCHED);
  assert.deepEqual(todo(after.f), []);
  assert.deepEqual((await undoFix(disk.root, res.folder)).left, []);
  assert.deepEqual(flat(c), was);
});
await test('an explicit Deluxe choice never leaves active copies of the other pair', async () => {
  const c = full(ladder);
  const {after} = await fixed(c, {delay:'deluxe'});
  assert.deepEqual(todo(after.f), []);
  assert.ok(!names(c).some(f => /ultimate_latency|smash_present/.test(f)));
  assert.ok(names(c).includes('libssbu_online_deluxe.nro'));
});
await test('recheck the companion even if it is only being kept', async () => {
  const c = full(ladder), plan = planFix((await run(c)).r);
  pluginsOf(c)[SP][20] ^= 1;
  await assert.rejects(applyFix(new Disk(c).root, plan, hosted), /changed since/);
  assert.ok(!(BACKUP in c));
});
await test('renamed Online Deluxe or ssbusync backups inside plugins block a risky boot', async () => {
  const c = card(ladder);
  pluginsOf(c)['libssbu_online_deluxe.nro.bak'] = fs.readFileSync(M('ssbu_online_deluxe'));
  pluginsOf(c)['libssbusync.nro.UL18-save'] = fs.readFileSync(M('ssbusync'));
  const {r, f} = await run(c);
  assert.equal(r.renamedDelay.length, 2);
  assert.equal(f.filter(x => x.act === 'Move').length, 2);
  assert.match(planFix(r).blocked, /backups/);
  assert.deepEqual(planFix(r).ops, []);
});
console.log(n, 'tests passed');
if (process.argv[4]) {                                  // write the fixed ladder pack to a folder, for a test on a Switch
  const c = full(ladder); await fixed(c);
  const save = (o, d) => { for (const [k, v] of Object.entries(o)) { const p = path.join(d, k); if (Buffer.isBuffer(v)) fs.writeFileSync(p, v); else { fs.mkdirSync(p, { recursive: true }); save(v, p); } } };
  fs.mkdirSync(process.argv[4], { recursive: true }); save(c, process.argv[4]); console.log('wrote', process.argv[4]);
}
