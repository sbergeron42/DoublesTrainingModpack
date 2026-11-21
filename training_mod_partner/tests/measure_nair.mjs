// Run: node training_mod_partner/tests/measure_nair.mjs <nair-holds directory>
// Read-only audit. Prints one JSON record per hit-1 contact and coverage per run.
import fs from 'node:fs/promises';
import assert from 'node:assert/strict';
const base = process.argv[2];
assert(base, 'Supply the nair-holds logs directory');
const kv = s => Object.fromEntries([...s.matchAll(/(\w+)=([^\s]+)/g)].map(m => [m[1], m[2]]));
let count = 0, worst = 0;
for (const run of await fs.readdir(base)) {
  const text = await fs.readFile(base + '/' + run + '/out/partner_reps.log', 'utf8');
  let nairs = 0, hit1 = 0;
  for (const block of text.split(/(?=^REP )/m)) {
    if (!block.startsWith('REP ')) continue;
    const lines = block.split(/\r?\n/), rep = kv(lines[0]);
    if (rep.move !== 'nair') continue;
    nairs++;
    const frames = lines.filter(s => s.startsWith('f=')).map(kv), ts = frames.filter(f => f.e === '1');
    const changes = ts.filter((f, i) => i && +f.d > +ts[i-1].d + 0.1 && +f.f > +rep.launch_final);
    const hit = changes[0];
    if (!hit) continue;
    const before = ts[ts.indexOf(hit)-1], damage = +hit.d - +before.d;
    if (Math.min(Math.abs(damage - 4*1.05), Math.abs(damage - 4*1.05*.85)) > .03) continue;
    hit1++; count++;
    const pt = kv(lines.find(s => s.startsWith('PT '))), ti = +hit.f - +pt.f - 1;
    const given = (((+pt.pct+4)*.3*1.4*200/(+pt.w+100)+18)*.25+50)*.4;
    const left = +pt.stun.split(',')[ti];
    const old = [+before.lx, +before.ly], oldSpeed = Math.hypot(...old), speed = oldSpeed-.051;
    const now = old.map(v => v * speed/oldSpeed);
    const lr = +frames.find(f => f.e === '2' && f.f === hit.f).lr;
    const kb = ((+hit.d/10 + +hit.d*4*1.015/20)*1.4*200/(+pt.w+100)+18)*.25+50;
    const candidates = [74,80,68].map(angle => {
      const a = angle*Math.PI/180, fresh = [lr*kb*.03*Math.cos(a), kb*.03*Math.sin(a)];
      const rate = kb*.03/speed, composed = speed >= 2 && rate <= .9;
      let predicted = fresh;
      if (composed) {
        const w = rate < .5 ? 0 : kb, sum = now.map((v,i) => v*speed/.03 + fresh[i]*w), len = Math.hypot(...sum);
        predicted = sum.map(v => v/len*speed);
      }
      const error = Math.hypot(predicted[0]-hit.lx, predicted[1]-hit.ly);
      return {angle, predicted, error, rule: composed ? 'compose' : 'reset', hold_launch: [lr*given*.075*Math.cos(a),given*.075*Math.sin(a)]};
    }).sort((a,b) => a.error-b.error);
    const c = candidates[0]; worst = Math.max(worst,c.error);
    assert(c.error < .0002, run+' rep '+rep.rep+' launch mismatch');
    const boxes = lines.filter(s => s.startsWith('H ') && kv(s).e === '2').map(kv);
    const later = boxes.filter(b => +b.dmg > 4 && +b.f >= +hit.f);
    console.log(JSON.stringify({run,rep:rep.rep,frame:hit.f,given,left,branch:given>left+.5?'held':given<left-.5?'passed_hold':'WrongHitbox',before:old,logged:[+hit.lx,+hit.ly],...c,stun_after:+hit.rf,gravity:+hit.gy,recording_end:+rep.end,later_damage_events:changes.length-1,later_box_samples:later.length,max_box_motion:Math.max(...boxes.map(b => +b.mf)),hit2:changes.length>1?'later damage observed':later.length?'later boxes observed; no later damage in recording':'censored: no later boxes recorded'}));
  }
  console.log(JSON.stringify({run,nairs,hit1}));
}
console.log(JSON.stringify({count,worst}));
