// node training_mod_partner/tests/audit_h3.mjs <nair-holds> <11.kit> [frames.json]
// Read-only inputs; optional output must be in this worktree. No extrapolated frame is called observed.
import fs from 'node:fs';
import assert from 'node:assert/strict';
const [base, kitFile, output] = process.argv.slice(2);
const kv = s => Object.fromEntries([...s.matchAll(/(\w+)=([^\s]+)/g)].map(m => [m[1], m[2]]));
const kit = fs.readFileSync(kitFile, 'utf8').split(/\r?\n/).filter(s => s.startsWith('box nair ')).map(kv);
const decay = v => { const n = Math.hypot(...v); return v.map(x => x * Math.max(0, n - .051) / n); };
function compose(old, fresh) {
  const s = Math.hypot(...old), n = Math.hypot(...fresh), rate = n / s;
  if (s < 2 || rate > .9) return {v:fresh, composed:false};
  const sum = old.map((v,i) => v*s/.03 + fresh[i]*(rate < .5 ? 0 : n/.03));
  const len = Math.hypot(...sum);
  return {v:sum.map(x => x/len*s), composed:true};
}
const all = [];
for (const run of ['h3full','h3hit1','h3tip']) {
  const text = fs.readFileSync(`${base}/${run}-captain-cloud/out/partner_reps.log`, 'utf8');
  for (const block of text.split(/(?=^REP )/m)) {
    const ls = block.split(/\r?\n/), r = kv(ls[0]);
    if (run === 'h3tip' && r.result !== 'wrong_hitbox') continue;
    if (r.move !== 'nair' && !(run === 'h3tip' && r.result === 'wrong_hitbox')) continue;
    const fs0 = ls.filter(s => s.startsWith('f=')).map(kv);
    const ts = fs0.filter(f => f.e === '1'), ps = fs0.filter(f => f.e === '2');
    const hs = ls.filter(s => s.startsWith('H ')).map(kv);
    const changes = ts.filter((t,i) => i && +t.f > +r.launch_final && +t.d > +ts[i-1].d+.1);
    const hit = changes[0];
    if (!hit) continue;
    const hp = ps.find(p => p.f === hit.f), before = ts[ts.indexOf(hit)-1];
    const pt = kv(ls.find(s=>s.startsWith('PT ')) || '');
    const rec = {run,rep:+r.rep,move:r.move,result:r.result,hit:+hit.f,end:+r.end,stick:+r.stick,
      afterHits:+r.after_hits, maxBoxMotion:Math.max(...hs.map(h=>+h.mf)),
      laterBoxes:hs.filter(h=>+h.dmg>4).length,frames:[]};
    if (r.move !== 'nair') { all.push(rec); console.log(JSON.stringify(rec)); continue; }
    // Identify the actual hold angle by independent reconstruction using the pre-contact launch.
    const given = (((+pt.pct+4)*.3*1.4*200/(+pt.w+100)+18)*.25+50)*.4;
    const candidates = [74,80,68].map(angle => {
      const kb = ((+hit.d/10 + +hit.d*4*1.015/20)*1.4*200/(+pt.w+100)+18)*.25+50;
      const a=angle*Math.PI/180;
      const exact=compose(decay([+before.lx,+before.ly]),[+hp.lr*kb*.03*Math.cos(a),kb*.03*Math.sin(a)]);
      return {angle, exact, error:Math.hypot(exact.v[0]-hit.lx,exact.v[1]-hit.ly)};
    }).sort((a,b)=>a.error-b.error);
    const c=candidates[0]; assert(c.error < .0002);
    // `held`: recover the incoming damage energy from PT's future differences, then compose.
    const ti=+hit.f-pt.f-1, path=pt.path.split(';').map(s=>s.split(',').map(Number));
    const p=path.slice(ti,ti+4), ux=((p[1][0]-p[0][0])-(p[2][0]-p[1][0]))/.051;
    const speed=(p[1][0]-p[0][0])/ux, uy=Math.sqrt(Math.max(0,1-ux*ux));
    const a=c.angle*Math.PI/180;
    const pred=compose([ux*(speed+.051),uy*(speed+.051)],[+hp.lr*given*.075*Math.cos(a),given*.075*Math.sin(a)]);
    let v=pred.v, fall=pred.composed ? Math.max(0,speed*uy-(p[1][1]-p[0][1])) : 0;
    let pos=[...p[0]], px=+hp.x, py=+hp.y, pvx=+hp.vx, pvy=+hp.vy, steps=0;
    rec.angle=c.angle; rec.rule=pred.composed?'compose':'reset'; rec.exactLaunchError=c.error;
    rec.heldLaunchError=Math.hypot(v[0]-hit.lx,v[1]-hit.ly);
    rec.contactError=Math.hypot(pos[0]-hit.x,pos[1]-hit.y);
    const cap=pred.composed?fall:3;
    for (const t of ts.filter(t=>+t.f>=+hit.f && (!changes[1] || +t.f < +changes[1].f))) {
      const partner=ps.find(p=>p.f===t.f), previous=ts[ts.indexOf(t)-1];
      // Stop=0 on the release frame, but the target first moves one frame later.
      const moved=+t.f>+hit.f && (+t.x!==+previous.x || +t.y!==+previous.y);
      if (moved) {
        steps++; v=decay(v); fall=Math.min(cap,fall+(+pt.g));
        pos=[pos[0]+v[0],pos[1]+v[1]-fall];
        pvx=+r.stick===0 ? Math.sign(pvx)*Math.max(0,Math.abs(pvx)-.0075) : Math.max(-1.218,Math.min(1.218,pvx+.075*r.stick));
        pvy=Math.max(-1.865,pvy-.12); px+=pvx; py+=pvy;
      }
      const boxes=hs.filter(h=>h.f===t.f).map(h=>{
        const b=kit.find(b=>+b.f===Math.floor(+h.mf)+1 && b.id===h.id);
        const w=h.w.split(',').map(Number);
        const predicted=b?[+h.px+h.lr*b.x,+h.py+(+b.y),h.lr*b.z.split(',')[0]]:null;
        return {id:+h.id,motion:+h.mf,world:w,kitAtLoggedPartner:predicted,
          error:predicted?Math.hypot(...w.map((x,i)=>x-predicted[i])):null};
      });
      rec.frames.push({frame:+t.f,steps,stop:+t.stop,partnerStop:+partner.stop,
        target:[+t.x,+t.y],held:pos.slice(),targetError:Math.hypot(pos[0]-t.x,pos[1]-t.y),
        partner:[+partner.x,+partner.y],partnerAnchored:[px,py],boxes});
    }
    rec.maxTargetError=Math.max(...rec.frames.map(f=>f.targetError));
    rec.firstMovement=rec.frames.find(f=>f.steps>0)?.frame;
    rec.firstSlowFrame=hs.find(h=>+h.f>+hit.f&&+h.mf<7)?.f;
    // These are the actual supplied h3full logs, not the longer capture claimed in TASK.md.
    if(run==='h3full') { assert.equal(rec.laterBoxes,0); assert.equal(rec.maxBoxMotion,7); }
    all.push(rec); const {frames,...summary}=rec; console.log(JSON.stringify(summary));
  }
}
if(output) fs.writeFileSync(output,JSON.stringify(all,null,2)+'\n');
