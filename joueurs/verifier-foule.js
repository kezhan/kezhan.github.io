/* node joueurs/verifier-foule.js : what people say in the real places, checked without a browser. Exit code 1 if something is wrong. */
const fs = require('fs'), path = require('path'); (async () => {
  let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('  ✗ ' + t); } }, R = path.join(__dirname, '..');
  const src = fs.readFileSync(path.join(__dirname, 'rencontres.js'), 'utf8'), { RENCONTRES, choisir } = await import('data:text/javascript;base64,' + Buffer.from(src).toString('base64'));
  const LIEUX = ['paris', 'defense', 'athenes', 'notredame', 'kinneksbond', 'echternach', 'vianden', 'bock', 'pont', 'mullerthal', 'village', 'rue'], seen = {};
  for (const [id, qui, ou, dit, rep] of RENCONTRES) {
    ok(!seen[id], 'deux fois : ' + id); seen[id] = 1; ok(/^[pgv*]$/.test(qui), id + ' : qui ? ' + qui); ok(!ou || LIEUX.includes(ou), id + ' : lieu inconnu ' + ou);
    ok(dit.length <= 150, id + ' : trop long à écouter (' + dit.length + ')'); ok(rep.length > 1 && rep.length < 4, id + ' : deux ou trois réponses'); ok(new Set(rep.map(r => r[0])).size === rep.length, id + ' : deux fois la même réponse');
    for (const [a, b] of rep) { ok(a.length <= 36, id + ' : bouton trop long « ' + a + ' »'); ok(b.length > 14 && b.length <= 170, id + ' : réplique de ' + b.length); }
    ok(![dit, ...rep.flat()].some(t => /['"]|\.\.\./.test(t)), id + ' : apostrophes, guillemets ou points de suspension droits');
  }
  // every place declares its name, and somebody there has something of that place to say
  const noms = []; for (const d of ['jeu-3d-tour', 'jeu-3d-parthenon', 'jeu-3d-notredame', 'jeu-3d-luxembourg']) for (const f of fs.readdirSync(path.join(R, d)).filter(f => /^monde.*\.js$/.test(f))) { const m = fs.readFileSync(path.join(R, d, f), 'utf8').match(/foule: \{ lieu: '(\w+)'/); ok(m, d + '/' + f + ' : un lieu sans personne'); if (m) noms.push(m[1]); }
  noms.forEach(l => { ok(LIEUX.includes(l), 'lieu inconnu : ' + l); ok(RENCONTRES.some(r => r[2] === l), l + ' : personne ne parle de ce lieu'); });
  // meeting everybody: no story twice before all have been heard, and nobody without words
  for (const l of LIEUX) for (const s of [{ id: 'fille', petit: 1 }, { id: 'homme' }, { id: 'mamie', vieux: 1 }]) {
    const vus = {}, k = s.petit ? 'p' : s.vieux ? 'v' : 'g', tout = RENCONTRES.filter(r => (r[1] === '*' || r[1] === k) && (!r[2] || r[2] === l)).length; let bon = true;
    for (let i = 0; i < tout; i++) { const c = choisir(i * 13 + 5, s, l, vus, {}); if (!c.qui || !c.r || vus[c.r[0]]) bon = false; else vus[c.r[0]] = 1; } ok(bon && tout > 7, l + ', ' + s.id + ' : ' + tout + ' histoires, chacune une fois'); ok(choisir(3, s, l, vus, {}).r, l + ' : encore quelque chose à dire à la fin');
  }
  console.log(`${n} contrôles (${RENCONTRES.length} rencontres), ${ko} souci${ko > 1 ? 's' : ''}`); process.exit(ko ? 1 : 0);
})();
