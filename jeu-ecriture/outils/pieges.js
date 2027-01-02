// Une main qui tremble : pour chaque question, en français (série 9) ou en anglais (série e), la bonne réponse et chaque piège sont écrits par une main d'enfant simulée (taille, place, tremblement).
//   node jeu-ecriture/outils/pieges.js [essais=6] [390x844] [9|e]     La bonne réponse doit passer, sans être prise pour un piège ; un piège ne doit pas passer pour la bonne réponse.
'use strict';
const { chromium } = require('playwright'), C = require('../../outils-jeux/tous.js');
const N = +process.argv[2] || 6, [W, H] = (process.argv[3] || '390x844').split('x').map(Number), SERIE = process.argv[4] || '9';
let graine = 7; const h = () => { graine = (graine * 16807) % 2147483647; return graine / 2147483647 * 2 - 1; };
function main(P, k) {      // k : pixels par unité du modèle
  const s = 1 + 0.07 * h(), dx = 14 * k * h(), dy = 9 * k * h(), a = [h(), h(), h()], c = [h() * 3, h() * 3, h() * 3], X = P[0].x, Y = P[0].y;
  let l = 0; return P.map((p, i) => { if (i) l += Math.hypot(p.x - P[i - 1].x, p.y - P[i - 1].y) / k; const t = l / 60;
    return { x: X + (p.x - X) * s + dx + 7 * k * (a[0] * Math.sin(t + c[0]) + 0.6 * Math.sin(2.3 * t + c[1])), y: Y + (p.y - Y) * s + dy + 7 * k * (a[1] * Math.sin(1.2 * t + c[2]) + 0.6 * Math.sin(2.1 * t + c[0])) }; });
}
(async () => {
  const s = await C.serveur(), nav = await chromium.launch(), r = { bon: [0, 0], pris: 0, piege: [0, 0, 0], detail: {} };
  const liste = []; global.window = {}; ['../../ecriture/cursive.js', '../modeles.js', '../petits.js', '../grands.js', '../annees.js', '../english.js'].forEach(f => require(f));
  window.Modeles.ETAPES[SERIE].forEach(e => e.fiches.forEach((f, i) => { if (f.q && Object.keys(f.q.pieges).length) liste.push([e.id, i, f.txt, Object.keys(f.q.pieges)]); }));
  await Promise.all([0, 1, 2, 3].map(async () => {
    const p = await nav.newPage({ viewport: { width: W, height: H } }); if (SERIE === 'e') await p.addInitScript(() => localStorage.setItem('joueurs-langue', '{"l":"en"}')); await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-ecriture/'); await p.waitForFunction(() => window.CahierEcriture);
    const ecrit = async (id, rg, mot) => {
      const P = await p.evaluate(([id, rg, mot, s]) => { CahierEcriture.va(s, id, rg, 0); return mot ? CahierEcriture.piege(mot)[0] : CahierEcriture.attendu(); }, [id, rg, mot, SERIE]), k = await p.evaluate(() => CahierEcriture.etat().k), Q = main(P, k);
      return p.evaluate(Q => { const t = document.querySelector('#encre'), ev = (n, q, i) => t.dispatchEvent(new PointerEvent(n, { pointerId: 1, pointerType: 'mouse', button: 0, clientX: q.x, clientY: q.y, bubbles: true, cancelable: true })); ev('pointerdown', Q[0]); for (let i = 2; i < Q.length; i += 2) ev('pointermove', Q[i]); ev('pointermove', Q[Q.length - 1]); ev('pointerup', Q[Q.length - 1]); const e = CahierEcriture.etat(); return { raison: e.raison, entier: e.ti > 0 || e.fini, conseil: e.conseil.replace(/\u00a0/g, ' '), q: e.q }; }, Q);
    };
    while (liste.length) {
      const [id, rg, txt, pg] = liste.shift(); r.detail[txt] = { ok: 0, pris: 0 };
      for (let n = 0; n < N; n++) { const e = await ecrit(id, rg, ''); r.bon[1]++; if (e.raison === 'ok') { r.bon[0]++; r.detail[txt].ok++; } if (e.raison === 'piege') { r.pris++; r.detail[txt].pris++; } }
      for (const m of pg) for (let n = 0; n < Math.ceil(N / 2); n++) { const e = await ecrit(id, rg, m); r.piege[1]++; const passe = e.raison === 'ok' && e.entier; if (e.raison === 'piege') r.piege[0]++; if (passe) { r.piege[2]++; r.detail[txt]['passe ' + m] = (r.detail[txt]['passe ' + m] || 0) + 1; } }
    }
  }));
  await nav.close(); s.close();
  console.log('bonne réponse acceptée au premier trait : ' + r.bon.join('/') + ', prise pour un piège : ' + r.pris + '\npiège reconnu : ' + r.piege[0] + '/' + r.piege[1] + ', passé pour la bonne réponse : ' + r.piege[2]);
  Object.keys(r.detail).forEach(t => { const d = r.detail[t]; if (d.ok < N || Object.keys(d).length > 2) console.log('  ' + t + ' ' + JSON.stringify(d)); });
  process.exit(r.pris > 0.02 * r.bon[1] || r.piege[2] > 0.05 * r.piege[1] ? 1 : 0);
})();
