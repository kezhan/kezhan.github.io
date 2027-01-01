#!/usr/bin/env node
// node jeu-3d-chateau/verifier.js : contrôle les trente-deux missions sans navigateur (node 22.7 ou plus récent).
//   – chaque question a une seule bonne réponse, des réponses différentes et une explication pour chaque erreur ;
//   – les missions chiffrées sont recalculées ici, à part : CALCULS donne la réponse attendue de chaque étape chiffrée ;
//   – les curseurs peuvent s'arrêter sur la bonne valeur, n'y sont pas déjà, et chaque dessin se trace sans erreur pour chaque valeur ;
//   – les suites de causes ont un seul ordre et une aide par rang.
'use strict';
let faits = 0, rates = 0;
const ok = (v, quoi) => { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; };
// clé : « liste.rang » ; les huit de donnees9.js, puis celles de donnees-neuves.js
const CALCULS = {
  '9.0': [4 * 10, 68 / 10, null, 40 / 5, 1000 / 100],
  '9.1': [4 * 40, `${Math.floor(160 / 60)} min ${160 % 60} s`, (40 / 10) ** 2, 40 * 40, `Par ${(80 * 80) / (40 * 40)}`],
  '9.2': [13 - 1, Math.hypot(3, 4), 'Droit', Math.hypot(6, 8), '5, 12 et 13'],
  '9.3': [Math.hypot(9, 12), 1500 / 30, Math.hypot(16, 12), null, null],
  '9.4': [30 * 2 * 1, 30 * 2 * 9, 540 * 2.5, 90 * 6 / 18],
  '9.5': [Math.sqrt(25) * 3.6, `${Math.floor(18 / 4)} h ${(18 / 4 % 1) * 60} min`, 5400 / 60, 5400 / (60 + 120), 36000 / (180 * 4) > 30 ? 'La farine' : 'L’eau', null],
  '9.6': [null, 70 / (40 / 2), 10000 / 100, 2 * 10 * 100 / 1000, 180],
  '9.7': [null, null, 'Le XIIIe siècle', 1492 - 476, null],
  '6.0': [null, 4, 4 - 2, 5 - 2],
  '6.1': [5 + 3, 10 - 6, 10 - 3, 12 / 2],
  '6.3': [null, 2 * 4, 12 - 8],
  '7.8': [3 * 10 + 4, 50 / 10, 34 - 20, 20 / 4],
  '7.9': [6 * 8, 48 / 4, 1196 + 12, null]
};
const nombre = t => +t.replace(/^À /, '').replace(/(\d)[ \u00a0](?=\d{3})/g, '$1').replace(',', '.').match(/^\d+(\.\d+)?/)?.[0];
(async () => {
  const { VUES, NOMS, GENS } = await import('./donnees.js'), { MISSIONS, SERIES, marche0 } = await import('./marches.js'), { M9 } = await import('./donnees9.js');
  ok(SERIES.map(a => MISSIONS[a].length).join() === '9,4,4,5,5,5', 'missions par marche : ' + SERIES.map(a => MISSIONS[a].length));
  const cles = SERIES.flatMap(a => MISSIONS[a].map(m => m.cle.join('.'))); ok(new Set(cles).size === 32 && cles.length === 32, 'une clé par mission, sans oubli : ' + cles);
  for (const [l, n] of [[4, 9], [6, 4], [7, 10], [9, 8], [11, 1]]) for (let i = 0; i < n; i++) ok(cles.includes(l + '.' + i), 'mission perdue : ' + l + '.' + i);
  const rien = () => false; for (const [porte, niveau, attendu] of [[4, 0, 4], [4, 4, 4], [4, 5.5, 4], [7, 0, 7], [7, 6.5, 6], [7, 7.2, 7], [7, 8.5, 8], [7, 9.5, 9], [7, 11, 11]]) ok(marche0(porte, niveau, rien) === attendu, `première marche ${porte}, niveau ${niveau}`);
  ok(marche0(4, 5.5, a => a === 4) === 6, 'maternelle finie : on passe à la suite'); ok(marche0(7, 7, () => true) === 11 && marche0(4, 4, () => true) === 4, 'tout est fini');
  for (const m of MISSIONS[4]) for (const E of m.etapes) ok(!/\d/.test(E.dis) && !(E.options || []).some(o => o.txt), 'première marche, rien à lire ni à compter : ' + E.dis);
  const T = {}; let traces = 0; for (const k of ['trait', 'boite', 'point', 'etq']) T[k] = (...a) => { traces++; ok(!JSON.stringify(a).includes('null') && !/undefined|NaN/.test(a.join()), 'dessin : ' + k + ' ' + a.join(' ; ')); };
  for (const s of SERIES) {
    MISSIONS[s].forEach((m, i) => {
      ok(m.titre && m.retiens && m.image && m.decor, `${s}.${i + 1} incomplète`);
      m.etapes.forEach((E, e) => {
        const ou = `${s}.${i + 1}.${e + 1}`, v = E.vue; ok(!v || typeof v === 'object' || VUES[v], ou + ' vue inconnue'); ok(E.dis, ou + ' sans consigne');
        for (const z of E.zones || (E.zone ? [E.zone] : [])) ok(NOMS[z], ou + ' zone inconnue ' + z);
        if (E.options) { ok(E.options.filter(o => o.ok).length === (E.t === 'libre' ? 0 : 1), ou + ' une seule bonne réponse'); ok(new Set(E.options.map(o => o.txt || o.alt)).size === E.options.length, ou + ' réponses en double'); E.options.forEach(o => ok(o.ok || o.aide || (E.t === 'libre' && o.fait), ou + ' erreur sans explication : ' + o.txt)); }
        if (E.dessine) E.dessine(T); if (E.resout) E.resout(T);
        if (E.t === 'regle') {
          const n = Math.round((E.max - E.min) / E.pas), vals = Array.from({ length: n + 1 }, (_, k) => Math.round((E.min + k * E.pas) * 10) / 10);
          ok(vals.includes(E.bon), ou + ' valeur hors du curseur'); ok(E.val !== E.bon && vals.includes(E.val), ou + ' départ du curseur');
          for (const x of vals) { E.bouge(x, T); ok(E.dit(x), ou); if (x !== E.bon) { const a = (x < E.bon ? E.moins : E.plus)(x); ok(a && !/undefined|NaN/.test(a), ou + ' aide'); } }
        }
        if (E.t === 'chaine') { ok(E.cartes.map(c => c.rang).sort().join() === E.cartes.map((_, k) => k).join(), ou + ' rangs'); ok(E.aides.length === E.cartes.length, ou + ' aides'); ok(E.cartes.some((c, k) => c.rang !== k), ou + ' déjà rangée'); }
        if (E.mot) ok(!E.dis.includes(E.mot) && !E.aide.includes(E.mot), ou + ' le mot à lire est dit');
        const calcul = CALCULS[m.cle.join('.')]; if (calcul) {
          const c = calcul[e]; ok(c !== undefined, ou + ' sans calcul'); if (c === null) { ok(['touche', 'chaine', 'perso'].includes(E.t), ou + ' devrait être calculée'); return; }
          if (E.t === 'regle') ok(E.bon === c, `${ou} : ${E.bon}, attendu ${c}`);
          else if (typeof c === 'string') ok(E.options.find(o => o.ok).txt === c, ou + ' attendu ' + c);
          else E.options.forEach(o => { const x = nombre(o.txt); ok((x === c) === !!o.ok && !Number.isNaN(x), `${ou} : « ${o.txt} », attendu ${c}`); });
        }
      });
    });
  }
  const droit = t => { const [a, b, c] = t.match(/\d+/g).map(Number); return a * a + b * b === c * c; };
  M9[2].etapes[4].options.forEach(o => ok(droit(o.txt) === !!o.ok, 'triangle ' + o.txt));
  M9[6].etapes[4].options.forEach(o => { const d = nombre(o.txt); ok((d > 150 && d < 200) === !!o.ok, 'place du trébuchet ' + o.txt); });
  console.log(`${faits} contrôles, ${traces} tracés, ${rates ? rates + ' échec(s)' : 'tout est bon'}`); process.exit(rates ? 1 : 0);
})();
