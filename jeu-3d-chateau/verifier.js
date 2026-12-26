#!/usr/bin/env node
// node jeu-3d-chateau/verifier.js : contrôle les vingt-quatre missions sans navigateur (node 22.7 ou plus récent).
//   – chaque question a une seule bonne réponse, des réponses différentes et une explication pour chaque erreur ;
//   – la série difficile est recalculée ici, à part : CALCULS donne la réponse attendue de chaque étape chiffrée ;
//   – les curseurs peuvent s'arrêter sur la bonne valeur, n'y sont pas déjà, et chaque dessin se trace sans erreur pour chaque valeur ;
//   – les suites de causes ont un seul ordre et une aide par rang.
'use strict';
let faits = 0, rates = 0;
const ok = (v, quoi) => { faits++; if (!v) { rates++; console.log('  ✗ ' + quoi); } return v; };
const CALCULS = {
  0: [4 * 10, 68 / 10, null, 40 / 5, 1000 / 100],
  1: [4 * 40, `${Math.floor(160 / 60)} min ${160 % 60} s`, (40 / 10) ** 2, 40 * 40, `Par ${(80 * 80) / (40 * 40)}`],
  2: [13 - 1, Math.hypot(3, 4), 'Droit', Math.hypot(6, 8), '5, 12 et 13'],
  3: [Math.hypot(9, 12), 1500 / 30, Math.hypot(16, 12), null, null],
  4: [30 * 2 * 1, 30 * 2 * 9, 540 * 2.5, 90 * 6 / 18],
  5: [Math.sqrt(25) * 3.6, `${Math.floor(18 / 4)} h ${(18 / 4 % 1) * 60} min`, 5400 / 60, 5400 / (60 + 120), 36000 / (180 * 4) > 30 ? 'La farine' : 'L’eau', null],
  6: [null, 70 / (40 / 2), 10000 / 100, 2 * 10 * 100 / 1000, 180],
  7: [null, null, 'Le XIIIe siècle', 1492 - 476, null]
};
const nombre = t => +t.replace(/^À /, '').replace(/(\d)[ \u00a0](?=\d{3})/g, '$1').replace(',', '.').match(/^\d+(\.\d+)?/)?.[0];
(async () => {
  const { MISSIONS, VUES, NOMS } = await import('./donnees.js'), { M9 } = await import('./donnees9.js'); MISSIONS[9] = M9;
  const T = {}; let traces = 0; for (const k of ['trait', 'boite', 'point', 'etq']) T[k] = (...a) => { traces++; ok(!JSON.stringify(a).includes('null') && !/undefined|NaN/.test(a.join()), 'dessin : ' + k + ' ' + a.join(' ; ')); };
  for (const s of [4, 7, 9]) {
    ok(MISSIONS[s].length === 8, 'série ' + s + ' : huit missions');
    MISSIONS[s].forEach((m, i) => {
      ok(m.titre && m.retiens && m.image && m.decor, `${s}.${i + 1} incomplète`);
      m.etapes.forEach((E, e) => {
        const ou = `${s}.${i + 1}.${e + 1}`, v = E.vue; ok(!v || typeof v === 'object' || VUES[v], ou + ' vue inconnue'); ok(E.dis, ou + ' sans consigne');
        for (const z of E.zones || (E.zone ? [E.zone] : [])) ok(NOMS[z], ou + ' zone inconnue ' + z);
        if (E.options) { ok(E.options.filter(o => o.ok).length === 1, ou + ' une seule bonne réponse'); ok(new Set(E.options.map(o => o.txt)).size === E.options.length, ou + ' réponses en double'); E.options.forEach(o => ok(o.ok || o.aide, ou + ' erreur sans explication : ' + o.txt)); }
        if (E.dessine) E.dessine(T); if (E.resout) E.resout(T);
        if (E.t === 'regle') {
          const n = Math.round((E.max - E.min) / E.pas), vals = Array.from({ length: n + 1 }, (_, k) => Math.round((E.min + k * E.pas) * 10) / 10);
          ok(vals.includes(E.bon), ou + ' valeur hors du curseur'); ok(E.val !== E.bon && vals.includes(E.val), ou + ' départ du curseur');
          for (const x of vals) { E.bouge(x, T); ok(E.dit(x), ou); if (x !== E.bon) { const a = (x < E.bon ? E.moins : E.plus)(x); ok(a && !/undefined|NaN/.test(a), ou + ' aide'); } }
        }
        if (E.t === 'chaine') { ok(E.cartes.map(c => c.rang).sort().join() === E.cartes.map((_, k) => k).join(), ou + ' rangs'); ok(E.aides.length === E.cartes.length, ou + ' aides'); ok(E.cartes.some((c, k) => c.rang !== k), ou + ' déjà rangée'); }
        if (s === 9) {
          const c = CALCULS[i][e]; ok(c !== undefined, ou + ' sans calcul'); if (c === null) { ok(['touche', 'chaine'].includes(E.t), ou + ' devrait être calculée'); return; }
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
