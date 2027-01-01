// Le contrôle des marches douces des vrais lieux (secrets3d.js) : la maternelle (petit), cp et ce2. Chaque verifier.js l'appelle : require('../outils-jeux/marches.js')(S.LISTE, ok). Chaque calcul est refait, chaque dessin existe.
'use strict';
const src = require('fs').readFileSync(require('path').join(__dirname, '../joueurs/petits-dessins.js'), 'utf8').replace(/export const/g, 'var'), { PETITS, OBJETS } = new Function(src + ';return { PETITS, OBJETS };')();
const nombres = t => (t.replace(/(\d) (?=\d{3}(?!\d))/g, '$1').match(/\d+/g) || []).map(Number);
// « 4 + 3 + 1 », « 6 × 4 », « 60 ÷ 5 »
function calcul(t) { const m = t.replace(/(\d) (?=\d{3}(?!\d))/g, '$1').trim(); if (!/^\d+( [+−×÷] \d+)*$/.test(m)) return NaN; const p = m.split(' '); let v = +p[0]; for (let i = 1; i < p.length; i += 2) { const b = +p[i + 1]; v = p[i] === '+' ? v + b : p[i] === '−' ? v - b : p[i] === '×' ? v * b : v / b; } return v; }
// sansPetit : les secrets dont l'étape de départ se fait déjà sans lire ni compter par écrit
module.exports = function (LISTE, ok, sansPetit) {
  const sans = k => LISTE.filter(s => !s[k]).map(s => s.id).join(); ['petit', 'cp', 'ce2'].forEach(k => ok(sans(k) === (k === 'petit' && sansPetit || ''), 'sans étape ' + k + ' : ' + sans(k)));
  const cote = [0, 0];
  LISTE.forEach(s => {
    const q = s.petit; if (q) {
      ok(q.choix.length === 2 && q.choix[q.bon] && q.choix.every(c => PETITS[c[0]] && c[1]) && q.choix[0][0] !== q.choix[1][0], s.id + ' : deux images'); cote[q.bon]++;
      [q.q, q.aide, q.histoire, q.vrai].forEach(t => ok(t && t.length < 105 && t.split(/[.!?] /).every(p => p.split(' ').length < 16) && !/\d|'/.test(t), s.id + ' : court, sans nombre : ' + t));
    }
    ['cp', 'ce2'].forEach(k => {
      const e = s[k], nom = s.id + ' ' + k; if (!e) return; const mots = e.choix && typeof e.choix[0] === 'string';
      [e.q, e.aide, e.histoire, e.formule].forEach(t => ok(t && !/'/.test(t), nom + ' : le texte : ' + t)); ok(e.q.length < 150 && e.aide.length < 130 && e.histoire.length < 160, nom + ' : court'); ok(!/\b[3-9] ans\b|\b(CP|CE1|CE2|CM1|CM2|maternelle)\b/.test(e.q + e.aide + e.histoire + e.formule), nom + ' : ni âge ni classe');
      if (e.choix) ok(e.choix.length === 3 && new Set(e.choix).size === 3 && (mots ? e.choix[e.bon] : e.choix.includes(e.bon)), nom + ' : trois réponses'); else ok(Number.isInteger(e.bon) && e.bon > 0 && e.bon < 9999 && e.unite, nom + ' : un nombre et son unité');
      if (k === 'cp') ok(e.objets && e.choix && e.bon <= 20, nom + ' : des choses à compter, trois nombres'); ok(mots || !nombres(e.aide).includes(e.bon) || /^(tourne|echiquier)$/.test(s.id), nom + ' : l’aide ne donne pas la réponse : ' + e.aide);
      if (!/=/.test(e.formule) || mots || e.bon === 1600) return; const c = e.formule.split(' = '), v = c.map(calcul); ok(c.length === 2 && v[0] === v[1], nom + ' : ' + e.formule); ok(nombres(e.formule).includes(e.bon), nom + ' : la réponse est dans la formule');
      if (e.objets) { const [d, ...l] = e.objets, r = l.map(x => typeof x === 'number' ? 'o'.repeat(x) : x), tout = r.join(''), pale = tout.replace(/o/g, '').length, clair = tout.length - pale; ok(OBJETS[d], nom + ' : le dessin ' + d); ok(r.every(x => /^[ox]+$/.test(x)) && (e.dessous === 1 && r.length === 2 && (r[0].length - r[1].length === e.bon || clair === e.bon) || clair === e.bon || pale === e.bon || r.every(x => x.length === e.bon)), nom + ' : compter donne la réponse'); ok(tout.length <= 20 && (!e.dessous || r.every(x => x.length <= 8)), nom + ' : pas trop de choses'); }
    });
  });
  ok(cote.every(c => c >= Math.min(3, LISTE.length / 3)), 'la bonne image change de côté');
};
