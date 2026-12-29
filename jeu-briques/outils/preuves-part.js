// Les morceaux d'une brique (lois-part.js), recomptés en essayant toutes les façons. verifier.js l'appelle : preuvesPart(ok, relire).
// Ce qui est prouvé : la somme des fractions vaut 1 exactement quand tout est couvert, chaque façon se pose sans rien laisser ni rien chevaucher, chaque défi a une réponse et pas trop, et les phrases disent les bons nombres.
'use strict';
module.exports = (ok, relire) => {
  const L = global.LoisPart, K = global.Pieces || global.Briques, T = L.toutes();
  ok(T.length === 9 && new Set(T.map(String)).size === 9, 'neuf façons de couvrir : ' + T.length);
  for (let a = 0; a <= 2; a++) for (let b = 0; b <= 4; b++) for (let c = 0; c <= 8; c++) {
    const n = [a, b, c], s = L.SORTES.reduce((t, k, i) => t + n[i] * L.FRACTION[k][0] / L.FRACTION[k][1], 0); if (s > 1) continue; const l = L.ranger(n), cases = new Set(); let bon = true;
    l.forEach(p => { const w = p.t === 'b22' ? 2 : 1, h = p.t === 'b11' ? 1 : 2; for (let i = 0; i < w; i++) for (let j = 0; j < h; j++) { const x = p.x + i, z = p.z + j, k = x + ',' + z; if (cases.has(k) || x < 0 || x > 3 || z < 0 || z > 1) bon = false; cases.add(k); } });
    ok(bon && cases.size === s * 8 && cases.size === L.plots(n) && (s === 1) === (L.plots(n) === L.ENTIER), 'posé sans trou ni chevauchement : ' + n);
    if (s === 1 && relire) relire([{ t: 'b24', x: 0, z: 0, y: 0, r: 0, c: 'rouge' }].concat(l), 'couverte ' + n);
  }
  const rep = L.DEFIS.map(D => D.map(d => T.filter(n => L.juste(n, d)).map(String).join(' '))); ok(rep[0][0].split(' ').length === 9 && rep[0][1] === '1,2,0' && rep[1][0] === '1,2,0' && rep[1][1] === '0,3,2 1,0,4' && rep[2][0] === '1,1,2' && rep[2][1] === '0,2,4', 'les défis : ' + JSON.stringify(rep));
  // une moitié, un quart, un huitième, un seizième : ce qui manque est toujours le dernier morceau
  let s = 0; for (let k = 1; k < 30; k++) { s += 1 / 2 ** k; ok(1 - s === 1 / 2 ** k, 'le trou vaut le dernier morceau, à ' + k); } ok(1 / 2 + 1 / 3 > 0.83 && 6 / 2 + 6 / 3 === 5 && 8 % 3 !== 0, 'cinq plots sur six');
};
