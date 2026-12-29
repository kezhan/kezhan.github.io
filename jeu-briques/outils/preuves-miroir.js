// La façade et son miroir (lois-miroir.js), recomptés plot par plot. verifier.js l'appelle : preuvesMiroir(ok).
// Les briques sont à plat, côte à côte : elles ne s'accrochent pas entre elles, et ce n'est pas demandé.
// Ce qui est prouvé : chaque plot a son reflet de la même couleur et rien ne se chevauche ; recopier sans retourner donnerait une autre façade ; la porte touche la ligne ; les nombres de rangs, en les écrivant tous.
'use strict';
module.exports = ok => {
  const L = global.LoisMiroir, K = global.Briques;
  L.MOITIES.forEach((m, niv) => {
    const n = m[0].length, l = L.moitie(m, -1).concat(L.moitie(m, 1), L.ligne(m)), T = new Map(); ok(m.length === 3 && m.every(r => r.length === n) && n === (niv ? 3 : 2), 'trois rangs égaux');
    l.forEach(p => K.cases(p).forEach(c => { ok(!T.has(c + ''), 'niveau ' + niv + ' : rien ne se chevauche en ' + c); T.set(c + '', p.c); })); ok(T.size === 6 * (4 * n + 1), 'aucun trou : ' + T.size);
    T.forEach((c, k) => { const [x, z] = k.split(',').map(Number); ok(T.get([L.reflet(x + 0.5) - 0.5, z] + '') === c, 'le reflet de ' + k); });
    ok(m.some(r => r.join() !== r.slice().reverse().join()) && m.filter(r => r.join() !== r.slice().reverse().join()).length >= 3, 'niveau ' + niv + ' : sur chaque rang, recopier sans retourner se voit'); ok(m[2][0] === 'rouge' && m.flat().filter(c => c === 'rouge').length === 1, 'une seule porte, contre la ligne'); ok(new Set(m.flat()).size <= 5, 'cinq couleurs au plus');
  });
  for (const n of [1, 2, 3, 4, 5, 6]) for (const c of [2, 3]) { let tous = 0, pareils = 0; for (let k = 0; k < c ** n; k++) { const r = k.toString(c).padStart(n, '0'); tous++; if (r === [...r].reverse().join('')) pareils++; } ok(tous === L.rangs(n, c) && pareils === L.pareils(n, c), n + ' briques, ' + c + ' couleurs : ' + tous + ' et ' + pareils); }
  ok(L.rangs(4, 2) === 16 && L.pareils(4, 2) === 4, 'seize rangs, puis quatre');
};
