// La règle en équilibre (lois-balance.js, balance.js), refaite avec de vrais poids, en grammes et en millimètres. verifier.js l'appelle : preuvesBalance(ok).
// Poids lus en extrait : une brique de 2 sur 4, 2,31 g ; une règle de 30 cm en plastique, 16 à 25 g. On prend la règle la plus lourde : c'est elle qui gêne le plus.
'use strict';
module.exports = ok => {
  const Q = global.LoisBalance, E = global.Essais.balance, BRIQUE = 2.31, REGLE = 25, PAS = 30;
  // chaque brique pèse pour elle-même ; la règle, coupée en tranches de 1 mm, aussi. L'appui va de -demi à +demi ; decale : le milieu de la règle n'est pas sur l'appui. Rend le côté qui descend
  const vraie = (l, demi, decale = 0) => { const m = []; for (let x = -150; x < 150; x++) m.push([x + 0.5 + decale, REGLE / 300]); l.forEach(p => { for (let i = 0; i < p.n * 2; i++) m.push([p.c * p.k * PAS + decale, BRIQUE]); }); const tour = bord => m.reduce((s, [x, g]) => s + g * (x - bord), 0); return tour(demi) > 1e-6 ? 1 : tour(-demi) < -1e-6 ? -1 : 0; };
  const FIN = 2.4, LARGE = 6.4;      // une rangée de plots de 4,8 mm ; deux rangées, à 8 mm l'une de l'autre
  // sur un appui parfait, les deux façons de compter sont toujours d'accord
  for (let a = 1; a < 4; a++) for (let b = 1; b < 4; b++) for (let k = 1; k <= 6; k++) for (let q = 1; q <= 6; q++) { const l = [{ c: -1, n: a, k }, { c: 1, n: b, k: q }]; ok(vraie(l, 0) === Q.sens(l), a + '×' + k + ' contre ' + b + '×' + q); }
  Q.DEFIS.forEach((D, niv) => D.forEach((f, i) => { const t = 'défi ' + niv + '.' + i, bonnes = []; for (let k = 1; k <= Q.LONG[niv]; k++) { if (f.fixe.some(p => p.c > 0 && p.k === k)) continue; if (vraie(f.fixe.concat([{ c: 1, n: f.n, k }]), 0) === 0) bonnes.push(k); } ok(bonnes.join() === String(f.bon), t + ' : une seule place, ' + bonnes); ok(f.bon > 1 && f.fixe.every(p => p.k <= Q.LONG[niv] && p.k > 0), t + ' : sur la règle, et pas trouvé d’avance'); }));
  // la vraie table : sur l'appui fin, un pas de trop ou de moins penche toujours, même si la règle est de travers d'un millimètre ; sur un appui large, non. D'où « deux briques minces », et la première raison de l'écart
  let trompe = 0; Q.TABLE.forEach((T, niv) => {  const l = k => [{ c: -1, n: T.g, k: T.k }, { c: 1, n: T.d, k }]; ok(T.g * T.k === T.d * T.bon && T.bon <= Q.LONG[niv], 'la table ' + niv + ' : ' + T.bon + ' pas'); ok(T.bon * PAS + 8 < 150, 'la règle de 30 cm est assez longue'); ok(vraie(l(T.bon), FIN) === 0, 'la table ' + niv + ' : à plat'); [-1, 1].forEach(s => [-1, 0, 1].forEach(d => ok(vraie(l(T.bon + s), FIN, d) === s, 'la table ' + niv + ' : un pas ' + (s > 0 ? 'de trop' : 'de moins') + ' penche, règle décalée de ' + d + ' mm'))); if (vraie(l(T.bon + 1), LARGE) === 0) trompe++; });
  ok(trompe > 0, 'un appui large peut cacher l’erreur d’un pas'); ok(vraie([{ c: -1, n: 2, k: 3 }, { c: 1, n: 1, k: 6 }], FIN, 4) !== 0, 'une règle mal centrée ment');
  // ce que disent les questions du début et la règle « + », refusée par l'enfant
  ok(vraie([{ c: -1, n: 2, k: 2 }, { c: 1, n: 1, k: 2 }], 0) === -1 && vraie([{ c: -1, n: 2, k: 1 }, { c: 1, n: 1, k: 5 }], 0) === 1 && vraie([{ c: -1, n: 3, k: 1 }, { c: 1, n: 1, k: 4 }], 0) === 1, 'qui descend au début'); ok(2 + 3 === 5 && 3 + 2 === 5 && 1 + 6 === 7, 'les sommes ne sont pas égales');
  // une pile de trois paquets ne se renverse pas quand la règle penche : son milieu reste au-dessus de son pied
  const angle = Math.asin(6.5 * 0.4 / (4.7 * E.PAS)); ok(Math.tan(angle) * (4 * 1.2 / 2) < 1 && Math.tan(Math.asin(6.5 * 0.4 / (6.7 * E.PAS))) * (6 * 1.2 / 2) < 1, 'les piles penchées ne se renversent pas');
};
