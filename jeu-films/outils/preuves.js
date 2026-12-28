// Les preuves des films qui expliquent (appelé par jeu-films/verifier.js) : tout calcul écrit ou dit est refait, et chaque dessin est compté et mesuré pendant qu'il se dessine.
// Un film appelle le pinceau (P.part, P.boite, P.oeuf, P.texte…) : ici on écoute ces appels, et on compare avec la vraie valeur, calculée à part.
'use strict';
const P = require('../pinceau.js'), G = require('../globe.js'), D = Math.PI / 180, NOMS = ['part', 'boite', 'oeuf', 'texte', 'etiquette', 'fraction', 'tete', 'renard', 'trait', 'soleil'];
const nombre = t => +String(t).replace('−', '-').replace('+', '').replace(',', '.').replace(/[()\s]/g, '');
// toute égalité écrite avec des chiffres : « 27 + 15 = 42 », « (−2) × (−3) = +6 », « − × + = − »
function egalites(t) {
  const L = [], N = '\\(?[+−]?\\d+(?:,\\d+)?\\)?', r = new RegExp('(' + N + ') ([+−×]) (' + N + ') = (' + N + ')', 'g'); let m;
  while ((m = r.exec(t))) { const a = nombre(m[1]), b = nombre(m[3]); L.push([m[0], (m[2] === '+' ? a + b : m[2] === '−' ? a - b : a * b) === nombre(m[4])]); }
  const s = /^([+−]) × ([+−]) = ([+−])$/.exec(t); if (s) L.push([t, (s[1] === s[2]) === (s[3] === '+')]); return L;
}
module.exports = function (S, crayon, ok) {
  let vus = 0; const pres = (a, b, e, t) => ok(Math.abs(a - b) <= e, t + ' : ' + a + ' au lieu de ' + b);
  function image(k, id, u, m, l) {      // ce que le film dessine à l'instant u
    const s = S[k].scenes.find(x => x.id === id), A = {}, vrais = {}; NOMS.forEach(n => { A[n] = []; vrais[n] = P[n]; P[n] = function () { const a = [].slice.call(arguments, 1); a.voit = arguments[0].globalAlpha; A[n].push(a); return vrais[n].apply(P, arguments); }; });
    try { s.dessin(crayon(k + '.' + id + ' preuve ' + u), { p: (a, b) => [a, b], k: 1, u, t: l || 1, m: m || {}, l: 960, h: 700, haut: 0, bas: 640, fige: false, Gestes: {} }); } finally { NOMS.forEach(n => { P[n] = vrais[n]; }); }
    A.mots = A.texte.map(a => a[0]).concat(A.etiquette.map(a => a[0])); A.mots.forEach(t => egalites(t).forEach(e => { vus++; ok(e[1], k + '.' + id + ' : calcul faux ' + e[0]); })); return A;
  }
  // 1. toutes les phrases et toutes les images de tous les films dessinés
  Object.keys(S).filter(k => S[k].peint).forEach(k => S[k].scenes.forEach(s => { JSON.stringify(s).split('"').forEach(t => egalites(t).forEach(e => { vus++; ok(e[1], k + '.' + s.id + ' : calcul faux ' + e[0]); })); for (let u = 0; u <= s.dit.length + 2; u += 0.25) image(k, s.id, u, {}); }));
  // 2. la tarte : une part sur n est un vrai secteur de 1/n, et le nombre du bas compte les parts
  const large = a => a[4] - a[3]; if (S.moitie) {
    [['demi', 3.9, 2], ['quatre', 3.99, 4], ['quart', 2.9, 4]].forEach(([id, u, n]) => { const A = image('moitie', id, u, { quatre: 1 }); ok(A.part.length === n, 'moitie.' + id + ' : ' + A.part.length + ' parts'); A.part.forEach(a => pres(large(a), 1 / n, 1e-9, 'moitie.' + id + ' : une part')); A.fraction.forEach(f => ok(f[0] === 1 && f[1] === n, 'moitie.' + id + ' : 1/' + f[1])); });
    for (let u = 2; u <= 3; u += 0.02) { const A = image('moitie', 'invite', u), n = A.fraction[0][1]; ok(A.part.length === n && A.tete.length === n && n >= 4 && n <= 12, 'moitie.invite : ' + n + ' en bas, ' + A.part.length + ' parts, ' + A.tete.length + ' amis'); A.part.forEach(a => pres(large(a), 1 / n, 1e-9, 'moitie.invite')); } ok(image('moitie', 'invite', 3).fraction[0][1] === 12, 'moitie.invite : douze à la fin');
    { const A = image('moitie', 'piege', 4), g = A.part.filter(a => large(a) === 0.25), d = A.part.filter(a => large(a) === 0.5); ok(d.length === 1 && g.length === 2 && g.every(a => a[2] === d[0][2] && a[0] === d[0][0] && Math.abs(a[1] - d[0][1]) < 1e-6) && g.map(a => a[3]).sort().join() === '0,0.25', 'moitie.piege : deux quarts recouvrent le demi'); }
    [0, 0.2, 0.5, 0.8, 1].forEach(v => { const A = image('moitie', 'cent', 2.2, { cent: v }), p = A.part.find(a => a[2] === 225 && large(a) < 0.9), n = +/De quoi servir (\d+)/.exec(A.mots.join('|'))[1]; pres(n * large(p), 1, 0.06, 'moitie.cent : ' + n + ' amis'); }); { const p = image('moitie', 'cent', 3, { cent: 0.3 }).part.find(a => large(a) < 0.9); pres(large(p), 0.01, 1e-9, 'moitie.cent : un centième'); }
    { const A = image('moitie', 'fin', 2), p = A.part.filter(a => large(a) < 0.9), f = A.fraction; ok(p.length === 4 && f.length === 4, 'moitie.fin'); p.forEach((a, i) => pres(large(a) * f[i][1], 1, 1e-9, 'moitie.fin : 1/' + f[i][1])); }
    { const A = image('moitie', 'ecris', 1), x = A.part.slice().sort((a, b) => a[0] - b[0]); ok(large(x[0]) === 0.25 && large(x[1]) === 0.5 && x[0][2] === x[1][2], 'moitie.ecris : le quart à gauche, le demi à droite, dans la même tarte'); ok(S.moitie.scenes.find(s => s.id === 'ecris').geste.mot === '<' && 1 / 4 < 1 / 2, 'moitie.ecris : le signe'); }
  }
  // 3. les œufs : on les compte à chaque instant ; pas un ne se perd
  if (S.retenue) {
    const c = S.retenue.calcul, tout = c.a + c.b, compte = (id, u, m) => { const A = image('retenue', id, u, m); return A.boite.reduce((n, a) => n + a[3], 0) + A.oeuf.length; }; ok(c.a === 27 && c.b === 15 && c.a % 10 + c.b % 10 >= 10 && tout % 10 < c.b % 10, 'retenue : il faut une vraie retenue, et un vrai emprunt');
    [['deux', 1.6], ['deux', 3], ['seuls', 0.5], ['seuls', 3], ['monte', 0.5], ['monte', 1.5], ['monte', 3], ['manque', 0.5], ['manque', 3.5], ['ouvre', 1.5], ['ouvre', 2.1], ['ouvre', 2.5], ['ouvre', 3], ['donne', 0.5], ['donne', 1.7]].forEach(([id, u]) => { const n = compte(id, u); ok(n === tout, 'retenue.' + id + ' à ' + u + ' : ' + n + ' œufs dessinés au lieu de ' + tout); });
    for (let u = 0; u <= 4; u += 0.1) { const n = compte('boite', u); ok(n === 22, 'retenue.boite à ' + u.toFixed(1) + ' : ' + n + ' œufs au lieu de 22'); } const p = P.creux(9, 1); ok([...Array(10)].map((_, i) => P.creux(i, 1).join()).filter((x, i, l) => l.indexOf(x) === i).length === 10 && p.length === 2, 'une boîte de dix a dix places'); ok(+S.retenue.scenes.find(s => s.id === 'ecris').geste.mot === Math.floor(tout / 10), 'retenue.ecris : les dizaines');
  }
  // 4. le ciel : la maison face au Soleil à midi, à la limite de l'ombre à 6 h et 18 h, dans le noir à minuit ; et Hawaï au jour quand il est minuit ici
  if (S.jour) {
    const j = S.jour.calcul, jour = (h, q) => { const e = j.terre(h), z = G.point(q[0], q[1], e); return z[0] * e.soleil[0] - z[1] * e.soleil[1] + z[2] * e.soleil[2]; }, C = Math.cos(j.maison[1] * D); [[12, C], [6, 0], [18, 0], [24, -C], [21, -C * Math.SQRT1_2], [9, C * Math.SQRT1_2]].forEach(([h, v]) => pres(jour(h, j.maison), v, 0.001, 'jour : la lumière à ' + h + ' h')); ok(jour(24, j.hawai) > 0.8, 'jour : Hawaï à notre minuit');
    for (let h = 0; h < 24; h += 0.5) { pres(jour(h, j.maison) / C, j.haut(h), 0.001, 'jour : la fenêtre et le globe à ' + h + ' h'); ok(G.point(j.maison[0], j.maison[1], j.terre(h))[2] > 0, 'jour : la maison se cache à ' + h + ' h'); } ok(j.cote(6) < -0.99 && j.cote(18) > 0.99, 'jour : le Soleil se lève à l’est, à gauche quand on regarde le sud'); { const a = G.point(0, 0, j.terre(12)), b = G.point(90, 0, j.terre(12)); ok(a && b && G.point(2.35, 48.86, j.terre(12))[0] < -0.6, 'jour : midi, côté Soleil'); const x = G.point(2.35, 48.86, j.terre(15)); ok(x[1] > G.point(2.35, 48.86, j.terre(12))[1] , 'jour : la Terre tourne vers l’est'); }
  }
  // 5. les saisons
  if (S.ete) {
    const e = S.ete.calcul; pres(e.axe, 23.4, 1e-9, 'ete : l’axe'); pres(e.distance(0), 147.1, 0.15, 'ete : début janvier'); pres(e.distance(Math.PI), 152.1, 0.15, 'ete : début juillet'); pres(e.ete, 64.5, 0.1, 'ete : le Soleil de juin'); pres(e.hiver, 17.7, 0.1, 'ete : le Soleil de décembre'); const r = e.tache(e.hiver) / e.tache(e.ete); ok(r > 2.8 && r < 3, 'ete : presque trois fois plus large ' + r); pres(e.duree(1), 16.17, 0.05, 'ete : le jour de juin'); pres(e.duree(-1), 8.24, 0.05, 'ete : le jour de décembre');
    { const L = [0, 1].map(i => { const A = image('ete', 'rayons', i ? 2 : 1); return A.trait.find(t => t[0][0][1] === t[0][1][1] && t[0][0][0] < 500)[0]; }), l = L.map(q => q[1][0] - q[0][0]); pres(l[1] / l[0], r, 0.01, 'ete.rayons : la tache dessinée'); }
    { const A = image('ete', 'penche', 3), t = A.trait.find(x => x[0][0][0] !== x[0][1][0])[0], a = Math.atan2(t[1][0] - t[0][0], Math.abs(t[1][1] - t[0][1])) / D; pres(Math.abs(a), 23.4, 0.01, 'ete.penche : l’axe dessiné'); ok(A.mots.includes('23,4°'), 'ete.penche : 23,4° écrit'); } ok(image('ete', 'loin', 3).mots.includes('152 millions de km') && image('ete', 'loin', 2).mots.includes('147 millions de km'), 'ete.loin : les distances lues');
    [0, 0.25, 0.5, 0.75, 1].forEach(f => { const A = image('ete', 'cote', 1 + f), t = A.trait.filter(x => x[0].length === 2 && x[1] === '#fff3d6').map(x => Math.atan2(x[0][1][0] - x[0][0][0], x[0][0][1] - x[0][1][1]) / D); ok(t.length >= 2 && t.every(a => Math.abs(a - 23.4) < 0.01), 'ete.cote : l’axe garde sa direction ' + t); }); const nord = f => { const q = e.place(f); return Math.sin(23.4 * D) * q.sol[0] + 0 * q.sol[1]; }; ok(nord(1) > 0.35 && nord(0) < -0.35, 'ete : le nord vers le Soleil en juin, loin en décembre');
    ['idee', 'cote', 'loin', 'fin'].slice(1).forEach(id => ok(/échelle|trop gros/.test(image('ete', id, 1).mots.join()), 'ete.' + id + ' : dire que ce n’est pas à l’échelle'));
  }
  // 6. moins par moins : le renard s'arrête sur la case du produit, et l'escalier monte toujours de deux
  if (S.moins) {
    const c = S.moins.calcul, fin = { avance: [3, 2, 3], recule: [3, -2, 3], envers: [4, 2, -3], deux: [4, -2, -3] }; Object.keys(fin).forEach(id => { const [u, v, t] = fin[id], A = image('moins', id, u, { recule: 1, deux: 0.875 }); pres(A.renard[0][0] + 14, c.xDe(v * t), 0.01, 'moins.' + id + ' : la case'); ok(A.mots.includes(c.phrase(v, t)), 'moins.' + id + ' : le calcul écrit'); ok(A.renard[0][3] === 1, 'moins.' + id + ' : il regarde toujours devant lui'); });
    { const A = image('moins', 'casse', 0.2), l = A.mots.filter(t => /^([+−]\d|0)$/.test(t)).map(nombre); ok(['-6', '-4', '-2', '0', '2', '4', '6'].every(x => l.includes(+x)), 'moins : l’escalier ' + l); c.lignes.forEach((k, i) => i && ok(-2 * k - -2 * c.lignes[i - 1] === 2, 'moins : deux de plus à chaque marche')); } ok(!image('moins', 'suite', 2.5).mots.includes('+2') && +S.moins.scenes.find(s => s.id === 'suite').geste.mot === -2 * -1, 'moins.suite : la réponse reste cachée'); ok(c.choisi({ deux: 0.875 }) === 6, 'moins : le drapeau');
  }
  // 7. la corde : moitié de longueur, double de vitesse
  if (S.corde) {
    const c = S.corde.calcul; ok(c.hz(60) === 220 && c.hz(30) === 440 && c.hz(20) === 660 && (c.x[0] + c.x[1]) / 2 === c.x[2], 'corde : la fréquence'); ok(+S.corde.scenes.find(s => s.id === 'ecris').geste.mot === 2 * c.la, 'corde.ecris'); const g = S.corde.scenes.filter(s => s.geste && s.geste.type === 'pincer').map(s => s.geste); g.forEach(q => pres(q.note, c.la * (c.x[1] - c.x[0]) / (q.corde[1][0] - q.corde[0][0]), 1e-9, 'corde : la note d’une corde')); S.corde.scenes.forEach(s => Object.values(s.sons || {}).forEach(x => ok(!/corde:/.test(x) || +x.slice(6) >= 40, 'corde : un son trop grave ' + x)));
  }
  ok(vus > 20, 'les calculs n’ont pas été vus (' + vus + ')'); return vus;
};
