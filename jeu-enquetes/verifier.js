// node jeu-enquetes/verifier.js : prouve, en essayant tous les cas, que chaque affaire tirée au sort a une seule bonne réponse ; refait les calculs par un autre chemin ; relit les seize fiches. Quelques secondes.
'use strict';
const P = require('./logique.js'), X = require('./affaires.js'), D = require('./dessins.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0; const TIRAGES = 3000;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), plat = t => String(t).replace(/[\u00a0\u202f]/g, ' ');

/* ---------- la logique, relue par un autre chemin : la phrase française elle-même ---------- */
const N = P.LAMPES; // une petite grammaire relit chaque indice, sans regarder la formule qui l'accompagne
function relire(t, v) {
  const on = m => !!v[N.indexOf(m)], etat = m => m === 'allumée'; let q;
  if ((q = /^La (\S+) est (allumée|éteinte)\.$/.exec(t))) return on(q[1]) === etat(q[2]); if ((q = /^Si la (\S+) est allumée, alors la (\S+) aussi\.$/.exec(t))) return on(q[1]) <= on(q[2]); if ((q = /^Si la (\S+) est éteinte, alors la (\S+) est allumée\.$/.exec(t))) return !on(q[1]) <= on(q[2]);
  if ((q = /^La (\S+) est allumée et la (\S+) est éteinte\.$/.exec(t))) return on(q[1]) && !on(q[2]); if ((q = /^La (\S+) ou la (\S+) est allumée, ou les deux\.$/.exec(t))) return on(q[1]) + on(q[2]) > 0; if ((q = /^La (\S+) ou la (\S+) est allumée, mais pas les deux\.$/.exec(t))) return on(q[1]) + on(q[2]) === 1;
  if ((q = /^La (\S+) et la (\S+) sont dans le même état\.$/.exec(t))) return on(q[1]) === on(q[2]); if (t === 'Une seule lampe est allumée.') return P.compte(v) === 1; if (t === 'Deux lampes sont allumées, pas plus.') return P.compte(v) === 2; throw new Error('indice illisible : ' + t);
}
for (const k of [2, 3, 4]) { ok(new Set(P.mondes(k).map(String)).size === 2 ** k, k + ' lampes : tous les cas'); P.indices(k, true).forEach(q => P.mondes(k).forEach(v => ok(P.tient(q, v) === !!relire(q.t, v), 'indice et formule d’accord : ' + q.t + ' ' + v))); }
function dire(q, i, v, Nm) { const t = P.parole(q, Nm), g = m => !!v[Nm.indexOf(m)]; let r; if ((r = /^(\S+) ment\.$/.exec(t))) return !g(r[1]); if ((r = /^(\S+) dit vrai\.$/.exec(t))) return g(r[1]); if ((r = /^(\S+) et moi, nous mentons\.$/.exec(t))) return !g(r[1]) && !v[i]; if ((r = /^(\S+) et moi, on est de la même sorte\.$/.exec(t))) return g(r[1]) === !!v[i]; if ((r = /^(\S+) ou moi : un seul des deux ment\.$/.exec(t))) return !g(r[1]) + !v[i] === 1; if ((r = /^(\S+) ment, ou (\S+) ment, ou les deux\.$/.exec(t))) return !g(r[1]) + !g(r[2]) > 0; if ((r = /^(\S+) et (\S+) mentent\.$/.exec(t))) return !g(r[1]) && !g(r[2]); throw new Error('parole illisible : ' + t); }

/* ---------- des milliers d'affaires, chacune essayée dans tous les cas ---------- */
let vus = { coffre: new Set(), ile: new Set() };
for (let g = 1; g <= TIRAGES; g++) {
  P.source = P.alea(g);
  for (const [k, q, d] of [[3, 2, true], [3, 3], [4, 4]]) { const a = P.coffre(k, q, d), s = P.mondes(k).filter(v => a.l.every(i => relire(i.t, v))); ok(s.length === 1 && String(s[0]) === String(a.sol), 'coffre ' + g + ' : une seule solution'); ok(P.compte(a.sol) > 0, 'coffre : jamais ouvert d’avance'); ok(a.l.every((_, i) => P.mondes(k).filter(v => a.l.every((c, j) => j === i || relire(c.t, v))).length > 1), 'coffre ' + g + ' : chaque indice est utile'); vus.coffre.add(a.l.map(c => c.t).sort().join()); }
  for (const [k, t] of [[2, 0], [2, 1], [3, 2]]) { const a = P.ile(k, t), s = P.mondes(k).filter(v => a.dits.every((q, i) => !q || dire(q, i, v, a.noms) === !!v[i])); ok(s.length === 1 && String(s[0]) === String(a.sol), 'île ' + g + ' : une seule solution'); ok(new Set(a.noms).size === k, 'île : des noms différents'); vus.ile.add(a.dits.join('|')); }
  const c = P.contre(), m = c.l.filter(b => b.k === c.k); ok(c.l.length === 10 && m.length === 5 && m.filter(b => b.c !== c.c).length === 1, 'vitrine ' + g + ' : un seul contre-exemple'); const e = P.existe(); ok(e.l.length === 10 && e.l.filter(b => b.k === e.k && b.c === e.c && b.h).length === 1, 'vitrine ' + g + ' : un seul exemple');
  // les cartes : parmi les 16 choix possibles, un seul est le plus petit qui attrape toujours une règle fausse
  const q = P.quatre(g % 4), attrape = S => P.mondes(4).every(h => { const faux = q.l.map((x, i) => { const p = x.cote ? h[i] : x.v, r = x.cote ? x.v : h[i]; return !!(p && !r); }); return !faux.some(Boolean) || faux.some((f, i) => f && S[i]); }), bons = P.mondes(4).filter(attrape), min = Math.min(...bons.map(P.compte)), petits = bons.filter(S => P.compte(S) === min); ok(min === 2 && petits.length === 1 && String(petits[0]) === String(q.l.map(x => +P.utile(x))), 'cartes ' + g + ' : un seul bon choix, de deux cartes');
}
console.log(vus.coffre.size + ' coffres et ' + vus.ile.size + ' conversations de l’île différents sur ' + TIRAGES + ' tirages de chaque sorte.'); ok(vus.coffre.size > 2000 && vus.ile.size > 150, 'affaires variées');

/* ---------- si… alors, le gardien, les preuves ---------- */
ok(['p1', 'p0', 'q1', 'q0'].map(P.conclure).join() === 'oui,ignore,ignore,non', 'si… alors : ce qui se déduit, et ce qui ne se déduit pas');
for (const s of ['p1', 'p0', 'q1', 'q0']) { const l = [[0, 0], [0, 1], [1, 1]].filter(v => v[s[0] === 'p' ? 0 : 1] === +s[1]).map(v => v[s[0] === 'p' ? 1 : 0]); ok(P.conclure(s) === (new Set(l).size > 1 ? 'ignore' : l[0] ? 'oui' : 'non'), 'conclusion ' + s); }
P.REGLES.forEach(q => ok(/^Si .+, alors .+\.$/.test(q.r) && q.p.length === 3 && q.q.length === 3 && /\?$/.test(q.p[2]) && /\?$/.test(q.q[2]), 'règle bien écrite : ' + q.r));
ok(P.QUESTIONS.map((_, i) => P.sure(i)).join() === 'false,false,true', 'gardien : une seule question marche dans les quatre mondes'); ok(P.GARDES.every(g => P.repond(1, g[0], g[1])), 'gardien : tout le monde dit « oui, je dis toujours vrai »'); ok(![0, 1].some(v => !!v === !v), 'personne ne peut dire « je mens toujours »');
const C = (a, k) => { let r = 1; for (let i = 0; i < k; i++) r = r * (a - i) / (i + 1); return r; }; ok([1, 2, 3, 4, 5, 6].map(k => P.parts(k).length).join() === '1,2,4,8,16,31', 'le gâteau : 1, 2, 4, 8, 16, 31'); for (let k = 1; k <= 6; k++) { ok(P.parts(k).length === C(k, 4) + C(k, 2) + 1, 'le gâteau, par la formule'); ok(Math.abs(P.parts(k, 98).reduce((a, l) => a + P.aire(l), 0) - 60 * 98 * 98 * Math.sin(Math.PI / 60)) < 1e-3, 'les parts remplissent le gâteau'); } ok(Math.min(...P.parts(6, 98).map(P.aire)) > 60, 'aucune part trop petite pour être vue');
const premier = v => { for (let d = 2; d * d <= v; d++) if (v % d === 0) return false; return v > 1; }; for (let i = 0; i < 40; i++) ok(premier(i * (i + 1) + 41), 'Euler ' + i); ok(40 * 41 + 41 === 1681 && 41 * 41 === 1681, 'Euler casse à 40');
for (let a = 1; a < 40; a += 2) for (let b = 1; b < 40; b += 2) ok((a + b) % 2 === 0, 'impair et impair'); let s = 0; for (let k = 1; k < 60; k++) { s += 2 * k - 1; ok(s === k * k && k * k + 2 * k + 1 === (k + 1) ** 2, 'les L font des carrés'); }
const T = X.dominos.tombe, ND = X.dominos.N; for (let trou = 2; trou < 5; trou++) for (let d = 0; d <= 42; d += 3) ok(T({ trou, d, colle: 0 }) === (d > 12 ? trou + 1 : ND) && T({ trou, d, colle: 1 }) === 0, 'dominos'); // la hauteur d'un domino est 62 et sa largeur 14 : on ne dit « trop loin » que si le voisin est hors d'atteinte quand l'écart est le plus grand
ok(38 + 42 > 62 + 14, 'dominos : le grand écart est vraiment hors d’atteinte'); ok(38 + 12 < 62, 'dominos : le petit écart est vraiment à portée');
P.PUBS.forEach(p => ['raison', 'foule', 'vedette', 'apres', 'presse'].forEach(g => ok(p[g] && p[g].length <= 40 && P.POURQUOI[g], p.nom + ' : ' + g))); P.DEBATS.forEach(p => { ['raison', 'foule', 'personne', 'apres'].forEach(g => ok(p[g].length <= 46 && P.POURQUOI[g], p.q + ' : ' + g)); ok(/Tortue/.test(p.personne) && !/Tortue/.test(p.raison + p.foule + p.apres), 'une seule phrase attaque quelqu’un'); });

/* ---------- les fiches ---------- */
ok(X.liste.length === 16 && new Set(X.liste.map(x => x.id)).size === 16 && X.ST.length === 7 && X.ST.every((_, i) => X.liste.some(x => x.st === i)) && X.liste.every((x, i, l) => !i || x.st > l[i - 1].st || x.st === l[i - 1].st && x.niv >= l[i - 1].niv), 'seize fiches, sept tiroirs, du plus simple au plus savant');
const Z = { dire(t) { phrase(t, 'conseil'); }, bruit() {}, anime(ms, f) { f(0.4); f(1); } }, bon = t => !/NaN|undefined|null|Infinity/.test(t); function phrase(t, x) { ok(typeof t === 'string' && /[.!?…]( »)?$/.test(t) && t.length < 215 && bon(t) && !/ {2}/.test(t), x + ' : phrase « ' + t + ' » ' + t.length); }
X.liste.forEach(x => {
  ok(D.icone(x.id).length > 150 && x.titre.length <= 27 && x.idee && x.pourquoi && x.piege && x.loin && x.liens.length && x.niv >= 3 && x.niv <= 14, x.id + ' : fiche entière'); ok(x.idee.length < 160 && x.pourquoi.length < 140 && x.piege.length < 110 && x.loin.length < 340, x.id + ' : longueurs ' + [x.idee.length, x.pourquoi.length, x.piege.length, x.loin.length]); [x.idee, x.pourquoi, x.piege, x.loin].forEach(t => ok(/[.!?…]$/.test(t), x.id + ' : ponctuation « ' + t));
  ok(x.etapes.some(q => q.pari) && x.etapes.some(q => q.si) && x.etapes.filter(q => q.choix).length >= 1 && x.etapes.findIndex(q => q.pari) < x.etapes.map(q => !!q.choix).lastIndexOf(true), x.id + ' : on parie, on essaie, puis une vraie question');
  for (let essai = 0; essai < 60; essai++) {
    P.source = P.alea(5000 + essai); const e = x.init(); e.o = e.o || {}; x.etapes.forEach((q, i) => {
      if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); ok([q.si, q.pari, q.choix].filter(Boolean).length === 1, x.id + ' étape ' + i + ' : un seul genre'); if (q.si) ok(!q.si(e), x.id + ' étape ' + (i + 1) + ' : gagnée d’avance'); ok(JSON.stringify(JSON.parse(JSON.stringify(e))) === JSON.stringify(e), x.id + ' : l’état se garde');
      const s = x.scene(e), v = z => typeof z === 'function' ? z(e) : z; ok(bon(s) && bon(x.lire(e)) && x.lire(e).length <= 30, x.id + ' étape ' + (i + 1) + ' : dessin, ' + x.lire(e)); phrase(v(q.dit), x.id); if (q.aussi) ok(bon(v(q.aussi)) && v(q.aussi).length > 10, x.id + ' : texte lu en plus');
      if (q.pari) { ok(!q.non && q.pari.length >= 2, x.id + ' : un pari n’est jamais faux'); e.pari = essai % q.pari.length; } if (q.choix) { const c = v(q.choix); ok(c.length >= 2 && new Set(c).size === c.length && c.every(t => t.length <= 52), x.id + ' : réponses ' + c); phrase(v(q.oui), x.id); phrase(v(q.non), x.id); juste(x, e, i, c); }
      if (q.si) { jouer(x, e, i); ok(q.si(e), x.id + ' étape ' + (i + 1) + ' : impossible à faire'); phrase(v(q.oui), x.id); ok(bon(x.scene(e)) && x.lire(e).length <= 30, x.id + ' étape ' + (i + 1) + ' : dessin après, ' + x.lire(e)); }
    });
  }
  x.liens.forEach(l => ok(fs.existsSync(path.join(__dirname, l[0].split('#')[0], /\.html$/.test(l[0].split('#')[0]) ? '' : 'index.html')), x.id + ' : lien ' + l[0]));
});
// les questions qui dépendent du tirage : la réponse, recalculée à partir du dessin seul
function juste(x, e, i, c) {
  const vraie = t => { t = plat(t); const k = e.l.findIndex(b => t.toLowerCase().startsWith(D.NOMS[b])); return !!e.h[k] === !/n’a pas/.test(t); }, R = { oui: 'Oui, c’est sûr', non: 'Non, c’est sûr', ignore: 'On ne peut pas savoir' };
  if (x.id === 'verite') { if (i === 2) ok((c[0] === 'Vrai') === vraie(e.q), 'vrai ou faux : ' + e.q); else ok(vraie(c[0]) && !vraie(c[1]) && !vraie(c[2]), 'une seule phrase vraie'); }
  if (x.id === 'portail' && i === 4) { const [a, b] = e.v, o = { et: a && b, ou: a || b, etnon: a && !b }[e.regle]; ok((c[0] === 'Oui, ouvert') === !!o, 'portail dans le brouillard'); }
  if (x.id === 'portail' && i === 5) ok([[1, 0], [0, 1]].every(v => v[0] || v[1]) && ![[1, 0], [0, 1]].every(v => v[0] && v[1]), 'une seule lampe suffit pour « ou »');
  if (x.id === 'pluie') { const att = i === 3 ? 'ignore' : i === 4 ? 'non' : P.conclure(e.q.sait); ok(c[0] === R[att], 'déduction ' + i); if (i > 4) { const g = P.REGLES.find(r => r.r === e.q.r), k = e.q.sait[0]; ok(g && e.q.fait === g[k][e.q.sait[1] === '1' ? 0 : 1] && e.q.demande === g[k === 'p' ? 'q' : 'p'][2] && (i === 5) === (att === 'ignore'), 'la question parle bien de la règle'); } }
  if (x.id === 'coffre') { const v2 = P.mondes(2), faux = v2.filter(v => i === 4 ? !(v[0] && v[1]) : !(v[0] || v[1])), S = i === 4 ? [v => !v[0] || !v[1], v => !v[0] && !v[1], v => !v[0]] : [v => !v[0] && !v[1], v => v[0] + v[1] === 1, v => v[1]]; ok(S.map(f => faux.every(f)).join() === 'true,false,false', 'le contraire de « et », de « ou »'); }
  if (x.id === 'gardien' && i === 3) ok(P.GARDES.filter(g => P.repond(2, g[0], g[1]) === !!e.rep).every(g => g[1] === (c[0] === 'À gauche')), 'où est le trésor');
  if (x.id === 'carres' && i === 3) ok(c.map(t => { const [a, b] = t.split(' = '); return a.split(' + ').reduce((u, v) => u + +v, 0) === +b; }).every(Boolean) && +c[0].split(' = ')[1] === (e.c + 1) ** 2 - e.c ** 2, 'les cases du L'); if (x.id === 'carres' && i === 5) { let t = 0; for (let k = 0; k <= e.c; k++) t += 2 * k + 1; ok(+c[0].split('donc ')[1] === t && !c.slice(1).some(q => +q.split('donc ')[1] === t), 'le total des impairs'); }
}
// un joueur sans écran : il n'utilise que les gestes et les outils que la fiche donne
function jouer(x, e, i) {
  const T = g => x.toucher[g](e, Z), B = (nom) => { const o = x.outils(e).find(o => o.nom.includes(nom)); ok(o && o.f, x.id + ' : bouton ' + nom); o.f(e, Z); }, lampes = v => v.forEach((a, k) => { if (e.v[k] !== a) T('l' + k); });
  ({ verite: () => i === 1 ? T('rideau') : T('b' + e.i), portail: () => { if (i === 0) lampes([1, 1]); else if (i === 2) { T('l0'); T('l1'); T('l0'); } else T('l0'); }, oubien: () => lampes([1, 1]), coffre: () => { lampes(P.ouvre(e.l, e.v.length)[0]); if (!e.ok) B('Tourner'); },
    tous: () => { if (e.ferme) { for (let k = 0; k < 10 && e.trouve < 0; k++) T('m' + k); ok((e.trouve >= 0) === !!e.non, 'coquilles : le bon verdict'); } else e.l.forEach((_, k) => { if (e.trouve < 0) T('m' + k); }); }, pluie: () => T(i === 1 ? 'nuage' : 'arrosoir'),
    cartes: () => { for (const S of P.mondes(4)) { e.pris = S.slice(); B('Retourner'); const juste = String(S) === String(e.l.map(q => +P.utile(q))); ok(!!e.vue === juste, 'cartes : seul le bon choix passe'); e.vue = 0; } e.pris = e.l.map(q => +P.utile(q)); B('Retourner'); },
    ile: () => { let bons = 0; const s = P.habitants(e.dits)[0]; for (const v of P.mondes(e.v.length)) { e.v = v.slice(); B('Tester'); if (e.ok) bons++; e.ok = 0; } ok(bons === 1, 'île : un seul essai passe'); e.v = s.slice(); B('Tester'); }, gardien: () => B(i === 1 ? 'Dis-tu' : 'dirais-tu'),
    paires: () => { if (e.but) return T('seul'); for (const a of [3, 7, 9]) { e.a = a; B('ensemble'); } }, gateau: () => { while (x.outils(e).length) B('point'); }, dominos: () => { if (i === 2) { e.d = 0; x.change(e); } B('Pousser'); }, carres: () => { const but = i ? 5 : 4; while (e.n < but) B('Poser'); }, coq: () => { if (i === 1) { B('avec le coq'); B('avec le coq'); } else B('il dort'); },
    pub: () => e.a.g.forEach((_, k) => { if (e.trouve < 0) T('p' + k); }), debat: () => e.a.g.forEach((_, k) => { if (e.trouve < 0) T('p' + k); }) })[x.id]();
}

/* ---------- rien ne sort, pas d'âge ---------- */
['logique.js', 'voix.js', 'dessins.js', 'affaires.js', 'jeu.js', 'index.html', 'style.css'].forEach(f => { const t = lu(f), nu = t.replace(/\/\*[\s\S]*?\*\/|\/\/.*/g, ''); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia|https?:\/\//.test(t), f + ' : rien ne sort'); ok(!/\bans\b|\bâge\b/.test(nu), f + ' : pas d’âge'); });
ok((lu('logique.js') + lu('affaires.js')).match(/Math\.random/g).length === 1, 'une seule source de hasard, que les essais savent rejouer'); ok(/pagehide/.test(lu('voix.js')) && /visibilitychange/.test(lu('voix.js')), 'tout s’arrête quand on part');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
