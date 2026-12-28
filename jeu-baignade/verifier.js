// node jeu-baignade/verifier.js : refait les calculs par un autre chemin, joue les quinze situations sans navigateur (avec des gestes de travers), relit chaque phrase, et tient les règles de sécurité. Quelques secondes.
'use strict';
const P = require('./compte.js'), V = require('./situations.js'), D = require('./dessins.js'), S = require('./outils/solution.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 400) console.log('✗ ' + t); }, bon = t => typeof t === 'string' && !/NaN|undefined|null|Infinity|\[object/.test(t), lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const phrase = (t, x, max = 235) => ok(bon(t) && /[.!?…]( »)?$/.test(t) && t.length <= max && !/ {2}/.test(t) && !/[a-zéà]'[a-zéà]/.test(t), x + ' : « ' + t + ' » ' + (t || '').length);

/* ---------- les modèles, refaits à la main ---------- */
const [g, m, d] = P.DEPARTS.map(q => P.derive(q[0], q[1], P.DUREE)); ok(g > 190 && d > 190, 'à gauche et à droite, le ballon revient au sable ' + [g, d]); ok(m < 80, 'au milieu, il part vers le large ' + m);
let av = P.DEPARTS[1][1]; for (let s = 1; s <= P.DUREE; s++) { const y = P.derive(180, P.DEPARTS[1][1], s); ok(y < av, 'il s’éloigne à chaque seconde'); av = y; } const pas = s => P.derive(180, 168, s) - P.derive(180, 168, s + 1); ok(pas(0) > 2 * pas(6), 'le courant faiblit en allant au large');
ok(Math.abs(P.derive(180, 130, 1, P.NAGE) - 130) < 1, 'nager contre lui : on reste sur place'); ok(P.derive(180, 124, P.DUREE, P.NAGE) < 170, 'même en nageant tout le temps, on n’atteint pas le sable'); ok(P.force(1, P.DUREE) < 0.1 && P.force(0, P.DUREE) > 0.8, 'la force : presque vide contre presque pleine');
ok(P.feuille(1, 5) === 244 && P.feuille(0, 5) < 110, 'la feuille du milieu arrive au barrage, celle du bord traîne'); ok(P.flotte('barque') && !P.flotte('boule') && P.PATE.poids > P.PATE.boule && P.PATE.poids < P.PATE.barque, 'même poids, deux formes : une seule flotte');
ok(P.appel('112') === 'bon' && P.appel('196') === 'bon' && P.appel('999') === 'non' && P.appel('11') === '' && P.appel('15') === 'autre', 'les numéros');

/* ---------- les fiches ---------- */
ok(V.liste.length === 15 && new Set(V.liste.map(x => x.id)).size === 15 && V.LIEUX.length === 5 && [0, 1, 2, 3, 4, 5].map(i => V.liste.filter(x => x.lieu === i).length).join() === '2,4,3,2,2,2', 'quinze situations, cinq eaux'); [0, 1, 2, 3, 4].forEach(i => ok(V.liste.filter(x => x.lieu < 5 && x.doigts.includes(i)).length > 0, 'le doigt ' + (i + 1) + ' revient dans une eau'));
const Z = { dire: t => phrase(t, 'conseil'), bruit() {}, anime(ms, f) { f(0.3); f(0.7); f(1); } }, lie = l => path.join(__dirname, '..', l.split('#')[0], /\.html/.test(l) ? '' : 'index.html');
V.liste.forEach(x => {
  ok(bon(x.ico()) && x.titre.length <= 24 && x.cartes.length > 1 && x.jeux.length, x.id + ' : fiche entière'); [x.retenir, x.methode, x.maison].forEach(t => phrase(t, x.id, 130)); ok(/avec un adulte/i.test(x.maison), x.id + ' : en vrai, avec un adulte'); x.cartes.forEach(c => { ok(/\?$/.test(c[0]) && c[0].length < 90, x.id + ' : une question d’abord : ' + c[0]); phrase(c[1], x.id); });
  x.jeux.forEach(l => ok(fs.existsSync(lie(l[0])), x.id + ' : lien ' + l[0])); ok(x.etapes.some(q => q.si) && x.etapes.some(q => q.choix) && !!x.etapes[0].pari, x.id + ' : un pari, un geste, une réponse');
  for (let essai = 0; essai < 24; essai++) {
    P.source = P.alea(700 + essai); const e = x.init([null, 3, 6, 9][essai % 4]); e.o = e.o || {}; const v = z => typeof z === 'function' ? z(e) : z;
    x.etapes.forEach((q, i) => {
      const ou = x.id + ' étape ' + (i + 1); if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); ok([q.si, q.pari, q.choix].filter(Boolean).length === 1, ou + ' : un seul genre'); phrase(v(q.dit), ou, 170); ok(bon(x.scene(e)), ou + ' : dessin'); ok(JSON.stringify(JSON.parse(JSON.stringify(e))) === JSON.stringify(e), ou + ' : l’état se garde'); if (q.aussi) ok(bon(v(q.aussi)), ou + ' : lu en plus');
      if (q.pari) { ok(!q.non && q.pari.length > 1, ou + ' : un pari n’est jamais faux'); return; } if (q.choix) { const c = v(q.choix); ok(c.length > 1 && new Set(c).size === c.length && c.every(t => bon(t) && t.length <= 56), ou + ' : réponses ' + c); phrase(v(q.oui), ou); phrase(v(q.non), ou); return; }
      ok(!q.si(e), ou + ' : gagnée d’avance'); let k = 0; const agir = (c, Y) => { const s = x.scene(e); if (c.g) { ok(s.includes('data-g="' + c.g + '"'), ou + ' : à toucher ' + c.g); return x.toucher[c.g](e, Y); } if (c.p) { ok(s.includes('data-p="' + c.p + '"') && s.includes('data-z="' + c.z + '"'), ou + ' : pièce et endroit dessinés ' + JSON.stringify(c)); return x.poser(e, c.p, c.z, Y); } const b = x.outils(e)[c.b]; ok(!!b, ou + ' : bouton ' + c.b); return b && b.f(e, Y); };
      while (!q.si(e) && k++ < 60) {
        const a = S.travers(x, e); if (a) { const av = JSON.stringify(e); let c = ''; const rend = agir(a, { dire: t => { c = t; }, bruit() {}, anime() {} }); phrase(rend || c, ou + ' (conseil)', 125); ok(JSON.stringify(e) === av, ou + ' : une erreur ne coûte rien'); }
        const c = S.coup(x, e); ok(!!c, ou + ' : un coup existe'); if (!c) break; ok(typeof agir(c, Z) !== 'string', ou + ' : bon geste refusé ' + JSON.stringify(c)); ok(bon(x.scene(e)), ou + ' : dessin après'); if (x.outils) ok(x.outils(e).every(b => b.nom.length < 40), ou + ' : boutons');
      }
      ok(q.si(e), ou + ' : impossible à faire'); phrase(v(q.oui), ou);
    });
  }
});
// chaque pièce et chaque endroit : un mauvais geste rend toujours un conseil, jamais une panne
[['main', 'p0', 'z3'], ['bain', 'tel', 'main'], ['garde', 'b', 'z1'], ['garde', 'b', 'z2'], ['ou', 's', 'z2'], ['riviere', 's', 'z1'], ['secours', 'serviette', 'lui'], ['gilet', 'g0', 'lui']].forEach(q => { const x = V.un(q[0]), e = x.init(null); e.o = {}; phrase(x.poser(e, q[1], q[2], Z), q.join(' '), 125); });
{ const x = V.un('appel'), e = x.init(null); e.o = { numero: 1 }; '196'.split('').forEach(k => x.toucher['k' + k](e, Z)); ok(e.bon === 1, 'le 196 marche aussi'); const f = x.init(null); f.o = { numero: 1 }; '911'.split('').forEach(k => x.toucher['k' + k](f, Z)); ok(f.n === '' && !f.bon, 'un autre numéro : on recommence'); x.toucher.kx(f, Z); ok(f.n === '', 'effacer rien'); }
ok(new Set(V.liste.map(x => x.niv)).size >= 5 && V.liste.some(x => x.niv <= 2) && V.liste.some(x => x.niv >= 8), 'du plus simple au plus savant');

/* ---------- la sécurité : ce qui doit être dit, ce qui ne doit jamais l'être ---------- */
const dit = V.liste.map(x => JSON.stringify([x.titre, x.retenir, x.methode, x.maison, x.cartes, x.etapes.map(q => [q.dit, q.pari, q.choix, q.oui, q.non].map(String))])).join(' ');
[/adulte qui regarde, tout près, sans téléphone/, /n’apprend pas à nager/, /maître-nageur/].forEach(q => ok(q.test(V.TOUJOURS), 'toujours dit : ' + q)); ok((lu('jeu.js').match(/V\.TOUJOURS/g) || []).length >= 3, 'à l’accueil, à la fin de chaque situation, et lu à voix haute');
['112', '196', 'le 15 ', 'le 18 ', '114', 'rouge et jaune', 'violet', 'Je ne saute pas', 'je flotte', 'petit à petit', 'je demande avant'].forEach(q => ok(dit.includes(q), 'dit dans le jeu : ' + q)); [/retiens? (ton|son|ta) (souffle|respiration)/i, /apnée/i, /sous l’eau le plus/i, /noy(é|ade|er)/i, /mourir|cadavre/i, /\b\d+ ans\b(?!, avec quoi)/].forEach(q => ok(!q.test(dit), 'jamais dit : ' + q + ' ' + (dit.match(q) || [''])[0]));
V.liste.forEach(x => ok(!/(baign|nage|plonge|flotte sur)/i.test(x.maison) || /leçons|prochaine baignade/.test(x.maison), x.id + ' : rien à essayer soi-même dans l’eau')); ok(/légende/.test(dit), 'une légende se dit légende');

/* ---------- la page, et les faits ---------- */
const page = lu('index.html'); ['compte.js', 'dessins.js', 'voix.js', 'situations.js', 'jeu.js', '../joueurs/joueurs.js', 'style.css'].forEach(f => ok(page.includes(f), 'la page charge ' + f)); ['compte.js', 'situations.js', 'dessins.js', 'jeu.js', 'style.css', 'index.html'].forEach(f => ok(!/https?:\/\//.test(lu(f).replace(/http:\/\/www\.w3\.org\/\S+/g, '')), f + ' : rien ne vient d’ailleurs'));
const src = lu('../outils-jeux/sources.md'), i0 = src.indexOf('## L’eau sans danger'), mien = i0 < 0 ? '' : src.slice(i0); ok(mien, 'sources écrites'); (dit.match(/\b(1[2-9]\d\d|20[012]\d)\b/g) || []).concat(['112', '196', '114', 'violet', 'vingt-cinq', 'boeye', 'navigare', 'piscina']).forEach(a => ok(mien.includes(a), 'une source pour ' + a));
Object.keys(D.O).forEach(k => ok(bon(D.O[k]()), 'objet ' + k)); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
