// node jeu-village/verifier.js : refait les votes et les partages par un autre chemin, joue les seize situations sans navigateur (avec des gestes de travers), et relit chaque phrase. Quelques secondes.
'use strict';
const P = require('./compte.js'), V = require('./situations.js'), D = require('./dessins.js'), S = require('./outils/solution.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, bon = t => typeof t === 'string' && !/NaN|undefined|null|Infinity|\[object/.test(t), lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8');

/* ---------- la marche ★ : une phrase courte, sans nombre, un vrai geste, deux dessins ---------- */
{ const Q = require('./petits.js'); for (const id in Q.liste) { const x = V.un(id), q = Q.etape(x); ok(x && x.niv < 6, '★ ' + id); ok(q.etapes.length >= 2 && q.etapes.filter(s => s.duo).length === 1, '★ ' + id + ' : des gestes, puis deux dessins'); q.etapes.forEach((s, i) => { ok(s.duo ? s.duo.length === 2 && s.choix.length === 2 && !/NaN|undefined/.test(s.duo.join('')) : typeof s.si === 'function', '★ ' + id + i); [s.dit, s.oui, s.non || 'Oui !', q.petit.idee].forEach(t => ok(typeof t === 'string' && t.length <= 56 && !/\d|['"]|\.\.\./.test(t) && !/[^ ][?!:;»]/.test(t), '★ ' + id + ' : « ' + t + ' »')); }); } }
const phrase = (t, x, max = 230) => ok(bon(t) && /[.!?…]( »)?$/.test(t) && t.length <= max && !/ {2}/.test(t) && !/[a-zéà]'[a-zéà]/.test(t), x + ' : « ' + t + ' » ' + (t || '').length);

/* ---------- les trois façons de compter, refaites à la main ---------- */
const top = v => v.map(q => q[0]), nb = (l, k) => l.filter(q => q === k).length, avant = (a, b) => P.VOIX.filter(q => q.indexOf(a) < q.indexOf(b)).length;
ok(P.VOIX.length === 9 && P.VOIX.every(q => q.slice().sort().join() === '0,1,2') && new Set(P.QUI).size === 9, 'neuf listes entières, neuf habitants');
ok([0, 1, 2].map(k => nb(top(P.VOIX), k)).join() === '4,3,2' && P.premier(P.VOIX).join() === '4,3,2', 'un tour : la piscine, 4 voix sur 9, et 5 voulaient autre chose');
ok(avant(1, 0) === 5 && P.sans(P.VOIX, 2).join() === '4,5,0', 'deux tours : le cinéma, 5 à 4'); ok(avant(2, 0) === 5 && avant(2, 1) === 6 && P.duel(P.VOIX, 2, 0).join() === '4,0,5' && P.duel(P.VOIX, 2, 1).join() === '0,3,6', 'duels : la forêt, 5 à 4 puis 6 à 3');
ok(P.gagnant([3, 3, 1]) === -1 && P.gagnant([1, 4, 3]) === 1, 'égalité reconnue');
for (let g = 1; g <= 3000; g++) for (const v of [null, 3, 8]) { P.source = P.alea(g); const e = V.un('urne').init(v), c = [0, 1, 2].map(k => nb(e.l, k)), m = Math.max(...c); ok(nb(c, m) === 1 && c.every(q => q > 0) && e.l.length < 13, 'urne ' + g + ' : un seul gagnant'); }
let dits = new Set(); for (let g = 1; g < 60; g++) { P.source = P.alea(g); dits.add(P.gagnant(P.compter(V.un('urne').init(5).l, 3))); } ok(dits.size === 3, 'l’urne : chaque jeu gagne de temps en temps');
ok(nb(V.PEUR, 0) === 4 && nb(V.VRAI, 1) === 4, 'rideau : 4 à 1, puis 1 à 4'); const total = V.DONS.reduce((a, q) => a + q[1], 0); ok(total === 16 && total >= V.PRIX && V.DONS.every(q => q[1] < V.PRIX) && V.DONS[3][1] === 1, 'pont : personne ne peut payer seul, ensemble oui');
ok([0, 1, 2].map(i => +V.voit(i, 1)).join() === '1,1,0' && V.voit(0, 0) && V.voit(2, 2) && !V.voit(1, 0), 'caisses : une chacun ne suffit pas, 0 1 2 suffit'); let sol = 0; for (let k = 0; k < 27; k++) { const o = [k % 3, Math.floor(k / 3) % 3, Math.floor(k / 9)]; if ([0, 1, 2].every(i => V.voit(i, nb(o, i)))) sol++; } ok(sol === 3, 'caisses : une seule façon de les partager');

{ const bons = [], gens = [[0, 3], [1, 2], [2, 4], [1, 3], [0, 4]], prix = [5, 3, 2, 4, 6], place = [3, 2, 1, 2, 3]; for (let m = 0; m < 32; m++) { const l = [0, 1, 2, 3, 4].filter(i => m >> i & 1), som = t => l.reduce((a, i) => a + t[i], 0), tous = gens.every(g => g.some(i => l.includes(i))); ok(V.contents(l).every(Boolean) === tous && V.prix(l) === som(prix) && V.carres(l) === som(place), 'pré : compté deux fois ' + l); if (tous && som(prix) <= 12 && som(place) <= 6) bons.push(l.join('')); } ok(bons.sort().join() === '012,023,234', 'pré : trois plans, et trois seulement ' + bons); }
/* ---------- les fiches ---------- */
ok(V.liste.length === 16 && new Set(V.liste.map(x => x.id)).size === 16 && V.LIEUX.length === 5 && [0, 1, 2, 3].map(i => V.liste.filter(x => x.lieu === i).length).join() === '3,3,4,3', 'seize situations, cinq lieux'); ok([0, 1, 2, 3, 4].every(i => { const l = V.liste.filter(x => x.lieu === i).map(x => x.niv); return l.every((v, j) => !j || v >= l[j - 1]); }), 'du plus simple au plus savant');
const Z = { dire: t => phrase(t, 'conseil'), bruit() {}, anime(ms, f) { f(0.3); f(0.7); f(1); } };
V.liste.forEach(x => {
  ok(bon(x.ico()) && x.titre.length <= 24 && x.cartes.length && x.jeux.length, x.id + ' : fiche entière'); [x.retenir, x.methode, x.maison].forEach(t => phrase(t, x.id, 125)); x.cartes.forEach(c => { ok(/\?$/.test(c[0]) && c[0].length < 90, x.id + ' : une question d’abord : ' + c[0]); phrase(c[1], x.id); });
  x.jeux.forEach(l => ok(fs.existsSync(path.join(__dirname, '..', l[0], 'index.html')), x.id + ' : lien ' + l[0])); ok(x.etapes.some(q => q.si) && x.etapes.some(q => q.choix) && !!(x.etapes[0].pari || x.id === 'carte'), x.id + ' : une question, un geste, une réponse');
  for (let essai = 0; essai < 40; essai++) {
    P.source = P.alea(700 + essai); const e = x.init([null, 3, 6, 9][essai % 4]); e.o = e.o || {}; const v = z => typeof z === 'function' ? z(e) : z;
    x.etapes.forEach((q, i) => {
      const ou = x.id + ' étape ' + (i + 1); if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); ok([q.si, q.pari, q.choix].filter(Boolean).length === 1, ou + ' : un seul genre'); phrase(v(q.dit), ou, 170); ok(bon(x.scene(e)), ou + ' : dessin'); ok(JSON.stringify(JSON.parse(JSON.stringify(e))) === JSON.stringify(e), ou + ' : l’état se garde'); if (q.aussi) ok(bon(v(q.aussi)), ou + ' : lu en plus');
      if (q.pari) { ok(!q.non && q.pari.length > 1, ou + ' : un pari n’est jamais faux'); return; } if (q.choix) { const c = v(q.choix); ok(c.length > 1 && new Set(c).size === c.length && c.every(t => bon(t) && t.length <= 56), ou + ' : réponses ' + c); phrase(v(q.oui), ou); phrase(v(q.non), ou); return; }
      ok(!q.si(e), ou + ' : gagnée d’avance'); let k = 0;
      while (!q.si(e) && k++ < 60) {
        const a = S.travers(x, e); if (a) { const s = x.scene(e), av = JSON.stringify(e), c = x.poser(e, a.p, a.z, Z); ok(s.includes('data-p="' + a.p + '"') && s.includes('data-z="' + a.z + '"'), ou + ' : de travers, mais faisable ' + JSON.stringify(a)); phrase(c, ou + ' (conseil)', 125); ok(JSON.stringify(e) === av, ou + ' : une erreur ne coûte rien'); }
        const c = S.coup(x, e), s = x.scene(e); ok(!!c, ou + ' : un coup existe'); if (!c) break;
        if (c.p) { ok(s.includes('data-p="' + c.p + '"') && s.includes('data-z="' + c.z + '"'), ou + ' : pièce et endroit dessinés ' + JSON.stringify(c)); ok(typeof x.poser(e, c.p, c.z, Z) !== 'string', ou + ' : bon geste refusé ' + JSON.stringify(c)); } else if (c.g) { ok(s.includes('data-g="' + c.g + '"'), ou + ' : à toucher ' + c.g); x.toucher[c.g](e, Z); } else { const b = x.outils(e)[c.b]; ok(!!b, ou + ' : bouton ' + c.b); if (!b) break; b.f(e, Z); }
        ok(bon(x.scene(e)), ou + ' : dessin après'); if (x.outils) ok(x.outils(e).every(b => b.nom.length < 40), ou + ' : boutons');
      }
      ok(q.si(e), ou + ' : impossible à faire'); phrase(v(q.oui), ou);
    });
  }
});
/* ---------- la page, et les faits ---------- */
const page = lu('index.html'); ['compte.js', 'dessins.js', 'voix.js', 'situations.js', 'jeu.js', '../joueurs/joueurs.js', 'style.css'].forEach(f => ok(page.includes(f), 'la page charge ' + f)); ['compte.js', 'situations.js', 'dessins.js', 'jeu.js', 'style.css', 'index.html'].forEach(f => ok(!/https?:\/\//.test(lu(f).replace(/http:\/\/www\.w3\.org\/\S+/g, '')), f + ' : rien ne vient d’ailleurs'));
const src = lu('../outils-jeux/sources.md'); ok(src.includes('Le village qui décide'), 'sources écrites'); (V.liste.map(x => x.cartes.map(c => c[1]).join(' ')).join(' ').match(/\b1[789]\d\d\b/g) || []).forEach(a => ok(src.slice(src.indexOf('Le village qui décide')).includes(a), 'une source pour ' + a));
Object.keys(D.BETES).forEach(k => ok(bon(D.tete(k, 'content', 1)) && bon(D.nom(k)), 'habitant ' + k)); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
