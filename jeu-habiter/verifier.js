// node jeu-habiter/verifier.js : refait les calculs par un autre chemin, joue les dix-sept situations sans navigateur (avec des gestes de travers), et relit chaque phrase. Quelques secondes.
'use strict';
const P = require('./compte.js'), V = require('./situations.js'), D = require('./dessins.js'), S = require('./outils/solution.js'), fs = require('fs'), path = require('path'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 400) console.log('✗ ' + t); }, bon = t => typeof t === 'string' && !/NaN|undefined|null|Infinity|\[object/.test(t), lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8');

/* ---------- la marche ★ : une phrase courte, sans nombre, un vrai geste, deux dessins ---------- */
{ const Q = require('./petits.js'); for (const id in Q.liste) { const x = V.un(id), q = Q.etape(x); ok(x && x.niv < 6, '★ ' + id); ok(q.etapes.length >= 2 && q.etapes.filter(s => s.duo).length === 1, '★ ' + id + ' : des gestes, puis deux dessins'); q.etapes.forEach((s, i) => { ok(s.duo ? s.duo.length === 2 && s.choix.length === 2 && !/NaN|undefined/.test(s.duo.join('')) : typeof s.si === 'function', '★ ' + id + i); [s.dit, s.oui, s.non || 'Oui !', q.petit.idee].forEach(t => ok(typeof t === 'string' && t.length <= 56 && !/\d|['"]|\.\.\./.test(t) && !/[^ ][?!:;»]/.test(t), '★ ' + id + ' : « ' + t + ' »')); }); } }
const phrase = (t, x, max = 230) => ok(bon(t) && /[.!?…]( »)?$/.test(t) && t.length <= max && !/ {2}/.test(t) && !/[a-zéà]'[a-zéà]/.test(t), x + ' : « ' + t + ' » ' + (t || '').length);

/* ---------- les modèles, refaits à la main ---------- */
ok(P.maisons(['eau']) === 7 && P.maisons(['eau', 'pont']) === 12 && P.maisons(['eau', 'pont', 'route']) === 15 && P.maisons(['eau', 'route']) === 10, 'maisons : 7, 12, 15, 10');
ok(P.maisons(['eau', 'pont', 'route']) - P.maisons(['eau', 'pont']) === P.PLUS.route, 'la route seule ajoute ce que l’on dit'); ok(P.SITES.map(P.finale).join() === '12,1,2,6', 'les quatre endroits : 12, 1, 2, 6');
P.SITES.forEach((s, i) => { ok(P.site(i, 0) === 1 && P.site(i, 1) === P.finale(s), 'le siècle finit juste : ' + s.id); }); ok(P.site(1, 0.5) > 5 && P.site(1, 0.6) === 1, 'en bas, le village pousse, puis la crue passe'); for (let k = 0; k < 100; k++) ok(P.site(0, (k + 1) / 100) >= P.site(0, k / 100), 'sur la butte, on ne perd personne');
for (let u = 1; u < 9; u++) for (let v = 1; v < 9; v++) { const e = { u, v }; [0, 1, 2, 3].forEach(i => ok(V.passe(e, i, 1) === P.passants(i, u, v) && V.passe(e, i, 0) === 0, 'les passants comptés un à un : ' + [u, v, i])); }
const basses = []; for (let h = 0; h < 24; h++) if (P.maree(h) < 1e-9) basses.push(h); ok(basses.join() === '6,18' && P.maree(0) === 1 && P.maree(12) === 1, 'deux marées basses par jour'); ok([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].filter(P.passe).join() === '5,6,7', 'on passe autour de la marée basse seulement');
ok([5, 10, 15, 20, 25, 30, 35].map(h => [0, 1, 2].filter(i => P.coule(h, i)).length).join() === '0,1,2,2,2,3,3', 'le réservoir : l’eau ne monte pas plus haut que lui'); ok(P.heures(0) === 7 && P.heures(1) === 1, 'soleil : 7 heures contre 1'); ok(P.TERRE === 13 && 100 - P.TERRE === 87 && 4000 - 3600 === 400 && 400 > 330, 'les nombres dits');

{ let nb = 0, sortes = new Set(), lib = [0, 2, 4, 5, 6, 7, 9, 10, 11]; for (let m = 0; m < 3 ** 9; m++) { let k = m; const l = Array(12).fill(0); lib.forEach(i => { l[i] = [0, 'A', 'N'][k % 3]; k = Math.floor(k / 3); }); const A = l.filter(q => q === 'A').length, N = l.filter(q => q === 'N').length; if (A + 2 * N > 6) continue; const sec = 36 - 2 * A - 6 * N <= 20, om = (l[0] === 'A' || l[2] === 'A') && (l[2] === 'A' || l[4] === 'A') && (l[7] === 'A' || l[9] === 'A'); ok(V.reste(l) === 36 - 2 * A - 6 * N && V.coute(l) === A + 2 * N && V.eco.GENS.every(g => V.ombre(l, g)) === om, 'la rue : comptée deux fois'); if (sec && om) { nb++; sortes.add(A + '' + N); } } ok(nb > 0 && [...sortes].join() === '22', 'la rue : deux arbres et deux jardins, ' + nb + ' plans'); ok(18 * 2 - 20 === 16, 'seize seaux débordent'); }
/* ---------- les fiches ---------- */
ok(V.liste.length === 17 && new Set(V.liste.map(x => x.id)).size === 17 && V.LIEUX.length === 5 && [0, 1, 2, 3, 4, 5].map(i => V.liste.filter(x => x.lieu === i).length).join() === '4,4,2,3,2,2', 'dix-sept situations, cinq lieux');
const Z = { dire: t => phrase(t, 'conseil'), bruit() {}, anime(ms, f) { f(0.3); f(0.7); f(1); } }, lie = l => path.join(__dirname, '..', l.split('#')[0], /\.html/.test(l) ? '' : 'index.html');
V.liste.forEach(x => {
  ok(bon(x.ico()) && x.titre.length <= 24 && x.cartes.length > 1 && x.jeux.length, x.id + ' : fiche entière'); [x.retenir, x.methode, x.maison].forEach(t => phrase(t, x.id, 125)); x.cartes.forEach(c => { ok(/\?$/.test(c[0]) && c[0].length < 90, x.id + ' : une question d’abord : ' + c[0]); phrase(c[1], x.id); });
  x.jeux.forEach(l => ok(fs.existsSync(lie(l[0])), x.id + ' : lien ' + l[0])); ok(x.etapes.some(q => q.si) && x.etapes.some(q => q.choix) && !!(x.etapes[0].pari || x.id === 'carte'), x.id + ' : un pari, un geste, une réponse');
  for (let essai = 0; essai < 24; essai++) {
    P.source = P.alea(700 + essai); const e = x.init([null, 3, 6, 9][essai % 4]); e.o = e.o || {}; const v = z => typeof z === 'function' ? z(e) : z;
    x.etapes.forEach((q, i) => {
      const ou = x.id + ' étape ' + (i + 1); if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); ok([q.si, q.pari, q.choix].filter(Boolean).length === 1, ou + ' : un seul genre'); phrase(v(q.dit), ou, 170); ok(bon(x.scene(e)), ou + ' : dessin'); ok(JSON.stringify(JSON.parse(JSON.stringify(e))) === JSON.stringify(e), ou + ' : l’état se garde'); if (q.aussi) ok(bon(v(q.aussi)), ou + ' : lu en plus');
      if (q.pari) { ok(!q.non && q.pari.length > 1, ou + ' : un pari n’est jamais faux'); return; } if (q.choix) { const c = v(q.choix); ok(c.length > 1 && new Set(c).size === c.length && c.every(t => bon(t) && t.length <= 56), ou + ' : réponses ' + c); phrase(v(q.oui), ou); phrase(v(q.non), ou); return; }
      ok(!q.si(e), ou + ' : gagnée d’avance'); let k = 0;
      while (!q.si(e) && k++ < 60) {
        const a = S.travers(x, e); if (a) { const s = x.scene(e), av = JSON.stringify(e); let c = ''; if (a.p) { c = x.poser(e, a.p, a.z, Z); ok(s.includes('data-p="' + a.p + '"') && s.includes('data-z="' + a.z + '"'), ou + ' : de travers, mais faisable ' + JSON.stringify(a)); } else x.outils(e)[a.b].f(e, { dire: t => { c = t; }, bruit() {}, anime() {} }); phrase(c, ou + ' (conseil)', 125); ok(JSON.stringify(e) === av, ou + ' : une erreur ne coûte rien'); }
        const c = S.coup(x, e), s = x.scene(e); ok(!!c, ou + ' : un coup existe'); if (!c) break;
        if (c.p) { ok(s.includes('data-p="' + c.p + '"') && s.includes('data-z="' + c.z + '"'), ou + ' : pièce et endroit dessinés ' + JSON.stringify(c)); ok(typeof x.poser(e, c.p, c.z, Z) !== 'string', ou + ' : bon geste refusé ' + JSON.stringify(c)); } else { const b = x.outils(e)[c.b]; ok(!!b, ou + ' : bouton ' + c.b); if (!b) break; b.f(e, Z); }
        ok(bon(x.scene(e)), ou + ' : dessin après'); if (x.outils) ok(x.outils(e).every(b => b.nom.length < 40), ou + ' : boutons');
      }
      ok(q.si(e), ou + ' : impossible à faire'); phrase(v(q.oui), ou);
    });
  }
});
// ce qu'il faut n'est jamais loin : trois niveaux au moins, et chaque lieu a sa vraie ville
ok(new Set(V.liste.map(x => x.niv)).size >= 5 && V.liste.some(x => x.niv <= 3) && V.liste.some(x => x.niv >= 8), 'du plus simple au plus savant');
const dit = V.liste.map(x => JSON.stringify([x.titre, x.retenir, x.cartes, x.etapes.map(q => [q.dit, q.choix, q.oui].map(String))])).join(' '); ['Lyon', 'Marseille', 'Saint-Véran', 'La Paz', 'Noirmoutier', 'Pontoise', 'Lozère', 'Coblence'].forEach(m => ok(dit.includes(m), 'une vraie ville : ' + m)); ok(/légende/.test(dit), 'une légende se dit légende');

/* ---------- la page, et les faits ---------- */
const page = lu('index.html'); ['compte.js', 'dessins.js', 'voix.js', 'situations.js', 'jeu.js', '../joueurs/joueurs.js', 'style.css'].forEach(f => ok(page.includes(f), 'la page charge ' + f)); ['compte.js', 'situations.js', 'dessins.js', 'jeu.js', 'style.css', 'index.html'].forEach(f => ok(!/https?:\/\//.test(lu(f).replace(/http:\/\/www\.w3\.org\/\S+/g, '')), f + ' : rien ne vient d’ailleurs'));
const src = lu('../outils-jeux/sources.md'), i0 = src.indexOf('## Une ville est née ici'), mien = i0 < 0 ? '' : src.slice(i0); ok(mien, 'sources écrites'); (dit.match(/\b(1[2-9]\d\d|20[012]\d)\b/g) || []).forEach(a => ok(mien.includes(a), 'une source pour ' + a));
Object.keys(D.O).forEach(k => ok(bon(D.O[k]()), 'objet ' + k)); console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
