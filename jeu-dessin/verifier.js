#!/usr/bin/env node
// node verifier.js : contrôle les vingt-neuf leçons sans navigateur.
//   – chaque leçon et chaque étape ont leurs textes, leurs couleurs, un identifiant unique (il sert de clé et de raison de paquet) ;
//   – chaque modèle tient sur la feuille et peut vraiment être tracé : par une main qui tremble, dans l'autre sens, en partant d'ailleurs,
//     en deux fois ; un gribouillage est refusé, et tracer un modèle n'en valide jamais un autre de la même étape ;
//   – les leçons sont jouées de bout en bout avec ces tracés tremblés, car certains modèles dépendent de ce que l'enfant a dessiné ;
//   – une seule zone juste par question « touche », un motif visible qui mène bien à la forme attendue, des ombres réalisables ;
//   – l'animation finale ne perd aucun point, et un dessin rangé se relit sans changer.
// Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), T = require('./moteur.js');
function lire(f) { return fs.readFileSync(path.join(__dirname, f), 'utf8'); }
global.window = { Trait: T }; new Function('window', lire('peinture.js'))(window); new Function('window', lire('lecons.js'))(window); new Function('window', lire('grands.js'))(window); new Function('window', lire('voir.js'))(window); new Function('window', lire('trois.js'))(window);
var P = window.Peinture, LE = window.Lecons, jeu = lire('jeu.js'), html = lire('index.html');
var vus = {}, faits = 0, rates = 0; function ok(v, quoi) { faits++; if (!v) { rates++; if (!vus[quoi]) { vus[quoi] = 1; if (Object.keys(vus).length < 50) console.log('  ✗ ' + quoi); } } return v; }
var graine = 5; function hasard() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }

function phrase(t, ou, fin) {
  if (!ok(typeof t === 'string' && t.length > 1, ou + ' : texte vide')) return; ok(!/undefined|NaN|\[object|'/.test(t), ou + ' : « ' + t + ' »'); ok(!/ {2}|^\s|\s$/.test(t), ou + ' : espace en trop'); ok(!/[^\s!?…][!?;:»]/.test(t), ou + ' : espace manquante avant la ponctuation dans « ' + t + ' »');
  if (fin) ok(/[.!?…]$/.test(t), ou + ' : phrase sans ponctuation finale, « ' + t + ' »');
}
function fini(p) { return p.length > 0 && p.every(function (q) { return isFinite(q[0]) && isFinite(q[1]); }); }

/* ───── une main d'enfant (la même que dans outils/jouer.js) ───── */
function tremble(pts, force) { var a = hasard() * 6, b = hasard() * 6, dx = (hasard() - 0.5) * force, dy = (hasard() - 0.5) * force; return pts.map(function (q, i) { return [q[0] + dx + force * 0.5 * Math.sin(i / 7 + a) + (hasard() - 0.5) * force * 0.45, q[1] + dy + force * 0.5 * Math.cos(i / 6 + b) + (hasard() - 0.5) * force * 0.45]; }); }
function main(c, age) { var b = T.boite(c.p); return tremble(c.p, (age === 4 ? 26 : 17) * Math.min(1, Math.max(b.l, b.h) / 130 + 0.25)); }
function gribouille(M) { var b = T.boite(M), r = [], i; for (i = 0; i < 90; i++) r.push([b.x - 60 + (b.l + 120) * Math.abs(Math.sin(i * 0.71)), b.y - 60 + (b.h + 120) * Math.abs(Math.cos(i * 0.53))]); return r; }
// quel modèle le jeu choisirait-il ? (même note que regarde() dans jeu.js)
function choisit(trait, cibles, restants, k, age) {
  var mieux = null, t = T.tolerance(age, k, 0); restants.forEach(function (j) { if (cibles[j].pt) return; var r = T.juge(trait, [], cibles[j].p, t, age); r.j = j; r.note = (r.ok ? 10 : r.garde ? 5 : 0) + r.just + r.part - (r.raison === 'rien' ? 3 : 0); if (!mieux || r.note > mieux.note) mieux = r; }); return mieux;
}
// les échelles de la feuille : petit téléphone, tablette, grand écran
var ECHELLES = [0.36, 0.7, 1];

[4, 7, 9].forEach(function (age) {
  ok(LE[age].length === { 4: 19, 7: 17, 9: 14 }[age], age + ' ans : nombre de leçons'); var ids = {};
  LE[age].forEach(function (l) {
    var ou = age + ' ans, ' + l.id; ok(/^[a-z]+$/.test(l.id) && !ids[l.id], ou + ' : identifiant en double ou mal écrit'); ids[l.id] = 1; phrase(l.titre, ou + ' titre'); phrase(l.nom, ou + ' nom'); phrase(l.intro, ou + ' intro', true); phrase(l.savoir, ou + ' savoir', true); phrase(l.anime, ou + ' anime', true);
    ok(typeof l.decor === 'function' && typeof l.bouge === 'function', ou + ' : décor ou mouvement manquant'); ok(l.etapes.length >= 4 && l.etapes.length <= 9, ou + ' : ' + l.etapes.length + ' étapes');
    var teintes = l.teintes || {}, choix = {}; Object.keys(teintes).forEach(function (k) { choix[k] = 0; ok(teintes[k].length >= 3 && teintes[k].length <= 5 && new Set(teintes[k]).size === teintes[k].length, ou + ' : palette ' + k); teintes[k].forEach(function (h) { ok(/^#[0-9a-f]{6}$/.test(h), ou + ' : couleur ' + h); }); });
    // une couleur vaut une teinte de la palette (A, A-, A+) ou un code écrit en dur
    function couleur(c, q) { if (!c || c === 'non') return; ok(/^#[0-9a-f]{6}$/.test(c) || teintes[c.replace(/[+-]$/, '')], ou + ' : ' + q + ' « ' + c + ' » inconnue'); }

    ECHELLES.forEach(function (k) {
      var J = P.carnet(l);
      l.etapes.forEach(function (et, e) {
        var oue = ou + ', étape ' + (e + 1), q = et.q || 'trace';
        if (k === 1) { phrase(et.dit, oue, true); if (et.aide) phrase(et.aide, oue + ' aide', true); if (et.fait) phrase(et.fait, oue + ' fait', true); ok(['trace', 'touche', 'ombre', 'motif'].indexOf(q) >= 0, oue + ' : genre inconnu'); ok(!et.guide || ['chemin', 'reperes', 'rien'].indexOf(et.guide) >= 0, oue + ' : guide inconnu'); }
        if (q === 'touche') return touche(et, e, J, oue); if (q === 'ombre') return ombre(et, e, J, oue);
        var C = P.ciblesDe(l, e, J); ok(C.length > 0 && C.length <= 9, oue + ' : ' + C.length + ' modèles');
        C.forEach(function (c, j) {
          var m = oue + ', modèle ' + (j + 1); couleur(c.fond, 'fond'); couleur(c.encre, 'encre'); ok(c.nom, m + ' : sans nom');
          if (c.pt) { ok(fini([c.pt]) && c.r > 5 && c.pt[0] > 20 && c.pt[0] < 980 && c.pt[1] > 20 && c.pt[1] < 780, m + ' : point hors de la feuille'); return; }
          var b = T.boite(c.p); ok(fini(c.p), m + ' : points perdus'); ok(b.x > 5 && b.y > 5 && b.X < 995 && b.Y < 795, m + ' : sort de la feuille (' + [b.x, b.y, b.X, b.Y].map(Math.round) + ')'); ok(T.longueur(c.p) >= 40, m + ' : trop court'); ok(!c.p.ferme || T.dist(c.p[0], c.p[c.p.length - 1]) < (typeof et.cibles === 'function' ? 60 : 12), m + ' : forme fermée qui ne se referme pas');
        });
        // deux points à poser ne se confondent pas
        C.forEach(function (a, i) { C.forEach(function (b, j) { if (i < j && a.pt && b.pt) ok(T.dist(a.pt, b.pt) > 35, oue + ' : deux points collés'); }); });
        if (q === 'motif') { motif(l, et, C[0], oue, age); P.ajoute(J, e, 0, [C[0].p.slice()]); return; }
        var reste = C.map(function (_, j) { return j; });
        C.forEach(function (c, j) {
          var m = oue + ', modèle ' + (j + 1) + ' (échelle ' + k + ')'; if (c.pt) { P.ajoute(J, e, j, [[c.pt]]); reste.splice(reste.indexOf(j), 1); return; }
          var t = T.tolerance(age, k, 0), envers = c.p.slice().reverse(), n = c.p.length, bon = 0, i, r;
          r = T.juge(c.p, [], c.p, t, age); ok(r.ok, m + ' : le modèle lui-même est refusé (' + r.raison + ')'); r = T.juge(envers, [], c.p, t, age); ok(r.ok, m + ' : refusé dans l’autre sens (' + r.raison + ')');
          if (c.p.ferme) { var h = n >> 1; r = T.juge(c.p.slice(h, -1).concat(c.p.slice(0, h + 1)), [], c.p, t, age); ok(r.ok, m + ' : refusé en partant d’ailleurs (' + r.raison + ')'); }
          for (i = 0; i < 6; i++) if (T.juge(main(c, age), [], c.p, t, age).ok) bon++; ok(bon >= 4, m + ' : une main qui tremble ne réussit que ' + bon + ' fois sur 6');
          if (T.longueur(c.p) > 400) { var mi = Math.round(n * 0.55), un = c.p.slice(0, mi), a = T.juge(un, [], c.p, t, age); ok(a.garde && (!a.ok || !c.p.ferme), m + ' : la première moitié n’est pas gardée (' + a.raison + ')'); ok(T.juge(c.p.slice(mi - 3), [un], c.p, t, age).ok, m + ' : fini en deux fois, refusé'); }
          ok(!T.juge(gribouille(c.p), [], c.p, t, age).ok, m + ' : un gribouillage est accepté');
          r = choisit(c.p, C, reste, k, age); ok(r.ok && r.j === j, m + ' : tracé juste, mais compté pour le modèle ' + (r.j + 1));
          reste.splice(reste.indexOf(j), 1); P.ajoute(J, e, j, [T.simplifie(T.lisseCoins(T.reech(main(c, age), 6), age === 4 ? 12 : 7), 0.6)]);
        });
      });
      // la fin : mouvement et rangement
      J.pieces.forEach(function (p) {
        var m = ou + ', pièce « ' + p.def.nom + ' »'; [0, 0.4, 1.7, 5, 12.3, 20].forEach(function (t) { p.s.forEach(function (s) { ok(fini(s.map(function (z) { return l.bouge(z[0], z[1], t, p.def.nom || '', p); })), m + ' : l’animation perd des points'); }); });
        p.s.forEach(function (s) { var r = T.sort(T.range(s)); ok(r && r.length === s.length && r.every(function (z, i) { return T.dist(z, s[i]) < 0.6; }), m + ' : le dessin rangé ne se relit pas'); }); if (p.def.poly) { var pl = p.def.poly(J, p); ok(!pl || fini(pl), m + ' : surface à remplir incomplète'); }
      });
    });
    ok(P.modele(l).pieces.length >= l.etapes.length, ou + ' : le modèle de la vignette est incomplet');
  });
});

/* ───── les étapes « touche » : le bon endroit est accepté, il reste petit, et chaque refus a son explication ───── */
function touche(et, e, J, ou) {
  var b = et.bon(J), oui = 0, n = 0, zone = [], x, y; ok(et.juge(b[0], b[1], J) === true, ou + ' : le bon endroit est refusé'); ok(typeof et.montre === 'function' && et.fait, ou + ' : pas de démonstration ou de félicitation');
  for (x = 10; x < 1000; x += 20) for (y = 10; y < 800; y += 20) { var v = et.juge(x, y, J); n++; if (v === true) { oui++; zone.push([x, y]); } else phrase(v, ou + ' refus', true); }
  ok(oui > 4 && oui / n < 0.4, ou + ' : la zone juste fait ' + (100 * oui / n).toFixed(1) + ' % de la feuille');
  // d'un seul tenant : une seule bonne réponse
  var pile = zone.splice(0, 1), z; while ((z = pile.pop())) zone = zone.filter(function (a) { if (Math.abs(a[0] - z[0]) + Math.abs(a[1] - z[1]) <= 20) { pile.push(a); return false; } return true; }); ok(!zone.length, ou + ' : deux zones justes'); P.ajoute(J, e, 0, [[b]]);
}
/* ───── les ombres : les hachures proposées suffisent, et tombent dans la zone ───── */
function ombre(et, e, J, ou) {
  var d = et.def(J), clip = d.clip(J), h = et.hachures(J), tout = h.reduce(function (a, s) { return a.concat(T.reech(s, 8)); }, []), s = et.sombre(J), dans = tout.filter(function (q) { return T.dedans(q, clip); });
  ok(s.filter(function (g) { return T.plusPres(g, tout).d < d.ep / 2 + 8; }).length / s.length >= 0.72, ou + ' : les hachures montrées ne suffisent pas'); ok(dans.length / tout.length > 0.6, ou + ' : les hachures sortent de l’ombre'); ok(et.aide && et.suite.length === 2, ou + ' : textes de l’ombre'); P.ajoute(J, e, 0, h);
}
/* ───── les motifs : la suite se déduit de ce qui est visible, et la forme attendue est reconnue ───── */
function motif(l, et, c, ou, age) {
  var S = l.suites[et.ligne], vu = S.slice(0, et.rang), suites = {}, p, i, bon; ok(S[et.rang] === et.classe, ou + ' : la forme attendue n’est pas celle de la ligne');
  for (p = 1; p <= vu.length - 1 && !Object.keys(suites).length; p++) {   // le plus petit bout qui se répète : c'est lui, le motif
     bon = true; for (i = p; i < vu.length; i++) if (vu[i] !== vu[i - p]) bon = false; if (bon) suites[vu[vu.length - p]] = p; } ok(suites[et.classe], ou + ' : le motif visible mène à « ' + Object.keys(suites) + ' »');
  var tremblees = 0; for (i = 0; i < 6; i++) if (T.classe(main(c, age)) === et.classe) tremblees++; ok(T.classe(c.p) === et.classe, ou + ' : la forme modèle est vue comme « ' + T.classe(c.p) + ' »'); ok(tremblees >= 4, ou + ' : forme tremblée reconnue ' + tremblees + ' fois sur 6');
  ok(et.dit.toLowerCase().match(/rond|trait|vague/g).every(function (w) { return vu.indexOf(w) >= 0; }), ou + ' : la consigne nomme une forme absente');
}

/* ───── ce qui ne doit pas changer, et la voix ───── */
ok(/CLE = 'atelier-du-peintre-1', CLED = 'atelier-du-peintre-dessins-', CLEF = 'atelier-du-peintre-feuille'/.test(jeu), 'les clés de sauvegarde ont changé'); ok(/'dessin-' \+ age \+ '-' \+ L\.id/.test(jeu), 'la raison des paquets de cartes a changé');
ok(LE[4].map(function (l) { return l.id; }).join() === 'ballons,soleil,mer,herisson,poisson,chat,maison,voiture,bonhomme,motifs,manque,glace,gateau,thon,pompier,marguerite,poussin,chien,dragon', '4 ans : identifiants changés'); ok(LE[7].map(function (l) { return l.id; }).join() === 'hibou,renard,papillon,devant,humeurs,camion,cube,course,dino,paysage,tram,tracteur,train,tulipe,rougegorge,chienassis,dragonfeu', '7 ans : identifiants changés');
ok(LE[9].map(function (l) { return l.id; }).join() === 'angle,tasse,lac,portrait,grimpe,chateau,main,cheval,conserve,cone,rose,colibri,chiencourse,dragonlong', 'série difficile : identifiants changés');
(jeu.match(/\$\('[a-zA-Z]+'\)/g) || []).forEach(function (s) { var id = s.slice(3, -2); ok(new RegExp('id="' + id + '"').test(html) || jeu.indexOf("bouton('" + id + "'") >= 0 || jeu.indexOf("o('" + id + "'") >= 0 || jeu.indexOf('id="' + id + '"') >= 0, 'il manque #' + id); });
// à 4 ans, tout message affiché est dit : on rejoue parole() avec de faux éléments
(function () {
  var src = (jeu.match(/function parole\([\s\S]*?\n {2}\}/) || [])[0]; if (!ok(src, 'parole() introuvable dans jeu.js')) return; var E = { consigne: { textContent: '' }, aide: {} }, dit = '';
  var parole = new Function('$', 'typo', 'dire', 'age', 'aDire', src + '; return parole;')(function (i) { return E[i]; }, String, function (s) { dit = s; }, 4, '');
  ['bon', 'info', 'astuce'].forEach(function (g) { parole('Fais un rond.', 'Message.', g); if (g !== 'astuce') ok(/Message/.test(dit) && /Fais un rond/.test(dit), 'voix : « ' + g + ' » avec une consigne dit seulement « ' + dit + ' »'); parole(null, 'Continue.', g); ok(/Continue/.test(dit), 'voix : le message « ' + g + ' » n’est pas dit (« ' + dit + ' »)'); });
})();

console.log(faits + ' contrôles, ' + (rates ? rates + ' échec(s)' : 'tout est bon')); process.exit(rates ? 1 : 0);
