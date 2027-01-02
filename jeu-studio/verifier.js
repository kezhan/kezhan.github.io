#!/usr/bin/env node
// node verifier.js [graines]
// Contrôle toutes les données du studio de dessin animé, sans navigateur :
//  - chaque activité, pour des centaines de graines : des défis bien formés, des textes propres, des dessins qui existent
//    (aucune clé d'image sans dessin, aucun NaN dans un SVG) et des images toutes différentes là où il faut les distinguer ;
//  - chaque défi a une solution (resoudre) que les règles acceptent, et tous les états voisins (faux) sont refusés ;
//  - la bonne réponse est recalculée ici, autrement : l'ordre du temps pour les films, ce qu'on voit vraiment sur l'image
//    pour la ligne de temps (Dessins.geo : le ballon touche-t-il le sol ?), le calcul pour les images par seconde… ;
//  - le lecteur d'animation tient sa cadence avec une horloge irrégulière, sans sauter ni répéter d'image ;
//  - les fichiers de la page sont là, et l'aperçu fait 640 sur 360.
// Code de sortie 1 au moindre défaut.
'use strict';
var fs = require('fs'), path = require('path');
var F = require('./grands.js'), D = require('./dessins.js'), Lecteur = require('./lecteur.js');
var GRAINES = +(process.argv[2] || 300);
var defauts = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai && defauts.length < 60) defauts.push(quoi); return vrai; }
function egal(a, b) { return JSON.stringify(a) === JSON.stringify(b); }
function film(cle) { return cle.split('@')[0]; }
function temps(cle) { return +cle.split('@')[1]; }

/* ───────── les dessins ───────── */
var vus = {};
function dessin(cle, ou) {
  if (vus[cle] !== undefined) return vus[cle];
  var s = D.image(cle);
  ok(typeof s === 'string' && s.length > 40, ou + ' : pas de dessin pour « ' + cle + ' »');
  ok(!/NaN|undefined|Infinity/.test(s), ou + ' : dessin abîmé pour « ' + cle + ' »');
  ok((s.match(/<g/g) || []).length === (s.match(/<\/g>/g) || []).length, ou + ' : groupes mal fermés dans « ' + cle + ' »');
  vus[cle] = s;
  return s;
}
function tousDifferents(cles, ou) {
  var d = {};
  cles.forEach(function (k) { var s = dessin(k, ou); ok(!d[s] || d[s] === k, ou + ' : « ' + k + ' » et « ' + d[s] + ' » sont le même dessin'); d[s] = k; });
}
function texte(t, ou) {
  ok(typeof t === 'string' && t.length > 3, ou + ' : texte vide');
  ok(!/undefined|NaN|null|\s\s|\[object/.test(t), ou + ' : texte abîmé « ' + t + ' »');
  ok(/[.!?]$/.test(String(t).replace(/\*/g, '')), ou + ' : texte sans point final « ' + t + ' »');
  ok((String(t).match(/\*/g) || []).length % 2 === 0, ou + ' : étoiles dépareillées « ' + t + ' »');
}

/* ───────── la bonne réponse, recalculée autrement ───────── */
function ordreDuTemps(cles) { for (var i = 1; i < cles.length; i++) if (film(cles[i]) !== film(cles[0]) || temps(cles[i]) <= temps(cles[i - 1])) return false; return true; }
// la série difficile, sans croire grands.js : les nombres sont relus dans la consigne, les suites recalculées depuis les images données
function entiers(t) { return (String(t).match(/\d+/g) || []).map(Number); }
function ecarts(v) { return v.slice(1).map(function (x, j) { return Math.abs(x - v[j]); }); }
function secondes(t) { var n = entiers(t)[0] || 0; if (/quart/.test(t)) return 0.25; if (/tiers/.test(t)) return 1 / 3; if (/demi-/.test(t)) return 0.5; if (/^Une seconde/.test(t)) n = 1; return n + (/et demie/.test(t) ? 0.5 : 0); }
var GRANDS = {
  calcul: function (k, d, ou) {
    var n = entiers(d.t), b = d.options[d.bon].txt, x;
    if (k === 0) ok(+b === n[0] * n[1], ou + ' : mauvais compte');
    if (k === 1) ok(+b === n[0] * n[2] / n[1], ou + ' : mauvais compte de dessins');
    if (k === 2) ok(secondes(b) === n[0] / n[1], ou + ' : mauvaise durée « ' + b + ' »');
    if (k === 3) ok(+b === n[0] * n[2] + n[1], ou + ' : mauvais repère');
    if (k === 4) { x = /goutte/.test(d.t) ? n[0] * n[1] / n[2] : n[2] / n[0] / n[3]; ok(secondes(b) === x && (/goutte/.test(d.t) || n[1] * 60 === n[2]), ou + ' : mauvaise durée « ' + b + ' » au lieu de ' + x); }
    d.options.forEach(function (o, j) { if (j !== d.bon) ok(isNaN(+b) ? secondes(o.txt) !== secondes(b) : +o.txt !== +b, ou + ' : deux bonnes réponses'); });
  },
  expo: function (k, d, ou) {
    var suites = [], n;
    if (k === 4) { ok(secondes(d.options[d.bon].txt) === entiers(d.t)[1] / entiers(d.t)[0], ou + ' : mauvaise durée'); return; }
    d.attendu.forEach(function (c, j) { if (j && c === d.attendu[j - 1]) suites[suites.length - 1]++; else suites.push(1); });
    n = k === 1 ? [2, 2, 2] : entiers(d.t); ok(egal(suites, n) && d.attendu.length === 6, ou + ' : tenues ' + suites + ' au lieu de ' + n);
    ok(egal(d.palette.slice().sort(), d.attendu.slice().sort()), ou + ' : la réserve ne contient pas exactement les dessins');
    if (k === 1 || k === 3) for (n = 1; n < 6; n++) ok(film(d.attendu[n]) === film(d.attendu[0]) && temps(d.attendu[n]) >= temps(d.attendu[n - 1]), ou + ' : le film recule');
    if (k === 3) ok(/ralentir/.test(d.t) === (suites[2] > suites[0]), ou + ' : ralentir ou accélérer');
  },
  elan: function (k, d, ou) {
    var e = ecarts(d.bon), n = e.length, j, dit = d.bon.filter(function (v, i) { return d.libres.indexOf(i) < 0 && (i === 0 || d.libres.indexOf(i - 1) < 0); }).length;
    ok(d.sens === (k === 2 ? 'v' : 'h') && d.bon.every(function (v, i) { return !i || (k === 2 ? v < d.bon[i - 1] : v > d.bon[i - 1]); }), ou + ' : le mobile recule');
    if (k < 4) for (j = 2; j < n; j++) ok(e[j] - e[j - 1] === e[1] - e[0], ou + ' : l\'écart ne change pas toujours d\'autant');
    if (k < 4) ok((k === 0 ? e[1] === e[0] : k === 3 ? e[1] < e[0] : e[1] > e[0]) && (k === 2 || dit >= 3), ou + ' : mauvais élan, ou pas assez d\'images données');
    if (k === 2) ok(egal(e, entiers(d.t)), ou + ' : la chute ne suit pas la consigne');
    if (k === 4) ok(egal(e, e.slice().reverse()) && e[0] < e[1] && dit >= 3, ou + ' : départ et arrivée ne sont pas en miroir');
  },
  trajet: function (k, d, ou) {
    var v = d.bon, e, m, j;
    if (k === 0) { ok(egal(v, v.slice().reverse()), ou + ' : arc sans symétrie'); e = v.slice(1).map(function (x, i) { return x - v[i]; }); for (j = 2; j < e.length; j++) ok(Math.abs(e[j] - e[j - 1]) - Math.abs(e[1] - e[0]) <= 1 && e[j] <= e[j - 1], ou + ' : arc bosselé'); }
    if (k === 1) for (j = 2; j < v.length; j += 2) ok(v[j] * 2 === v[j - 2] && v[j - 1] === 0, ou + ' : le rebond ne perd pas la moitié');
    if (k === 2) {
      m = d.sujet.img.split(':')[3].split('-').map(Number); e = m.map(function (x, i) { return x === m[m.length - 1 - i] ? -1 : i; }).filter(function (i) { return i >= 0; }); j = +d.options[d.bon].txt - 1;
      // l'autre côté de l'arc dit l'intrus ; tout en haut, il est plus bas que ses voisins
      if (e.length) ok(e.indexOf(j) >= 0, ou + ' : l\'intrus n\'est pas le bon');
      var bosses = m.map(function (x, i) { return i && i < m.length - 1 ? Math.abs(2 * x - m[i - 1] - m[i + 1]) : 0; }); ok(bosses[j] === Math.max.apply(null, bosses) && bosses.filter(function (b) { return b === bosses[j]; }).length === 1, ou + ' : l\'intrus ne se voit pas (' + bosses + ')');
    }
    if (k === 3) { for (j = 4; j < v.length; j++) ok(v[j] === v[j - 4], ou + ' : la trajectoire ne se répète pas'); ok(Math.min.apply(null, d.libres) >= 5, ou + ' : un tour complet doit être donné'); }
    if (k === 4) { e = ecarts(v); for (j = 2; j < e.length; j++) ok(e[j] - e[j - 1] === e[1] - e[0] && e[1] > e[0], ou + ' : la fusée n\'accélère pas toujours d\'autant'); ok(Math.min.apply(null, d.libres) >= 3, ou + ' : pas assez d\'images données'); }
  },
  camera: function (k, d, ou) {
    var b = d.options[d.bon], L = d.sujet && d.sujet.lecteur;
    if (L) ok({ 'cam:avant': /zoom avant/, 'cam:arriere': /zoom arrière/, 'cam:pano': /panoramique/, 'defile:012': /travelling/ }[L.f].test(b.txt), ou + ' : mauvais mouvement');
    if (k === 3) ok((/perdu/.test(d.t) ? /arrière/ : /indice/.test(d.t) ? /zoom avant/ : /chemin/.test(d.t) ? /travelling/ : /panoramique/).test(b.txt), ou + ' : mauvais choix de caméra');
    if (k === 4) ok(b.img === (/immense/.test(d.t) ? 'angle:bas' : 'angle:haut'), ou + ' : mauvais angle');
  },
  raccord: function (k, d, ou) {
    var b = d.options && d.options[d.bon].img.split(':'), a = d.sujet && d.sujet.bande[0].split(':'), v, n, rares;
    if (k === 0) { ok(b[2] === a[2] && /par la droite/.test(d.t) === (a[2] === 'd') && (a[2] === 'd' ? +b[1] < 60 : +b[1] > 100), ou + ' : il ne continue pas son chemin'); }
    if (k === 1) ok(b[2] !== a[2] && b[3] !== a[3] && /la droite/.test(d.t) === (a[3] === 'd') && (a[2] === 'g') === (a[3] === 'd'), ou + ' : les regards ne se croisent pas');
    if (k === 2) { ok(egal(b.slice(1, 4), a.slice(1, 4)), ou + ' : faux raccord dans la bonne réponse'); d.options.forEach(function (o, j) { if (j !== d.bon) ok(!egal(o.img.split(':').slice(1, 4), a.slice(1, 4)), ou + ' : deux bons raccords'); }); }
    if (k > 2) { v = d.cases.map(function (c) { return c.split(':').slice(2).join(); }); rares = v.map(function (x, j) { return v.filter(function (y) { return y === x; }).length === 1 ? j : -1; }).filter(function (j) { return j >= 0; }); n = d.cases.map(function (c) { return +c.split(':')[1]; }); ok(egal(d.pistes[0].bon, rares) && rares[0] > 0 && n.every(function (x, j) { return !j || x > n[j - 1]; }), ou + ' : l\'erreur n\'est pas unique'); }
  },
  montage: function (k, d, ou) {
    var b;
    if (k === 0) { b = d.attendu.map(function (c) { return ['large', 'moyen', 'gros'].indexOf(c.split(':')[2]); }); ok(egal(b, /s'approche/.test(d.t) ? [0, 1, 2] : [2, 1, 0]), ou + ' : distances dans le désordre'); }
    if (k === 1) { b = d.attendu.map(function (c) { return c.split(':'); }); ok(b.every(function (c, j) { return c[1] === b[0][1] && +c[2] === j; }) && { etoile: /étoile.*ravi/, gateau: /gâteau.*ravi/, orage: /orage.*peur/ }[b[0][1]].test(d.t), ou + ' : regard, objet, réaction'); }
    if (k === 2) ok({ 'koul:etoile': 'Il est émerveillé', 'koul:gateau': 'Il a faim', 'koul:orage': 'Il est inquiet' }[d.sujet.img] === d.options[d.bon].txt, ou + ' : mauvais effet');
    if (k === 3) { b = d.cases.map(function (c, j) { var t = temps(c) / 1000; return D.geo[film(c)](t) ? j : -1; }).filter(function (j) { return j >= 0; }); ok(egal(d.pistes[0].bon, [b[0]]), ou + ' : la coupe ne tombe pas sur l\'action'); }
    if (k === 4) { ok(d.attendu.every(function (x, j) { return x.split(':')[2] === String(j) && x.split(':')[1] === d.attendu[0].split(':')[1]; }) && d.palette.length === 6 && d.palette.filter(function (x) { return x.split(':')[1] !== d.attendu[0].split(':')[1]; }).length === 2, ou + ' : histoire ou intrus'); }
  },
  duree: function (k, d, ou) {
    var n = entiers(d.t), sol = [], V = d.vals, a, b, c, img;
    if (k === 2) { ok(+d.options[d.bon].txt === (n[1] + n[3]) * n[4], ou + ' : mauvais compte'); return; }
    if (k === 4) { b = d.t.split('Place')[1].match(/une demi-seconde|1 seconde et demie|1 seconde/g).map(function (x) { return { 'une demi-seconde': 2, '1 seconde': 4, '1 seconde et demie': 6 }[x]; }); ok(egal([d.pistes[0].bon[0], d.pistes[1].bon[0]], b), ou + ' : les sons tombent à côté'); return; }
    for (a = 0; a < V.length; a++) for (b = 0; b < V.length; b++) for (c = 0; c < V.length; c++) {
      var x = V[a], y = V[b], z = V[c], bien = x + y + z === d.total;
      if (k === 0 ? bien && x === n[2] && y === 2 * x : k === 1 ? bien && x === z && y === x + 1 : bien && x === 2 * y && y === 2 * z) sol.push([a, b, c]);
    }
    ok(egal(sol, [d.bon]) && n[k === 3 ? n.length - 1 : 0] === d.total, ou + ' : solutions ' + JSON.stringify(sol) + ', attendu ' + d.bon);
    img = d.reglages[0].options.map(function (o) { return +o.img.split(':')[1]; }); ok(egal(img, V) && d.apercu.prefixe === 'ligne:' + d.total + ':' + V.join('.'), ou + ' : la ligne de temps ne montre pas les bons plans');
  }
};
function attendu(id, k, d, ou) {
  var i, t, v, m, n;
  if (GRANDS[id]) { GRANDS[id](k, d, ou); return; }
  switch (id) {
    case 'ordre': case 'folio':
      ok(ordreDuTemps(d.attendu), ou + ' : les images attendues ne suivent pas le temps');
      ok(egal(d.palette.slice().sort(), d.attendu.filter(function (x, j) { return d.fixes.indexOf(j) < 0; }).sort()), ou + ' : la réserve ne contient pas exactement les images à placer');
      ok(d.fixes.indexOf(0) >= 0, ou + ' : la première image doit être donnée');
      if (id === 'folio') ok(d.fixes.indexOf(d.attendu.length - 1) >= 0 && d.attendu.length >= 5, ou + ' : folioscope sans dernière image');
      break;
    case 'manque':
      t = d.sujet.bande.indexOf(null); v = d.sujet.bande.slice(); v[t] = d.options[d.bon].img;
      ok(t > 0 && ordreDuTemps(v), ou + ' : l\'image choisie ne complète pas le film');
      d.options.forEach(function (o, j) { if (j !== d.bon) { var w = d.sujet.bande.slice(); w[t] = o.img; ok(!ordreDuTemps(w), ou + ' : une autre image complète aussi le film'); } });
      break;
    case 'vitesse':
      ok(d.apercu.ipsDe[0] < d.apercu.ipsDe[1] && d.apercu.ipsDe[1] < d.apercu.ipsDe[2], ou + ' : les trois vitesses ne sont pas rangées');
      ok(/normalement/.test(d.t) ? d.bon[0] === 1 : /lentement|doucement/.test(d.t) ? d.bon[0] === 0 : d.bon[0] === 2, ou + ' : la vitesse attendue ne suit pas la consigne');
      ok(d.depart[0] !== d.bon[0], ou + ' : déjà réglé au départ');
      break;
    case 'thauma':
      m = F.THAUMAS.filter(function (p) { return 'th:' + p.a === d.sujet.thauma; })[0];
      ok(m && d.options[d.bon].img === 'th:' + m.b, ou + ' : mauvaise paire');
      d.options.forEach(function (o) { dessin(d.sujet.thauma + '+' + o.img.slice(3), ou); });
      break;
    case 'bruit':
      ok(d.options[d.bon].son === d.son && F.cles(F.SONS[d.son].film, 8)[0] === d.sujet.lecteur.cles[0], ou + ' : le bruit ne va pas avec l\'image');
      ok(d.options.filter(function (o) { return o.son === d.son; }).length === 1, ou + ' : deux fois le bon bruit');
      break;
    case 'poses':
      m = Object.keys(F.POSES).filter(function (p) { return d.t === F.POSES[p].t; })[0];
      ok(m && egal(d.attendu, F.POSES[m].suite.map(function (x) { return 'pose:' + x; })), ou + ' : poses inattendues');
      d.attendu.forEach(function (x, j) { if (d.fixes.indexOf(j) < 0) ok(d.palette.indexOf(x) >= 0, ou + ' : la pose ' + x + ' manque dans la réserve'); });
      ok(d.palette.length > d.attendu.length - d.fixes.length, ou + ' : pas de pose en trop');
      break;
    case 'emotion':
      ok(egal(d.bon, F.EMOTIONS[d.emotion].v), ou + ' : mauvais visage');
      ok(d.depart[0] !== d.bon[0] && d.depart[1] !== d.bon[1], ou + ' : visage déjà bon au départ');
      break;
    case 'ips':
      if (k < 2) { v = d.options.map(function (o) { return o.ips; }); ok(d.options[d.bon].ips === (k === 0 ? Math.max.apply(null, v) : Math.min.apply(null, v)), ou + ' : mauvaise cadence'); }
      if (k === 2) ok(+d.options[d.bon].txt === d.sujet.lecteur.ips, ou + ' : la cadence mystère n\'est pas la bonne');
      if (k === 3) { m = /(\d+) images par seconde\* dure \*(\d+) secondes/.exec(d.t); ok(m && +d.options[d.bon].txt === m[1] * m[2], ou + ' : mauvais calcul'); }
      break;
    case 'cles':
      if (d.type === 'marque') {
        n = d.cases.length; v = [0, n - 1];
        if (film(d.cases[0]) === 'saut') { m = 0; for (i = 0; i < n; i++) if (Math.sin(Math.PI * temps(d.cases[i]) / 1000) > Math.sin(Math.PI * temps(d.cases[m]) / 1000)) m = i; v = [0, m, n - 1]; }
        ok(egal(d.pistes[0].bon, v), ou + ' : mauvaises poses clés'); ok(ordreDuTemps(d.cases), ou + ' : images dans le désordre');
      } else {
        v = d.sujet.bande; ok(temps(d.options[d.bon].img) * 2 === temps(v[0]) + temps(v[2]) && film(d.options[d.bon].img) === film(v[0]), ou + ' : l\'intervalle n\'est pas au milieu');
      }
      break;
    case 'marche':
      if (k === 0 || k === 3) { ok(ordreDuTemps(d.attendu) && temps(d.attendu[0]) === 0, ou + ' : cycle dans le désordre'); ok(F.FILMS[film(d.attendu[0])].cyc === 1, ou + ' : ce film n\'est pas un cycle'); }
      if (k === 1) ok(d.options[d.bon].img === d.sujet.bande[0] && d.sujet.bande[d.sujet.bande.length - 1] === null, ou + ' : la boucle ne repart pas du début');
      if (k === 2) ok(d.options[d.bon].film.cles.length === 8 && d.options[1 - d.bon].film.cles.length < 8, ou + ' : le film qui boucle n\'est pas le bon');
      break;
    case 'balle':
      if (k < 2) { m = /moment:(\w+)/.exec(d.sujet.img)[1]; t = { haut: 0.5, chute: 0.8, sol: 0 }[m]; ok(d.options[d.bon].img === 'balle:' + F.FORMES[D.geo.phase(t)], ou + ' : mauvaise forme pour ' + m); }
      if (k === 3) {
        v = D.geo.chrono(d.options[d.bon].img.split(':')[1]);       // un vrai rebond : temps réguliers, donc hauteurs en parabole
        for (i = 0; i < v.length; i++) ok(Math.abs(v[i] - 4 * (i / 8) * (1 - i / 8)) < 1e-9, ou + ' : la bonne image n\'est pas un vrai rebond');
        d.options.forEach(function (o, j) { if (j !== d.bon) ok(D.geo.chrono(o.img.split(':')[1]).some(function (h, q) { return Math.abs(h - 4 * (q / 8) * (1 - q / 8)) > 0.02; }), ou + ' : une autre image est aussi un vrai rebond'); });
      }
      if (k === 4) ok(egal(d.bon, [D.geo.phase(0.5), D.geo.phase(0.8), D.geo.phase(0)]), ou + ' : mauvaises formes');
      break;
    case 'zoo':
      if (d.sujet && d.sujet.bande) { t = d.sujet.bande.indexOf(null); n = d.sujet.bande.length; ok(temps(d.options[d.bon].img) === Math.round(1000 * t / n), ou + ' : mauvaise image dans la bande'); }
      if (/fentes\*/.test(d.t)) ok(d.options[d.bon].txt === /(\d+) fentes/.exec(d.t)[1], ou + ' : une image par fente');
      break;
    case 'decor':
      if (d.type === 'suite') ok(egal(d.attendu, F.COUCHES.map(function (c) { return 'couche:' + c; })), ou + ' : mauvais ordre des plans');
      if (d.type === 'regle') ok(egal(d.bon, [0, 1, 2]) && !egal(d.depart, d.bon), ou + ' : mauvaises vitesses');
      if (/lentement/.test(d.t) && d.type === 'choix') ok(d.options[d.bon].img === 'couche:loin', ou + ' : le plan lent est le lointain');
      if (/le plus vite/.test(d.t)) ok(d.options[d.bon].img === 'couche:pres', ou + ' : le plan rapide est le proche');
      break;
    case 'scenar':
      if (d.type === 'suite') ok(d.attendu.every(function (x, j) { return x.split(':')[2] === String(j); }), ou + ' : histoire dans le désordre');
      else { m = /gros plan|ressent/.test(d.t) ? 'gros' : /plan large|où se passe/.test(d.t) ? 'large' : 'moyen'; ok(d.options[d.bon].img.split(':')[2] === m, ou + ' : mauvais cadrage'); }
      break;
    case 'synchro':
      v = d.cases.map(function (c, j) {
        var f = film(c), tt = temps(c) / 1000;
        if (f === 'rebond') return D.geo.rebond(tt); if (f === 'marche') return D.geo.marche(tt); if (f === 'marteau') return D.geo.marteau(tt);
        if (f === 'rideau') return D.geo.rideau(tt) && !D.geo.rideau(temps(d.cases[j - 1]) / 1000);
        return null;
      });
      if (v[0] !== null) ok(egal(d.pistes[0].bon, v.map(function (x, j) { return x ? j : -1; }).filter(function (j) { return j >= 0; })), ou + ' : les bruits ne tombent pas sur les bonnes images');
      else d.pistes.forEach(function (P, p) { ok(egal(P.bon, d.cases.map(function (c, j) { return c === 'bat:' + 'BC'.charAt(p) ? j : -1; }).filter(function (j) { return j >= 0; })) && P.bon.length > 0, ou + ' : batterie mal calée'); });
      break;
  }
}

/* ───────── chaque défi ───────── */
function controle(age, act, d, k, g) {
  var ou = age + ' ans, ' + act.id + ', graine ' + g + ', défi ' + (k + 1), S, r, cles = [];
  ok(['suite', 'choix', 'regle', 'marque', 'place', 'cine', 'studio'].indexOf(d.type) >= 0, ou + ' : sorte inconnue ' + d.type);
  texte(d.t, ou);
  if (d.aide) texte(d.aide, ou); if (d.mot) texte(d.mot, ou);
  if (d.type !== 'cine' && d.type !== 'studio') ok(d.aide && d.mot, ou + ' : il manque l\'aide ou le mot de la fin');
  if (d.type === 'suite') {
    cles = d.attendu.concat(d.palette);
    tousDifferents(d.attendu.filter(function (x, j) { return d.attendu.indexOf(x) === j; }).concat(d.palette.filter(function (x) { return d.attendu.indexOf(x) < 0; })), ou);
    ok(d.attendu.length >= 3 && d.attendu.length <= 7 && d.palette.length <= 6, ou + ' : trop ou trop peu d\'images');
    ok(d.attendu.some(function (x, j) { return d.fixes.indexOf(j) < 0; }), ou + ' : rien à placer');
    var libres = d.attendu.filter(function (x, j) { return d.fixes.indexOf(j) < 0; });
    if (libres.length > 1 && egal(d.palette.slice(0, libres.length), libres) && d.palette.length === libres.length) ok(false, ou + ' : la réserve est déjà dans l\'ordre');
  }
  if (d.type === 'choix') {
    ok(d.options.length >= 2 && d.options.length <= 4 && d.bon >= 0 && d.bon < d.options.length, ou + ' : options mal formées');
    ok(d.options.map(function (o) { return o.img || o.txt || o.son || JSON.stringify(o.film); }).filter(function (x, j, t) { return t.indexOf(x) === j; }).length === d.options.length, ou + ' : deux options identiques');
    d.options.forEach(function (o) { if (o.img) cles.push(o.img); if (o.film) cles = cles.concat(F.clesDe(o.film)); if (o.son) ok(F.SONS[o.son], ou + ' : son inconnu'); if (o.txt) ok(o.txt.length > 0 && o.txt.length < 52, ou + ' : réponse trop longue « ' + o.txt + ' »'); if (o.ips) cles = cles.concat(F.clesDe(d.sujet.lecteur, o.ips)); });
    if (d.options[0].img) tousDifferents(d.options.map(function (o) { return o.img; }), ou);
    if (d.sujet) { if (d.sujet.bande) cles = cles.concat(d.sujet.bande.filter(Boolean)); if (d.sujet.img) cles.push(d.sujet.img); if (d.sujet.thauma) cles.push(d.sujet.thauma); if (d.sujet.lecteur) cles = cles.concat(F.clesDe(d.sujet.lecteur)); }
    if (d.sujet && d.sujet.bande) ok(d.sujet.bande.filter(function (x) { return x === null; }).length === 1, ou + ' : il faut un seul trou');
  }
  if (d.type === 'regle') {
    ok(d.reglages.length === d.bon.length && d.depart.length === d.bon.length && !egal(d.depart, d.bon), ou + ' : réglages mal formés');
    d.reglages.forEach(function (R) { R.options.forEach(function (o) { cles.push(o.img); ok(o.nom, ou + ' : option sans nom'); }); tousDifferents(R.options.map(function (o) { return o.img; }), ou); });
    // tous les aperçus possibles se dessinent
    (function tous(v) {
      if (v.length < d.reglages.length) { d.reglages[v.length].options.forEach(function (o, j) { tous(v.concat(j)); }); return; }
      var A = d.apercu, j;
      if (A.cles) { cles = cles.concat(A.cles); return; }
      for (j = 0; j < A.n; j += Math.max(1, Math.floor(A.n / 6))) cles.push(A.prefixe + ':' + v.join(A.sep) + (A.n > 1 ? '@' + Math.round(1000 * j / A.n) : ''));
    })([]);
  }
  if (d.type === 'marque') {
    cles = d.cases; tousDifferents(d.cases.filter(function (x, j) { return d.cases.indexOf(x) === j; }), ou);
    ok(d.cases.length <= 8, ou + ' : trop de cases');
    d.pistes.forEach(function (P) { ok(P.bon.length > 0 && P.bon.length < d.cases.length && P.bon.every(function (j) { return j >= 0 && j < d.cases.length; }), ou + ' : piste mal formée'); });
  }
  if (d.type === 'place') {
    cles = [F.quadrille(d, F.init(d)), F.quadrille(d, F.resoudre(d)), F.quadrille(d, F.init(d), d.libres)].concat(F.mobiles(d, d.bon), F.mobiles(d, d.depart));
    tousDifferents(cles.slice(0, 3), ou);
    ok(d.bon.length >= 4 && d.bon.length <= 9 && d.libres.length > 0 && d.libres.length <= 3 && d.bon.every(function (v) { return v === Math.round(v) && v >= 0 && v <= d.max; }), ou + ' : positions mal formées');
    ok(d.depart.every(function (v, j) { return d.libres.indexOf(j) < 0 ? v === d.bon[j] : v !== d.bon[j] && v >= 0 && v <= d.max; }), ou + ' : mauvais départ');
  }
  if (d.type === 'cine') d.options.forEach(function (o, j) { ok(d.noms[j], ou + ' : option sans nom'); if (d.etape === 'decor') { cles.push('lieu:' + o); ['saute', 'danse', 'coucou'].forEach(function (a) { cles = cles.concat(F.clesDe({ f: 'cine:' + o + ':' + a, duree: 2, ips: 12 })); }); } });
  if (d.film) { cles = cles.concat(F.clesDe(d.film)); ok(d.film.ips > 0 && d.film.ips <= 24, ou + ' : cadence du film'); }
  cles.forEach(function (c) { dessin(c, ou); });

  S = F.init(d);
  if (d.type !== 'studio' && !(d.type === 'cine' && d.etape === 'projection')) ok(!F.juge(d, S).ok, ou + ' : gagné sans rien faire');
  r = F.juge(d, F.resoudre(d));
  ok(r.ok, ou + ' : la solution est refusée');
  F.faux(d).forEach(function (X, j) { var q = F.juge(d, X); ok(!q.ok, ou + ' : un état faux (' + j + ') est accepté'); ok(q.ok || (typeof q.aide === 'string' && q.aide.length > 3), ou + ' : refus sans aide'); });
  if (d.type === 'suite') {                                // aucune autre façon de remplir les cases n'est acceptée, sauf images jumelles
    (function essais(X, i) {
      if (i === d.attendu.length) { if (F.juge(d, { cases: X }).ok) ok(X.every(function (c, j) { return c === 'F' || d.palette[c] === d.attendu[j]; }), ou + ' : un mauvais ordre est accepté'); return; }
      if (d.fixes.indexOf(i) >= 0) { essais(X.concat('F'), i + 1); return; }
      for (var j = 0; j < d.palette.length; j++) if (X.indexOf(j) < 0) essais(X.concat(j), i + 1);
    })([], 0);
  }
  attendu(act.id, k, d, ou);
}

[4, 7, 9].forEach(function (age) {
  var ids = {};
  ok(F.ACT[age].length >= 8, age + ' ans : pas assez d\'activités');
  F.ACT[age].forEach(function (act) {
    ok(!ids[act.id], 'activité en double : ' + act.id); ids[act.id] = 1;
    ok(act.nom && act.nom.length < 30, act.id + ' : nom trop long'); dessin(act.dessin, act.id);
    var signatures = {};
    for (var g = 1; g <= GRAINES; g++) {
      var ds = F.defis(age, act.id, g);
      ok(egal(ds, F.defis(age, act.id, g)), act.id + ' graine ' + g + ' : pas rejouable');
      ok(ds.length === (act.id === 'libre' ? 1 : act.id === 'cinema' ? 4 : 5), act.id + ' graine ' + g + ' : ' + ds.length + ' défis');
      ds.forEach(function (d, k) { controle(age, act, d, k, g); });
      signatures[JSON.stringify(ds)] = 1;
    }
    if (['cinema', 'libre'].indexOf(act.id) < 0 && GRAINES >= 50) ok(Object.keys(signatures).length >= 4, act.id + ' : pas assez de variété (' + Object.keys(signatures).length + ' parties différentes)');
  });
});

/* ───────── pas de question ambiguë, et des aides qui expliquent ───────── */
// l'œuf du début est entier : la fente ne se voit qu'ensuite (sinon la première et la deuxième image sont les mêmes)
ok((D.image('oeuf@0').match(/61 78/g) || []).length === 1 && (D.image('oeuf@333').match(/61 78/g) || []).length === 2, 'œuf : la fente doit apparaître entre la première et la deuxième image');
for (var gz = 1; gz <= 200; gz++) {
  F.defis(7, 'zoo', gz).forEach(function (d) {
    if (!d.sujet || !d.sujet.bande) return;
    var trou = d.sujet.bande.indexOf(null), f = d.options[d.bon].img.split('@')[0], a = F.cles(f, 6);
    d.options.forEach(function (o, k) { ok(k === d.bon || f === 'marche' || a.indexOf(o.img) !== (6 - trou) % 6, 'zootrope, graine ' + gz + ' : l\'image miroir du cycle ressemble trop à la bonne'); });
  });
  ['ordre', 'manque', 'thauma', 'bruit'].forEach(function (id) { F.defis(4, id, gz).forEach(function (d) {
    F.faux(d).forEach(function (X) { var q = F.juge(d, X); if (!q.vide) ok(q.aide.length >= 35 && !/^(Regarde|Écoute|Essaie) (bien|encore)\b[^:]*$/.test(q.aide), id + ' : l\'aide n\'explique rien : ' + q.aide); });
  }); });
}
F.defis(4, 'emotion', 1).forEach(function (d) { (F.EMOTIONS[d.emotion].aussi || []).forEach(function (v) { ok(F.juge(d, { v: v }).ok, d.emotion + ' : ce visage se défend aussi : ' + v); }); ok(!F.juge(d, { v: d.depart }).ok, d.emotion + ' : réussi sans rien toucher'); });

/* ───────── les données fixes ───────── */
var visages = {};
Object.keys(F.EMOTIONS).forEach(function (e) { var E = F.EMOTIONS[e]; ok(!visages[E.v.join()], 'deux émotions avec le même visage : ' + e); visages[E.v.join()] = 1; texte(E.t, e); texte(E.aide, e); dessin('emo:' + E.scene + ':' + E.v.join(':'), e); });
Object.keys(F.SONS).forEach(function (s) { ok(F.FILMS[F.SONS[s].film], 'son sans film : ' + s); });
Object.keys(F.FILMS).forEach(function (f) { ok(D.F[f], 'film sans dessin : ' + f); [0, 137, 500, 863, 1000].forEach(function (t) { dessin(f + '@' + t, f); }); });
['joie', 'dit', 'oups', 'pense'].forEach(function (h) { dessin('tete:' + h, 'tête'); });
D.TAMPONS.forEach(function (t) { ok(D.tampon(t, 20, 20).length > 20, 'tampon ' + t); });
ok(D.libre([{ c: 1, w: 2.5, p: [10, 10, 40, 60] }, { t: 't', k: 'grigri', x: 100, y: 100 }]).indexOf('M5 5L20 30') > 0, 'le dessin libre ne trace pas les traits');
ok(F.html('Un *mot* : oui !') === 'Un <em>mot</em>\u00a0: oui\u00a0!' && F.voix('Un *mot*') === 'Un mot', 'mise en forme des textes');
// ce qu'on voit sur les films de la ligne de temps
ok(D.geo.rebond(0.25) && D.geo.rebond(0.75) && !D.geo.rebond(0.125) && !D.geo.rebond(0.5), 'le ballon ne touche pas le sol au bon moment');
ok(D.geo.marche(0) && D.geo.marche(0.5) && !D.geo.marche(0.25), 'les pas de la marche');
ok(D.geo.phase(0) === 2 && D.geo.phase(0.5) === 0 && D.geo.phase(0.8) === 1, 'les phases du rebond');

/* ───────── le lecteur : la bonne image au bon moment, même si l'écran rame ───────── */
(function () {
  var file = [], t = 0, vues = [], passages = [], fins = 0, L, k, attendue, h = F.alea(5);
  function horloge() { return { raf: function (f) { file.push(f); return file.length; }, caf: function () { file = []; } }; }
  function avance(dt) { t += dt; var f = file.shift(); if (f) f(t); }
  [2, 6, 12, 24].forEach(function (ips) {
    file = []; t = 1000 * h(); vues = []; passages = [];
    var c = horloge(), t0;
    L = new Lecteur({ n: 7, ips: ips, raf: c.raf, caf: c.caf, surImage: function (i) { vues.push(i); }, surPassage: function (i) { passages.push(i); } });
    L.lire(); avance(0); t0 = t;
    for (k = 0; k < 400; k++) { avance(h() < 0.1 ? 60 + 200 * h() : 16.7 * (0.6 + 0.8 * h())); attendue = Math.floor((t - t0) * ips / 1000 + 1e-7); if (L.i !== attendue % 7) { ok(false, 'lecteur à ' + ips + ' images par seconde : image ' + L.i + ' au lieu de ' + (attendue % 7)); break; } }
    ok(k === 400, 'lecteur à ' + ips + ' images par seconde : cadence perdue');
    ok(passages.every(function (p, j) { return p === j % 7; }) && passages.length === attendue + 1, 'lecteur à ' + ips + ' : une image a été sautée ou répétée pour les bruitages');
    ok(L.tours === Math.floor(attendue / 7), 'lecteur : mauvais compte de tours');
    L.pause(); var fige = L.i; avance(500); avance(500); ok(L.i === fige && !L.joue, 'lecteur : la pause ne tient pas');
  });
  // une seconde pile à 12 images par seconde = 12 images
  file = []; t = 0; vues = []; var c2 = horloge();
  L = new Lecteur({ n: 100, ips: 12, raf: c2.raf, caf: c2.caf, surImage: function (i) { vues.push(i); } });
  L.lire(); avance(0); for (k = 0; k < 60; k++) avance(1000 / 60);
  ok(L.i === 12, 'lecteur : ' + L.i + ' images en une seconde à 12 images par seconde');
  L.cadence(24); avance(1); for (k = 0; k < 30; k++) avance(1000 / 60);
  ok(L.i === 24, 'lecteur : le changement de cadence fait sauter le film (' + L.i + ')');
  // sans boucle : s'arrête sur la dernière image, prévient une fois
  file = []; t = 0; fins = 0; var c3 = horloge();
  L = new Lecteur({ n: 4, ips: 10, boucle: false, raf: c3.raf, caf: c3.caf, surFin: function () { fins++; } });
  L.lire(); avance(0); for (k = 0; k < 40; k++) avance(50);
  ok(L.i === 3 && !L.joue && fins === 1, 'lecteur sans boucle : fin mal gérée');
  L.aller(-1); ok(L.i === 3, 'lecteur : aller(-1)'); L.longueur(8); ok(L.n === 8 && L.i <= 7, 'lecteur : longueur');
})();

/* ───────── les fichiers ───────── */
var ici = __dirname, page = fs.readFileSync(path.join(ici, 'index.html'), 'utf8');
['index.html', 'style.css', 'donnees.js', 'grands.js', 'dessins.js', 'lecteur.js', 'jeu.js', 'verifier.js', 'apercu.jpg'].forEach(function (f) { ok(fs.existsSync(path.join(ici, f)), 'fichier absent : ' + f); });
['donnees.js', 'grands.js', 'dessins.js', 'lecteur.js', 'jeu.js', 'style.css', '../cartes/paquet.js', '../jeux/'].forEach(function (f) { ok(page.replace(/\?v=\d+/g, '').indexOf('"' + f + '"') > 0, 'index.html ne charge pas ' + f); });
ok(/lang="fr"/.test(page) && /cahier\/cahier\.css/.test(page) && /<title>Le studio de dessin animé<\/title>/.test(page), 'index.html : langue, police ou titre');
['index.html', 'style.css', 'donnees.js', 'grands.js', 'dessins.js', 'lecteur.js', 'jeu.js'].forEach(function (f) {
  var s = fs.readFileSync(path.join(ici, f), 'utf8');
  ok(!/[\u{1F000}-\u{1FFFF}\u2600-\u27BF]/u.test(s), f + ' : un émoji traîne');
  ok(!/https?:\/\//.test(s.replace(/https:\/\/fonts\.(googleapis|gstatic)\.com/g, '')), f + ' : une adresse extérieure (seule la police Baloo 2 vient d\'ailleurs)');
});
var jeu = fs.readFileSync(path.join(ici, 'jeu.js'), 'utf8');
ok(/requestAnimationFrame/.test(fs.readFileSync(path.join(ici, 'lecteur.js'), 'utf8')) && /prefers-reduced-motion/.test(jeu) && /speechSynthesis/.test(jeu) && /Paquet\.donner/.test(jeu) && /localStorage/.test(jeu), 'jeu.js : il manque une convention du site');
if (fs.existsSync(path.join(ici, 'apercu.jpg'))) {
  var b = fs.readFileSync(path.join(ici, 'apercu.jpg')), i = 2, w = 0, hh = 0;
  while (i < b.length) { if (b[i] !== 0xFF) break; var m = b[i + 1], l = b.readUInt16BE(i + 2); if (m >= 0xC0 && m <= 0xCF && m !== 0xC4 && m !== 0xC8 && m !== 0xCC) { hh = b.readUInt16BE(i + 5); w = b.readUInt16BE(i + 7); break; } i += 2 + l; }
  ok(w === 640 && hh === 360, 'apercu.jpg fait ' + w + ' x ' + hh + ' au lieu de 640 x 360');
}

if (defauts.length) { console.log(defauts.length + ' défaut(s) sur ' + faits + ' contrôles :'); defauts.forEach(function (d) { console.log('  - ' + d); }); process.exit(1); }
console.log('Tout va bien : ' + faits + ' contrôles, ' + GRAINES + ' graines par activité, ' + Object.keys(vus).length + ' dessins différents.');
