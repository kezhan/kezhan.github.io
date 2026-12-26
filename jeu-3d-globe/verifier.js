#!/usr/bin/env node
// node jeu-3d-globe/verifier.js : la série difficile sans navigateur. Chaque réponse est recalculée ici (coordonnées, heures, distances), et chaque lieu à
// toucher est cherché dans la carte du jeu (contours de terre.js). Contrôle aussi la forme de toutes les missions. Code 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path'), n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('  ✗ ' + t); } }
function module_(f) { return import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, f)).toString('base64')); }
var R = Math.PI / 180, KM = 6371;
function v3(a, b) { return [Math.cos(a * R) * Math.cos(b * R), Math.cos(a * R) * Math.sin(b * R), Math.sin(a * R)]; }
function dist(a, b, c, d) { var p = v3(a, b), q = v3(c, d); return Math.acos(Math.max(-1, Math.min(1, p[0] * q[0] + p[1] * q[1] + p[2] * q[2]))) / R; }
function coord(t) { var m = /(\d+)° ([NS]), (\d+)° ([EO])/.exec(t); return m && [m[1] * (m[2] === 'N' ? 1 : -1), m[3] * (m[4] === 'E' ? 1 : -1)]; }
function dans(a, lat, lon) { var d = false, i, j; for (i = 0, j = a.length - 2; i < a.length; j = i, i += 2) if ((a[i + 1] > lat) !== (a[j + 1] > lat) && lon < (a[j] - a[i]) * (lat - a[i + 1]) / (a[j + 1] - a[i + 1]) + a[i]) d = !d; return d; }
Promise.all([module_('donnees.js'), module_('terre.js')]).then(function (l) {
  var D = l[0], P = l[1].PAYS, M = {}, VILLES = { 'Le Caire': [30.04, 31.24], Durban: [-29.86, 31.02], 'Saint-Pétersbourg': [59.94, 30.31], 'La Nouvelle-Orléans': [29.95, -90.07] };
  function pays(id, p) { return P[id].some(function (a) { return dans(a, p[0], p[1]); }); }
  function bon(e) { return e.choix.filter(function (c) { return c.ok; })[0].t; }
  [4, 7, 9].forEach(function (s) {
    var ids = {}; D.MISSIONS[s].forEach(function (m) {
      ok(!ids[m.id] && m.nom && m.picto, s + ' ' + m.id + ' : identifiant double, nom ou dessin'); ids[m.id] = 1; if (s === 9) M[m.id] = m.etapes;
      m.etapes.forEach(function (e, i) {
        var ou = s + ' ' + m.id + ' ' + (i + 1); ok(e.texte && e.bravo && (e.type === 'quiz' || e.aide), ou + ' : consigne, aide ou bravo'); ok(!/[47] ans/.test(e.texte + e.bravo), ou + ' : âge écrit');
        if (e.type === 'quiz') { ok(e.choix.filter(function (c) { return c.ok; }).length === 1 && e.choix.every(function (c) { return c.ok || c.aide; }), ou + ' : une bonne réponse, et une aide à chaque erreur'); ok(new Set(e.choix.map(function (c) { return c.t; })).size === e.choix.length, ou + ' : réponses en double'); }
        if (s !== 9) return;
        ok(e.vue, ou + ' : pas de vue');
        if (e.cible && e.cible.g === 'zone') {
          var c = coord(e.texte), g = e.montre && e.montre.grille; if (c) ok(c[0] === e.cible.lat && c[1] === e.cible.lon, ou + ' : la consigne dit ' + c + ', le jeu attend ' + e.cible.lat + ',' + e.cible.lon);
          ok(e.vue[0] === e.cible.lat && e.vue[1] === e.cible.lon && g, ou + ' : la vue ou le quadrillage'); if (VILLES[e.etiquette]) ok(dist(e.cible.lat, e.cible.lon, VILLES[e.etiquette][0], VILLES[e.etiquette][1]) < 1.6, ou + ' : ' + e.etiquette + ' est loin de là');
        }
        ((e.montre || {}).heures || []).forEach(function (h) { ok(dist(e.vue[0], e.vue[1], h[1], h[2]) < 72, ou + ' : ' + h[0] + ' n’est pas visible'); });
        ((e.montre || {}).points || []).forEach(function (h) { ok(dist(e.vue[0], e.vue[1], h[0], h[1]) < 72, ou + ' : ' + h[2] + ' n’est pas visible'); });
        // les questions avec horloges : midi est à la longitude « vue + soleil »
        var az = e.soleil != null ? e.soleil : m.soleil; ((e.montre || {}).heures || []).filter(function (h) { return h[3]; }).forEach(function (h) { var t = (12 + (h[2] - e.vue[1] - az) / 15 + 24) % 24; ok(parseInt(bon(e), 10) === t, ou + ' : l’horloge dira ' + t + ', la réponse est ' + bon(e)); });
      });
    });
  });
  ok(D.MISSIONS[9].length === 8, 'huit missions difficiles');
  // coordonnées lues : la bonne réponse est l'arrondi de la ville marquée, les autres non
  [0, 1].forEach(function (i) { var e = M.lire[i], v = e.montre.points[0], a = coord(bon(e)); ok(Math.round(v[0]) === a[0] && Math.round(v[1]) === a[1], 'coordonnées de ' + v[2]); });
  var pres = M.lire[2].montre.points.slice().sort(function (a, b) { return Math.abs(a[0]) - Math.abs(b[0]); })[0][2]; ok(bon(M.lire[2]).indexOf(pres) === 0, 'la ville la plus proche de l’équateur est ' + pres);
  M.lire[2].choix.forEach(function (c, i) { var v = M.lire[2].montre.points[i], m = /(\d+)° ([NS])/.exec(c.t); ok(c.t.indexOf(v[2]) === 0 && Math.round(v[0]) === m[1] * (m[2] === 'N' ? 1 : -1), 'latitude de ' + v[2]); });
  ok(parseInt(bon(M.heures[0]), 10) === 360 / 24, '15 degrés par heure'); ok(coord('0° N, ' + bon(M.heures[4]))[1] === (12 - 16) * 15, 'la longitude du capitaine'); ok(M.heures[4].vue[1] + M.heures[4].soleil === -60, 'midi chez le capitaine');
  ok(parseInt(bon(M.fuseaux[0]), 10) === 10 + 8 - 6, 'l’avion de New York'); ok(parseInt(bon(M.fuseaux[1]), 10) === 21 - 8, 'l’appel à Tokyo');
  // les décalages annoncés, selon le navigateur (base des fuseaux horaires), en plein hiver
  function utc(z) { var d = new Date(Date.UTC(2026, 11, 31, 11)), h = +new Intl.DateTimeFormat('fr-FR', { timeZone: z, hour: 'numeric', hourCycle: 'h23' }).format(d).replace(/\D/g, ''); return h; }
  ok(utc('Europe/Paris') === 12 && utc('America/New_York') === 6 && utc('Asia/Tokyo') === 20 && utc('Pacific/Auckland') === 0, 'décalages réels : Paris ' + utc('Europe/Paris') + ', New York ' + utc('America/New_York') + ', Tokyo ' + utc('Asia/Tokyo') + ', Auckland ' + utc('Pacific/Auckland'));
  // distances
  ok(Math.abs(48.86 * KM * R - 5400) < 100, 'Paris à l’équateur : ' + Math.round(48.86 * KM * R)); var r = M.route[1].montre.routes, vert = dist(r[0][0], r[0][1], r[1][0], r[1][1]) * KM * R, plat = 0, i, p, q;
  for (i = 0; i < 200; i++) { p = [0, 1].map(function (k) { return r[0][k] + (r[1][k] - r[0][k]) * i / 200; }); q = [0, 1].map(function (k) { return r[0][k] + (r[1][k] - r[0][k]) * (i + 1) / 200; }); plat += dist(p[0], p[1], q[0], q[1]) * KM * R; }
  ok(Math.abs(vert - 9100) < 60 && plat > vert + 500, 'routes : ' + Math.round(vert) + ' et ' + Math.round(plat) + ' km');
  function antipode(a, b) { return dist(a[0], a[1], b[0], b[1]) > 179.9; } ok(antipode([48.86, 2.35], [M.route[2].cible.lat, M.route[2].cible.lon]), 'l’antipode de Paris'); ok(antipode([45, -90], [M.tresor[3].cible.lat, M.tresor[3].cible.lon]), 'le trésor');
  ok(pays('madagascar', [-20, 46]) && pays('australie', [-23.4, 134]) && pays('etatsunis', [45, -90]) && pays('egypte', [30, 30]), 'les lieux de la carte au trésor'); ok(M.tresor[2].cible.lat === 90 / 2 && M.tresor[2].cible.lon === (6 - 12) * 15, 'le troisième indice');
  ok(M.tropiques[0].cible.lat === 23.4 && Math.abs(M.tropiques[1].cible.lat - (90 - 23.4)) < .01, 'tropique et cercle polaire');
  console.log(n + ' contrôles. ' + (ko ? ko + ' ÉCHEC(S)' : 'Tout est juste (routes de Paris à Los Angeles : ' + Math.round(vert) + ' et ' + Math.round(plat) + ' km).')); process.exit(ko ? 1 : 0);
}).catch(function (e) { console.error(e); process.exit(1); });
