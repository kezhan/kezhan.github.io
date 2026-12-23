// node outils/mesurer.js [http://localhost:8731/jeu-chinois/] [--detail]
// Mesure la reconnaissance du tracé sur des milliers de traits simulés (graine fixe, donc rejouable) :
//  - des tracés JUSTES mais maladroits (tremblés, décalés, plus petits, plus grands, rapides, lents, penchés…) : ils doivent être acceptés ;
//  - des tracés FAUX (à l'envers, un autre trait du caractère, un trait tourné, gribouillage, tapotement, rond, minuscule, loin) : refusés.
// Pour chaque âge, chaque trait des 60 caractères et des 8 gestes de base passe par toutes les épreuves.
// Il faut servir le site (n'importe quel serveur statique à la racine du dépôt). Sort avec le code 1 si un seuil n'est pas tenu.
'use strict';
var chromium = require('playwright').chromium;
var URL_JEU = (process.argv[2] && process.argv[2].indexOf('http') === 0) ? process.argv[2] : 'http://localhost:8731/jeu-chinois/';
var DETAIL = process.argv.indexOf('--detail') >= 0;

// Tout ce qui suit tourne dans la page, avec la vraie fonction de jugement du jeu.
function mesure(detail) {
  var P = window.__pinceau, L = window.LECONS, H = window.HANZI;
  var graine = 20240607;
  function alea() { graine |= 0; graine = graine + 0x6D2B79F5 | 0; var t = Math.imul(graine ^ graine >>> 15, 1 | graine); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }
  function gauss() { var u = 0, v = 0; while (!u) u = alea(); while (!v) v = alea(); return Math.sqrt(-2 * Math.log(u)) * Math.cos(6.2832 * v); }
  function dist(a, b) { var dx = a[0] - b[0], dy = a[1] - b[1]; return Math.sqrt(dx * dx + dy * dy); }
  function longueur(p) { var s = 0; for (var i = 1; i < p.length; i++) s += dist(p[i - 1], p[i]); return s; }
  function reech(p, n) {
    var tot = longueur(p), out = [], i, j = 1, acc = 0;
    for (i = 0; i < n; i++) {
      var cible = tot * i / (n - 1);
      while (j < p.length - 1 && acc + dist(p[j - 1], p[j]) < cible) { acc += dist(p[j - 1], p[j]); j++; }
      var d = dist(p[j - 1], p[j]), f = d ? Math.min(1, Math.max(0, (cible - acc) / d)) : 0;
      out.push([p[j - 1][0] + (p[j][0] - p[j - 1][0]) * f, p[j - 1][1] + (p[j][1] - p[j - 1][1]) * f]);
    }
    return out;
  }
  function centre(p) { var q = reech(p, 24), x = 0, y = 0; q.forEach(function (a) { x += a[0]; y += a[1]; }); return [x / 24, y / 24]; }
  // la main : n points le long de la médiane (une main qui va vite en pose peu, et coupe les coins)
  function main(md, n) { return reech(md, n || 28); }
  function arrondi(p) { var o = [p[0]], i; for (i = 0; i < p.length - 1; i++) { o.push([p[i][0] * 0.75 + p[i + 1][0] * 0.25, p[i][1] * 0.75 + p[i + 1][1] * 0.25], [p[i][0] * 0.25 + p[i + 1][0] * 0.75, p[i][1] * 0.25 + p[i + 1][1] * 0.75]); } o.push(p[p.length - 1]); return o; }
  function tremble(p, amp) {   // une ondulation lente (la main qui hésite, une vague tous les 130 à 320) et un petit grain plus serré
    var lg = longueur(p), f1 = lg / entre(130, 320), f2 = lg / entre(45, 90), p1 = alea() * 6.28, p2 = alea() * 6.28, n = p.length;
    return p.map(function (q, i) {
      var a = p[Math.max(0, i - 1)], b = p[Math.min(n - 1, i + 1)], d = dist(a, b) || 1, nx = -(b[1] - a[1]) / d, ny = (b[0] - a[0]) / d, u = i / (n - 1);
      var w = amp * (0.7 * Math.sin(u * 6.28 * f1 + p1) + 0.3 * Math.sin(u * 6.28 * f2 + p2));
      return [q[0] + nx * w + gauss() * amp * 0.15, q[1] + ny * w + gauss() * amp * 0.15];
    });
  }
  function decale(p, d) { var a = alea() * 6.2832, dx = Math.cos(a) * d, dy = Math.sin(a) * d; return p.map(function (q) { return [q[0] + dx, q[1] + dy]; }); }
  function echelle(p, s, c) { c = c || centre(p); return p.map(function (q) { return [c[0] + (q[0] - c[0]) * s, c[1] + (q[1] - c[1]) * s]; }); }
  function tourne(p, deg, c) { c = c || centre(p); var r = deg * Math.PI / 180, co = Math.cos(r), si = Math.sin(r); return p.map(function (q) { var x = q[0] - c[0], y = q[1] - c[1]; return [c[0] + x * co - y * si, c[1] + x * si + y * co]; }); }
  function coupe(p, f0, f1) { var q = reech(p, 60); return q.slice(Math.round(f0 * 59), Math.round(f1 * 59) + 1); }
  function allonge(p, f) { var n = p.length, a = p[n - 2], b = p[n - 1], d = dist(a, b) || 1, l = longueur(p) * f; return p.concat([[b[0] + (b[0] - a[0]) / d * l, b[1] + (b[1] - a[1]) / d * l]]); }
  function amp(a, g, i) { return Math.min(a, 6 + g.lon[i] * 0.16); }   // sur un tout petit trait, la main n'a pas le temps de trembler autant
  function entre(a, b) { return a + alea() * (b - a); }
  function signe1() { return alea() < 0.5 ? -1 : 1; }

  // les épreuves : f(médiane, géométrie, numéro, niveau d'âge) rend un tracé, ou null si l'épreuve n'a pas de sens pour ce trait
  var JUSTES = {
    'exact': function (m) { return main(m); },
    'tremblé': function (m, g, i, A) { return tremble(main(m, 40), amp(A.tremble, g, i)); },
    'tremblé fort': function (m, g, i, A) { return tremble(main(m, 40), amp(A.tremble * 1.7, g, i)); },
    'décalé': function (m, g, i, A) { return decale(main(m), A.decale); },
    'décalé fort': function (m, g, i, A) { return decale(main(m), A.decale * 1.6); },
    'plus petit': function (m, g, i, A) { return echelle(main(m), A.petit); },
    'plus grand': function (m, g, i, A) { return echelle(main(m), A.grand); },
    'rapide (peu de points, coins coupés)': function (m) { return arrondi(main(m, 6)).filter(function (q, k) { return k % 2 === 0 || k === 11; }); },
    'lent (beaucoup de points)': function (m) { return tremble(main(m, 140), 5); },
    'penché': function (m, g, i, A) { return tourne(main(m), signe1() * A.penche); },
    'trop court': function (m) { return coupe(main(m), 0.04, 0.84); },
    'trop long': function (m) { return allonge(main(m), 0.14); },
    'tout à la fois': function (m, g, i, A) { return tremble(decale(tourne(echelle(main(m, 36), entre(A.petit + 0.08, A.grand - 0.1)), entre(-A.penche, A.penche) * 0.7), A.decale * entre(0.2, 0.8)), amp(A.tremble * 0.8, g, i)); }
  };
  var FAUX = {
    'à l’envers': function (m) { return tremble(main(m, 36), 8).reverse(); },
    'un autre trait (ordre)': function (m, g, i) { if (g.n - i < 2) return null; var j = i + 1 + Math.floor(alea() * (g.n - i - 1)); return tremble(main(g.med[j], 36), 8); },
    'trait tourné d’un quart': function (m, g, i) { if (g.lon[i] < 150) return null; return tourne(main(m), 90 * signe1()); },
    'tout droit au lieu d’un coin net': function (m, g, i) { var q = main(m), a = q[0], b = q[q.length - 1], c = dist(a, b), f = 0; q.forEach(function (x) { f = Math.max(f, Math.abs((x[0] - a[0]) * (b[1] - a[1]) - (x[1] - a[1]) * (b[0] - a[0])) / (c || 1)); }); if (f < 0.4 * c || g.lon[i] < 300) return null; return tremble(main([a, b], 30), 8); },
    'la moitié du trait seulement': function (m, g, i) { if (g.lon[i] < 250) return null; return alea() < 0.5 ? coupe(main(m), 0, 0.45) : coupe(main(m), 0.55, 1); },
    'gribouillage sur la feuille': function () { var p = [], n = 9 + Math.floor(alea() * 8), k; for (k = 0; k < n; k++) p.push([entre(120, 900), entre(120, 900)]); return main(p, 80); },
    'gribouillage sur le trait': function (m, g, i) { var a = main(m, 16), b = tremble(a.slice().reverse(), 40), c = tremble(a, 50); return tremble(a.concat(b, c, tremble(a.slice().reverse(), 30)), 12); },
    'tapotement au départ': function (m, g, i) { return [m[0].slice()]; },
    'tapotement au milieu': function (m) { var c = centre(m); return [c, [c[0] + 3, c[1] + 2]]; },
    'rond': function (m, g, i) { var c = centre(m), r = Math.max(70, g.lon[i] / 3), p = [], k; for (k = 0; k <= 30; k++) p.push([c[0] + Math.cos(k / 30 * 6.2832) * r, c[1] + Math.sin(k / 30 * 6.2832) * r]); return p; },
    'minuscule': function (m, g, i) { if (g.lon[i] < 150) return null; return echelle(main(m), 0.2); },
    'bon trait mais loin': function (m, g, i) { var c = centre(m), dx = c[0] < 512 ? 420 : -420, dy = c[1] < 512 ? 380 : -380; return main(m).map(function (q) { return [q[0] + dx, q[1] + dy]; }); }
  };
  // ce que des mains de 4 et 7 ans font subir à un trait (unités : le carré du caractère fait 1024)
  var AGES = {
    '4': { tremble: 30, decale: 75, petit: 0.62, grand: 1.5, penche: 16 },
    '7': { tremble: 20, decale: 50, petit: 0.72, grand: 1.35, penche: 11 }
  };

  // l'ancienne règle du jeu, pour pouvoir mesurer une version qui n'a pas encore T.verdict
  function ancien(U, g, i, tol) {
    var lg = longueur(U), r = P.comparer(U, g.med[i], tol), autre = -1, sa = 1e9, j, rj;
    if (lg < 14 && g.lon[i] >= 150) return 'rien';
    for (j = i + 1; j < g.n; j++) { rj = P.comparer(U, g.med[j], tol); if (rj.ok && rj.score < sa) { sa = rj.score; autre = j; } }
    if (r.ok && !(autre >= 0 && sa < r.score * 0.7)) return 'ok';
    return autre >= 0 ? 'ordre' : r.envers ? 'sens' : 'forme';
  }
  function verdict(U, g, i, age) { return P.verdict ? P.verdict(U, g, i, age) : ancien(U, g, i, P.TOL ? P.TOL[age] : TOLV1[age]); }
  var TOLV1 = { '4': { debut: 300, fin: 340, moy: 230, forme: 210, rmin: 0.35, rmax: 2.4, cos: -0.1 }, '7': { debut: 190, fin: 230, moy: 140, forme: 125, rmin: 0.5, rmax: 1.9, cos: 0.2 } };

  var cibles = [];
  L.CARACTERES.forEach(function (k) { cibles.push({ nom: k.c, g: P.geo(k.c) }); });
  Object.keys(L.GESTES).forEach(function (n) { cibles.push({ nom: 'geste ' + n, g: P.geoGeste ? P.geoGeste(n) : null }); });
  cibles = cibles.filter(function (c) { return c.g; });
  var REPETE = 3, res = {}, rates = [];
  ['4', '7'].forEach(function (age) {
    var R = res[age] = { justes: {}, faux: {} };
    [['justes', JUSTES], ['faux', FAUX]].forEach(function (fam) {
      Object.keys(fam[1]).forEach(function (nom) {
        var c = { n: 0, ok: 0, par: {} };
        cibles.forEach(function (cb) {
          var g = cb.g, i, rep;
          for (i = 0; i < g.n; i++) for (rep = 0; rep < REPETE; rep++) {
            var U = fam[1][nom](g.med[i], g, i, AGES[age]); if (!U) continue;
            var v = verdict(U.map(function (q) { return [q[0], q[1], 40]; }), g, i, age);
            c.n++; c.par[v] = (c.par[v] || 0) + 1; if (v === 'ok') c.ok++;
            if (detail && ((fam[0] === 'justes') !== (v === 'ok'))) rates.push(age + ' ans, ' + nom + ' : ' + cb.nom + ' trait ' + (i + 1) + ' → ' + v);
          }
        });
        R[fam[0]][nom] = c;
      });
    });
  });
  return { res: res, rates: rates, version: P.verdict ? 'nouvelle règle' : 'ancienne règle' };
}

(async function () {
  var nav = await chromium.launch(), page = await nav.newPage({ viewport: { width: 1180, height: 820 } });
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  await page.goto(URL_JEU); await page.waitForFunction('window.__pinceau');
  var out = await page.evaluate(mesure, DETAIL), soucis = 0;
  await nav.close();
  function pc(a, b) { return b ? (100 * a / b).toFixed(1).padStart(5) + ' %' : '   —   '; }
  console.log('Reconnaissance du tracé (' + out.version + ')\n');
  // seuils : ce qu'on exige de chaque épreuve
  var SEUIL = { justes: { '4': 97, '7': 93 }, faux: { '4': 97, '7': 98 } };
  // à 4 ans on pardonne exprès un coin arrondi jusqu'à devenir droit, ou un trait resté court ; les épreuves « fort » sont au-delà de ce qu'on promet
  var PARTICULIER = { 'tout droit au lieu d’un coin net': { '4': 40, '7': 90 }, 'la moitié du trait seulement': { '4': 90 }, 'tremblé fort': { '4': 95, '7': 93 }, 'décalé fort': { '4': 93, '7': 93 } };
  ['justes', 'faux'].forEach(function (fam) {
    console.log(fam === 'justes' ? 'Tracés justes mais maladroits : part ACCEPTÉE                 4 ans      7 ans    (essais)' : '\nTracés faux : part REFUSÉE                                    4 ans      7 ans    (essais)');
    var tot = { '4': [0, 0], '7': [0, 0] };
    Object.keys(out.res['4'][fam]).forEach(function (nom) {
      var l = '  ' + nom.padEnd(58);
      ['4', '7'].forEach(function (age) {
        var c = out.res[age][fam][nom], bon = fam === 'justes' ? c.ok : c.n - c.ok; tot[age][0] += bon; tot[age][1] += c.n;
        l += pc(bon, c.n) + '   ';
        var seuil = (PARTICULIER[nom] || {})[age] || SEUIL[fam][age];
        if (100 * bon / c.n < seuil) { soucis++; l += '!'; }
      });
      console.log(l + ' ' + out.res['4'][fam][nom].n + (fam === 'faux' ? '   ' + JSON.stringify(out.res['7'][fam][nom].par) : ''));
    });
    console.log('  ' + 'ENSEMBLE'.padEnd(58) + pc(tot['4'][0], tot['4'][1]) + '   ' + pc(tot['7'][0], tot['7'][1]) + '    ' + tot['4'][1]);
  });
  if (DETAIL) { console.log('\nLes ratés (' + out.rates.length + ') :'); var vus = {}; out.rates.forEach(function (r) { vus[r] = (vus[r] || 0) + 1; }); Object.keys(vus).slice(0, 400).forEach(function (r) { console.log('  ' + r + (vus[r] > 1 ? ' ×' + vus[r] : '')); }); }
  console.log(soucis ? '\n' + soucis + ' épreuve(s) sous le seuil.' : '\nTous les seuils sont tenus.');
  process.exit(soucis ? 1 : 0);
})();
