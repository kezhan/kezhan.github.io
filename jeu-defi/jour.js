/* Quel défi aujourd'hui ? Le calcul du jour, et la petite carte que montrent le sommaire, la page du joueur et l'île.
 *
 * LE JOUR : seule la date de l'appareil compte (année, mois, jour), jamais l'heure ni le fuseau : le même défi pour tous ceux qui vivent le même jour, sans serveur.
 *   Un défi à dates (« quand ») tombe une fois par an, un jour de sa saison qui change d'une année à l'autre. Tous les autres jours, les défis de toute l'année défilent dans un ordre fixe
 *   qui mélange les matières : aucun ne revient avant que tous les autres soient passés.
 * LE RECHANGE : un défi qui se fait partout (p: 1), pris loin de ceux de la semaine.
 *
 * LA CARTE, sur une autre page :   <a data-defi href="../jeu-defi/">…</a><script src="../jeu-defi/jour.js" defer></script>
 *   Le lien marche sans script. Avec, jour.js va chercher le titre et l'image quand la page a fini d'arriver. La place est réservée : rien ne bouge. */
(function (racine) {
  'use strict';
  var J = {}, JOUR = 864e5, DEBUT = Date.UTC(2026, 11, 28) / JOUR;      // le premier jour du tour : un lundi
  function numero(a, m, j) { return Math.round(Date.UTC(a, m - 1, j) / JOUR); }
  J.numero = function (d) { return numero(d.getFullYear(), d.getMonth() + 1, d.getDate()); };
  J.jour = function (n) { var d = new Date(n * JOUR); return { a: d.getUTCFullYear(), m: d.getUTCMonth() + 1, j: d.getUTCDate(), s: d.getUTCDay() }; };
  J.cle = function (n) { return new Date(n * JOUR).toISOString().slice(0, 10); };
  J.deCle = function (c) { var p = String(c).split('-').map(Number); return numero(p[0], p[1], p[2]); };
  var MOIS = 'janvier février mars avril mai juin juillet août septembre octobre novembre décembre'.split(' '), SEMAINE = 'dimanche lundi mardi mercredi jeudi vendredi samedi'.split(' ');
  J.enLettres = function (n) { var d = J.jour(n); return SEMAINE[d.s] + ' ' + (d.j === 1 ? '1er' : d.j) + ' ' + MOIS[d.m - 1]; };
  function bissextile(a) { return a % 4 === 0 && a % 100 !== 0 || a % 400 === 0; }
  function mod(x, n) { return (x % n + n) % n; }
  function graine(s) { var h = 7; for (var i = 0; i < s.length; i++) h = (h * 31 + s.charCodeAt(i)) % 100003; return h; }

  /* ---------- l'ordre du tour : à chaque pas, la matière la plus en retard sur sa part, jamais deux fois la même de suite ---------- */
  function ordre(liste) {
    var g = liste.filter(function (d) { return !d.quand; }), N = g.length, par = {}, noms = [], pris = {}, r = [], avant = '';
    g.forEach(function (d) { if (!par[d.m]) { par[d.m] = []; noms.push(d.m); pris[d.m] = 0; } par[d.m].push(d); });
    for (var k = 0; k < N; k++) {
      var mieux = null, retard = -1e9;
      noms.forEach(function (m) { var n = par[m].length; if (pris[m] >= n || m === avant || k === N - 1 && m === r[0].m) return; var x = (k + 0.5) * n / N - pris[m]; if (k === 0 && m !== noms[0]) return; if (x > retard + 1e-9) { retard = x; mieux = m; } });
      if (!mieux) mieux = noms.filter(function (m) { return pris[m] < par[m].length; })[0];
      r.push(par[mieux][pris[mieux]++]); avant = mieux;
    }
    // le raccord : le dernier du tour n'est jamais de la matière du premier (on le glisse dans le dernier creux où il n'a pas de voisin pareil)
    if (N > 2 && r[N - 1].m === r[0].m) { var bout = r.pop(); for (var p = r.length - 1; p > 0; p--) if (r[p].m !== bout.m && r[p - 1].m !== bout.m) break; r.splice(p, 0, bout); }
    return r;
  }

  /* ---------- les défis à dates d'une saison qui commence l'année a : { numéro du jour: défi } ---------- */
  function saison(liste, a) {
    var plan = {}, l = liste.filter(function (d) { return d.quand; }).map(function (d) {
      var x = d.quand[0].split('-').map(Number), y = d.quand[1].split('-').map(Number), fin = d.quand[1] < d.quand[0] ? a + 1 : a;
      if (d.quand[0] === '02-29' && !bissextile(a)) return null;
      var de = numero(a, x[0], x[1]); return { d: d, de: de, n: numero(fin, y[0], y[1]) - de + 1 };
    }).filter(Boolean).sort(function (p, q) { return p.n - q.n || (p.d.i < q.d.i ? -1 : 1); });      // les plus serrés choisissent d'abord
    l.forEach(function (s) { for (var k = 0, o = (graine(s.d.i) + a * 7) % s.n; k < s.n; k++) { var n = s.de + (o + k) % s.n; if (!plan[n]) { plan[n] = s.d; return; } } });
    return plan;
  }

  J.calendrier = function (liste) {
    var tour = ordre(liste), plans = {}, C = { tour: tour };
    function plan(a) { return plans[a] || (plans[a] = saison(liste, a)); }
    function special(n) { var a = J.jour(n).a; return plan(a)[n] || plan(a - 1)[n] || null; }
    function avant(n) {      // combien de jours à date entre le début du tour et le jour n (en moins, si n est avant)
      var c = 0, bas = Math.min(n, DEBUT), haut = Math.max(n, DEBUT); for (var a = J.jour(bas).a - 1; a <= J.jour(haut).a; a++) Object.keys(plan(a)).forEach(function (k) { if (+k >= bas && +k < haut) c++; });
      return n >= DEBUT ? c : -c;
    }
    C.special = special;
    C.du = function (n) { return special(n) || tour[mod(n - DEBUT - avant(n), tour.length)]; };
    C.rechange = function (n) {
      var pres = {}, p = tour.filter(function (d) { return d.p; }), k; for (k = -6; k <= 6; k++) pres[C.du(n + k).i] = 1;
      for (k = 0; k < p.length; k++) { var d = p[mod(n * 11 + k, p.length)]; if (!pres[d.i]) return d; } return p[0];
    };
    return C;
  };

  /* ---------- la Lune : son âge en jours depuis la nouvelle lune, à quelques heures près ---------- */
  var MOIS_LUNE = 29.530588853;
  J.lune = function (n) {      // vers 19 h, temps universel, ce jour-là
    var age = mod(n + 19 / 24 - (Date.UTC(2000, 0, 6, 18, 14) / JOUR), MOIS_LUNE), part = (1 - Math.cos(2 * Math.PI * age / MOIS_LUNE)) / 2;
    return { age: age, part: part, croit: age < MOIS_LUNE / 2, f: age < 1.5 || age > MOIS_LUNE - 1.5 ? 0 : part > 0.97 ? 4 : age < MOIS_LUNE / 2 ? (part < 0.4 ? 1 : part < 0.6 ? 2 : 3) : (part < 0.4 ? 7 : part < 0.6 ? 6 : 5) };
  };
  J.PHASES = ['la nouvelle lune, invisible', 'un croissant qui grandit', 'une moitié qui grandit', 'une grosse lune qui grandit', 'la pleine lune', 'une grosse lune qui diminue', 'une moitié qui diminue', 'un croissant qui diminue'];

  // l'apostrophe et les espaces qui ne se coupent pas
  J.propre = function (t) { return String(t).replace(/'/g, '’').replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})\b/g, '$1\u202f$2').replace(/(\d) (cm|m|km|mètres|minutes?|secondes?|heures|ans|degrés)\b/g, '$1\u00a0$2'); };

  racine.DefiJour = J; if (typeof module !== 'undefined') { module.exports = J; return; }

  /* ---------- la petite carte ---------- */
  var ICI = (document.currentScript && document.currentScript.src || '../jeu-defi/jour.js').replace(/jour\.js.*$/, '');
  J.charger = function (noms, fini) { if (!noms.length) return fini(); var s = document.createElement('script'); s.src = ICI + noms[0]; s.onload = function () { J.charger(noms.slice(1), fini); }; document.body.appendChild(s); };
  J.fait = function (i, n) { try { var f = JSON.parse(localStorage.getItem('defis-v1')); return !!(f && f.faits && f.faits[J.cle(n) + ' ' + i]); } catch (e) { return false; } };
  function remplir(a) {
    var n = J.numero(new Date()), d = J.calendrier(racine.DEFIS.liste).du(n); a.dataset.defi = d.i; a.textContent = '';
    var v = document.createElement('span'), t = document.createElement('span'), p = document.createElement('small'), b = document.createElement('b'); v.className = 'vue'; v.setAttribute('aria-hidden', 'true'); t.className = 'mots';
    if (racine.DessinsDefi) v.innerHTML = racine.DessinsDefi.scene(d.i); p.textContent = J.fait(d.i, n) ? 'Défi du jour\u00a0: c’est fait\u00a0!' : 'Le défi du jour, en vrai'; b.textContent = J.propre(d.n); t.appendChild(p); t.appendChild(b); a.appendChild(v); a.appendChild(t);
  }
  function cartes() { var l = document.querySelectorAll('a[data-defi]'); if (l.length) J.charger(['defis.js', 'dessins.js'], function () { [].forEach.call(l, remplir); }); }
  if (document.querySelector && !racine.DEFIS) { if (document.readyState === 'complete') cartes(); else window.addEventListener('load', cartes); }
  window.addEventListener('pageshow', function (e) { if (e.persisted && racine.DEFIS) [].forEach.call(document.querySelectorAll('a[data-defi]'), remplir); });
})(typeof window === 'undefined' ? {} : window);
