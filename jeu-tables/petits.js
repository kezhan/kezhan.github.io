/* « Calculer malin », les petites ruses (5 à 7 ans) : on les montre, on ne les nomme jamais. Tout se touche, la voix lit, presque rien n'est écrit.
 *   p-boite : remplir la boîte de dix ; p-papillon : deux ailes pareilles ; p-panier : partir du plus grand et avancer.
 * Pour chacune : faire avec les doigts, dire combien, choisir l'image où l'on voit le plus vite. Puis le mélange : l'enfant choisit son image, et montre ce qu'il a vu dans les nombres.
 * Compter un par un n'est pas une faute : cela marche, c'est seulement plus long. Seule une mauvaise réponse à « combien » compte. */
window.Petits = function (O) {
  'use strict';
  var IDS = ['p-boite', 'p-papillon', 'p-panier'], B = '#4fb4ff', G = '#ff9d4d', TRAIT = ' stroke="#1a1030" stroke-width="3"', T = { id: '', a: 0, b: 0, etape: '' };
  function r(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function rond(x, y, c, R) { return '<circle cx="' + x + '" cy="' + y + '" r="' + (R || 11) + '" fill="' + c + '"' + TRAIT + '/>'; }
  function svg(w, h, d, c) { return '<svg viewBox="0 0 ' + w + ' ' + h + '" aria-hidden="true"' + (c ? ' class="' + c + '"' : '') + '>' + d + '</svg>'; }
  function lots(n, f) { var s = '', i; for (i = 0; i < n; i++) s += f(i); return s; }

  /* ---------- les images ---------- */
  function boite(a, b, x, y) { return '<rect x="' + x + '" y="' + y + '" width="152" height="64" rx="12" fill="#2f2360" stroke="#fff6e0" stroke-width="3"/>' + lots(10, function (i) { var c = i < a ? B : i < a + b ? G : ''; return c ? rond(x + 18 + i % 5 * 29, y + 18 + (i > 4 ? 28 : 0), c) : '<circle cx="' + (x + 18 + i % 5 * 29) + '" cy="' + (y + 18 + (i > 4 ? 28 : 0)) + '" r="9" fill="none" stroke="#a797dd" stroke-width="2.500" stroke-dasharray="4 4"/>'; }); }
  var TACHES = [[0, 0], [1, 0], [0, 1], [1, 1], [0, 2], [1, 2]];      // sur l'aile droite, du corps vers le bord
  function papillon(n, m, grand) {      // n taches à gauche, m à droite, en miroir
    function aile(k, nb, c) { return '<path d="M' + (150 + k * 6) + ' 96C' + (150 + k * 40) + ' 8 ' + (150 + k * 140) + ' 4 ' + (150 + k * 136) + ' 76C' + (150 + k * 134) + ' 104 ' + (150 + k * 104) + ' 112 ' + (150 + k * 92) + ' 114C' + (150 + k * 124) + ' 130 ' + (150 + k * 112) + ' 186 ' + (150 + k * 72) + ' 184C' + (150 + k * 34) + ' 182 ' + (150 + k * 12) + ' 144 ' + (150 + k * 6) + ' 112Z" fill="' + c + '"' + TRAIT + '/>' + lots(nb, function (i) { var t = TACHES[i]; return rond(150 + k * (56 + t[0] * 42 - (t[1] === 2 ? 6 : 0)), 52 + t[1] * 46, k < 0 ? B : G, 14); }); }
    return '<g class="aile g">' + aile(-1, n, '#ffd6ea') + '</g><g class="aile d">' + aile(1, m, '#ffd6ea') + '</g><path d="M150 60C132 34 122 30 114 30M150 60C168 34 178 30 186 30" fill="none" stroke="#1a1030" stroke-width="4" stroke-linecap="round"/><rect x="140" y="58" width="20" height="104" rx="10" fill="#6b4bb8"' + TRAIT + '/><circle cx="150" cy="58" r="15" fill="#6b4bb8"' + TRAIT + '/><circle cx="145" cy="56" r="2.600" fill="#fff"/><circle cx="155" cy="56" r="2.600" fill="#fff"/>';
  }
  function panier(x, y, n, c) { return '<path d="M' + (x - 34) + ' ' + y + 'C' + (x - 34) + ' ' + (y - 42) + ' ' + (x + 34) + ' ' + (y - 42) + ' ' + (x + 34) + ' ' + y + '" fill="none" stroke="#8a5a2b" stroke-width="7"/><path d="M' + (x - 46) + ' ' + y + 'H' + (x + 46) + 'L' + (x + 36) + ' ' + (y + 56) + 'Q' + (x + 34) + ' ' + (y + 64) + ' ' + (x + 26) + ' ' + (y + 64) + 'H' + (x - 26) + 'Q' + (x - 34) + ' ' + (y + 64) + ' ' + (x - 36) + ' ' + (y + 56) + 'Z" fill="' + (c || '#d9994f') + '"' + TRAIT + '/><path d="M' + (x - 42) + ' ' + (y + 20) + 'H' + (x + 42) + 'M' + (x - 38) + ' ' + (y + 42) + 'H' + (x + 38) + '" stroke="#8a5a2b" stroke-width="3"/>' + (n ? '<circle cx="' + x + '" cy="' + (y + 31) + '" r="22" fill="#fff6e0"' + TRAIT + '/><text x="' + x + '" y="' + (y + 41) + '" text-anchor="middle" font-size="30" fill="#1a1030">' + n + '</text>' : ''); }
  function epars(a, b) { return lots(a + b, function (i) { return rond(20 + i % 5 * 34 + (i * 7) % 11, 16 + Math.floor(i / 5) * 28 + (i * 5) % 9, i % 2 && b ? G : B, 9); }); }
  function vignette(id, a, b) {
    if (id === 'p-boite') { a = a || 8; b = b || 4; return svg(200, 104, boite(a, 10 - a, 24, 2) + lots(a + b - 10, function (i) { return rond(36 + i * 24, 86, G, 10); })); }
    if (id === 'p-papillon') return svg(300, 192, papillon(a || 4, a || 4));
    a = a || 6; b = b || 2; return svg(200, 104, panier(56, 36, a) + lots(b, function (i) { return rond(122 + i * 26, 78, G, 11); }));
  }
  // ce que l'enfant a vu dans les nombres : presque dix, deux pareils, un grand et un petit
  function vu(id, a, b) { var n = id === 'p-papillon' ? [a, a] : id === 'p-boite' ? [9, 0] : [6, 2]; if (id === 'p-boite') return svg(200, 104, boite(9, 0, 24, 20)); return svg(200, 104, lots(2, function (k) { return lots(n[k], function (i) { return rond(46 + k * 88 + (n[k] > 3 ? i % 2 * 26 : 13), 22 + Math.floor(n[k] > 3 ? i / 2 : i) * 28, k ? G : B, 11); }); })); }

  /* ---------- l'accueil : trois images et le mélange ---------- */
  function accueil() {
    O.entete(true); if (location.hash !== '#petits') history.replaceState(null, '', location.pathname + location.search + '#petits'); O.points(0, 0); T = { id: '', etape: 'p-accueil' };
    var p = O.page('petits', 'p-accueil');
    IDS.forEach(function (id, i) { var b = O.bouton('image' + (O.petits[id] ? ' sue' : ''), null, function () { O.bruit('pose'); jouer(id); }); b.innerHTML = vignette(id); b.dataset.id = id; b.setAttribute('aria-label', 'Image ' + (i + 1) + (O.petits[id] ? ', déjà jouée' : '')); p.appendChild(b); });
    var m = O.bouton('image tout', null, function () { O.bruit('pose'); melanger(); }); m.innerHTML = '<span>' + IDS.map(function (id) { return vignette(id); }).join('') + '</span>'; m.dataset.id = 'tout'; m.setAttribute('aria-label', 'Tout mélangé : à toi de choisir'); p.appendChild(m);
    var g = O.bouton('versGrandes', 'Toutes les ruses', function () { O.bruit('pose'); O.carte(); }); p.appendChild(g);
    O.dit('Touche une image. On va jouer avec les nombres !');
  }

  /* ---------- les tirages ---------- */
  function tirer(id) { var a, dur = O.N >= 6; if (id === 'p-boite') { a = r(dur ? 7 : 8, 9); return [a, r(11 - a, dur ? 6 : 4)]; } if (id === 'p-papillon') { a = r(dur ? 3 : 2, dur ? 6 : 5); return [a, a]; } a = r(5, 6); return [r(1, 3), a]; }
  // le meilleur choix pour un calcul : refait aussi par outils/petits.js
  function range(id, v) { var g = Math.max(v[0], v[2]), p = Math.min(v[0], v[2]); return id === 'p-papillon' ? [g, g] : id === 'p-boite' ? [g, p] : [p, g]; }

  function jouer(id) {
    if (IDS.indexOf(id) < 0) return false; O.entete(false); var v = O.calcul(), n = v && window.Ruses.petite(v[0], '+', v[2]) === id ? range(id, v) : tirer(id); T = { id: id };
    history.replaceState(null, '', location.pathname + location.search + '#' + id);
    faire(id, n[0], n[1], 0, 2, function () { comparer(id, n[0], n[1]); }); return true;
  }

  /* ---------- 1. faire avec les doigts ---------- */
  function scene(cls, i, n, etape) { var p = O.page('petitjeu ' + cls, etape || 'p-faire'); O.points(i, n); T.etape = etape || 'p-faire'; return p; }
  function calcul(a, b, plein) { return O.el('div', 'calcul', a + ' + ' + b + (plein ? ' = ' + (a + b) : '')); }
  function faire(id, a, b, i, n, fini) {
    T.id = id; T.a = a; T.b = b; var p = scene(id, i, n), z = O.el('div', 'terrain'); p.appendChild(calcul(a, b)); p.appendChild(z); O.dit('');
    function combien(phrase) { T.etape = 'p-combien'; question(p, a + b, phrase, function () { p.querySelector('.calcul').textContent = O.insec(a + ' + ' + b + ' = ' + (a + b)); O.dit(a + ' et ' + b + ', ' + (a + b) + ' !'); O.plusTard(fini, 1500); }, a, b); }
    if (id === 'p-boite') {
      var dans = a, bo = O.el('div', 'boite10'), tas = O.el('div', 'tas'); lots(10, function (k) { var c = O.el('i', k < a ? 'bleu' : ''); bo.appendChild(c); return ''; }); z.appendChild(bo); z.appendChild(tas);
      lots(b, function () { var o = O.bouton('jeton', null, function () {
        if (dans >= 10) { O.dit('La boîte est pleine. Ceux-là restent à côté.'); return; } bo.children[dans].className = 'orange'; dans++; o.remove(); O.bruit('pose');
        if (dans < 10) return O.dit(String(dans)); bo.classList.add('pleine'); O.bruit('tac'); tas.querySelectorAll('button').forEach(function (e) { e.disabled = true; }); combien('Dix ! La boîte est pleine. Dix, et encore ' + (a + b - 10) + '. Combien en tout ?');
      }); o.setAttribute('aria-label', 'Un jeton'); tas.appendChild(o); return ''; });
      O.dit('Remplis la boîte. Touche les jetons orange.');
    } else if (id === 'p-papillon') {
      var m = 0, o = O.bouton('ailes', null, function () { if (m >= a) return; m++; O.bruit('pose'); peindre(); if (m < a) return O.dit(String(m)); o.classList.add('vole'); o.disabled = true; O.bruit('tac'); combien('Les deux ailes sont pareilles. ' + a + ', et encore ' + a + '. Combien en tout ?'); });
      var peindre = function () { o.innerHTML = svg(300, 192, papillon(a, m)); }; peindre(); o.setAttribute('aria-label', 'Une tache sur l’aile'); z.appendChild(o); O.dit('Fais la même aile de l’autre côté. Touche le papillon.');
    } else choisirPanier(z, a, b, combien);
  }
  // a est le petit, b le grand ; l'enfant choisit d'où il part, puis il avance
  function choisirPanier(z, a, b, combien) {
    var premier = 0;
    function paniers(dit) { z.textContent = ''; T.etape = 'p-depart'; var l = O.el('div', 'paniers'); [a, b].forEach(function (n) { var o = O.bouton('panier', null, function () { O.bruit('pose'); partir(n, a + b - n); }); o.innerHTML = svg(130, 118, panier(65, 46, n)); o.dataset.n = n; o.setAttribute('aria-label', 'Partir de ' + n); l.appendChild(o); }); z.appendChild(l); O.dit(dit); }
    function partir(n, reste) {
      T.etape = 'p-avance'; z.textContent = ''; var k = n, l = O.el('div', 'paniers'), d = O.el('div', 'panier fixe'), tas = O.el('div', 'tas'); d.innerHTML = svg(130, 118, panier(65, 46, n)); l.appendChild(d); l.appendChild(tas); z.appendChild(l);
      function peindre() { d.innerHTML = svg(130, 118, panier(65, 46, k)); }
      lots(reste, function () { var o = O.bouton('jeton', null, function () { k++; o.remove(); O.bruit('pose'); peindre(); if (k < a + b) return O.dit(String(k)); arrive(); }); o.setAttribute('aria-label', 'Un jeton'); tas.appendChild(o); return ''; });
      function arrive() {
        if (n === b) return combien((premier ? 'Cette fois, ' : '') + a + (a > 1 ? ' petits pas' : ' petit pas') + (premier ? ' au lieu de ' + b : '') + ' ! Combien en tout ?');
        premier = 1; O.dit(k + ' ! Tu as fait ' + b + ' pas.'); O.plusTard(function () { paniers('Ça marche ! Et si tu pars de l’autre panier ?'); }, 2200);
      }
      O.dit(n + '. Maintenant, ajoute les jetons.');
    }
    paniers('De quel panier veux-tu partir ?');
  }
  function question(p, bon, phrase, juste, a, b) {
    var g = O.el('div', 'nombres'), faute = 0, l = [bon, bon + 1, bon - 1]; if (Math.random() < 0.5) l[2] = bon + 2; O.dit(phrase);
    O.melange(l).forEach(function (n) { var o = O.bouton('', String(n), function () { if (n !== bon) { o.disabled = true; o.classList.add('non'); if (!faute++) O.resultat(false); return O.dit(n > bon ? 'Un peu moins. Regarde encore.' : 'Un peu plus. Regarde encore.'); } g.querySelectorAll('button').forEach(function (e) { e.disabled = true; }); o.classList.add('oui'); O.bruit('pose'); if (!faute) O.resultat(true); try { if (window.Calcul) Calcul.dit(a, '+', b, !faute); } catch (e) { /* sans joueur */ } juste(); }); o.dataset.bon = n === bon ? 1 : 0; g.appendChild(o); }); p.appendChild(g);
  }

  /* ---------- 2. où le voit-on le plus vite ? ---------- */
  function comparer(id, a, b) {
    var p = scene('compare', 1, 2, 'p-compare'), g = O.el('div', 'deux'), n = a + b; p.appendChild(calcul(a, b, 1));
    O.melange([1, 0]).forEach(function (bon) { var o = O.bouton('image', null, function () { if (!bon) { o.classList.add('lent'); o.disabled = true; return O.dit('Ça marche, en comptant un par un jusqu’à ' + n + '. C’est long ! Et l’autre image ?'); } o.classList.add('sue'); O.bruit('pose'); g.querySelectorAll('button').forEach(function (e) { e.disabled = true; }); O.dit('Oui ! Là, on le voit tout de suite.'); O.petits[id] = 1; O.garder(); suite(p); }); o.innerHTML = bon ? vignette(id, id === 'p-panier' ? b : a, id === 'p-panier' ? a : b) : svg(200, 104, epars(a, b)); o.dataset.bon = bon; o.setAttribute('aria-label', bon ? 'Les jetons rangés' : 'Les jetons en désordre'); g.appendChild(o); });
    p.appendChild(g); O.dit('Il y a ' + n + ' jetons partout. Sur quelle image le vois-tu le plus vite ?');
    function suite(p) { var l = O.el('div', 'suites'), e = O.bouton('gros', 'Encore', function () { jouer(id); }), k = IDS.filter(function (y) { return !O.petits[y]; })[0], s = O.bouton('gros image', null, function () { if (k) jouer(k); else melanger(); }); s.innerHTML = k ? vignette(k) : '<span>' + IDS.map(function (y) { return vignette(y); }).join('') + '</span>'; s.setAttribute('aria-label', k ? 'Une autre image' : 'Tout mélangé'); l.appendChild(e); l.appendChild(s); p.appendChild(l); }
  }

  /* ---------- 3. à lui de choisir, et de montrer ce qu'il a vu ---------- */
  function melanger() {
    O.entete(false); history.replaceState(null, '', location.pathname + location.search + '#petits'); var l = O.melange(IDS).concat(O.melange(IDS).slice(0, 1)), i = 0;
    function tour() {
      if (i >= l.length) return bravo(); var id = l[i], n = tirer(id), a = n[0], b = n[1], p = scene('choisir', i, l.length, 'p-choix'), g = O.el('div', 'trois'); T.id = id; T.a = a; T.b = b; p.appendChild(calcul(a, b)); p.appendChild(g);
      O.melange(IDS).forEach(function (k) { var o = O.bouton('image', null, function () { if (k !== id) { o.disabled = true; o.classList.add('lent'); return O.dit(k === 'p-papillon' ? 'Les deux ailes doivent être pareilles. ' + a + ' et ' + b + ', est-ce pareil ?' : k === 'p-boite' ? 'La boîte ne sera pas pleine, ou presque vide. Regarde les nombres.' : 'Le chemin serait long. Regarde les nombres : il y a plus court.'); } O.bruit('pose'); montre(); }); o.innerHTML = vignette(k); o.dataset.bon = k === id ? 1 : 0; o.setAttribute('aria-label', 'Image ' + (IDS.indexOf(k) + 1)); g.appendChild(o); });
      O.dit(a + ' et ' + b + '. Quelle image va t’aider ?');
      function montre() {
        g.remove(); T.etape = 'p-pourquoi'; document.body.dataset.ecran = 'p-pourquoi'; var d = O.el('div', 'deux'), autre = O.melange(IDS.filter(function (k) { return k !== id; }))[0]; p.appendChild(d);
        O.melange([id, autre]).forEach(function (k) { var o = O.bouton('image', null, function () { if (k !== id) { o.disabled = true; o.classList.add('lent'); return O.dit(k === 'p-boite' ? 'Presque dix ? Ce n’est pas ici.' : k === 'p-papillon' ? 'Deux pareils ? ' + a + ' et ' + b + ', non.' : 'Un grand et un tout petit ? Pas ici.'); } O.bruit('pose'); O.dit(k === 'p-boite' ? 'Oui, ' + a + ', c’est presque dix !' : k === 'p-papillon' ? 'Oui, les deux sont pareils !' : 'Oui, un grand et un tout petit !'); d.querySelectorAll('button').forEach(function (e) { e.disabled = true; }); o.classList.add('sue'); O.plusTard(function () { i++; faire(id, a, b, i - 1, l.length, tour); }, 1500); }); o.innerHTML = vu(k, k === id ? a : 4, b); o.dataset.bon = k === id ? 1 : 0; o.setAttribute('aria-label', { 'p-boite': 'Presque dix', 'p-papillon': 'Deux pareils', 'p-panier': 'Un grand et un petit' }[k]); d.appendChild(o); });
        O.dit('Qu’as-tu vu dans ces nombres ?');
      }
    }
    function bravo() { var p = scene('compare', l.length, l.length, 'p-bravo'), d = O.el('div', 'fete'), s = O.el('div', 'suites'); d.innerHTML = svg(300, 192, papillon(6, 6), 'vole'); p.appendChild(d); s.appendChild(O.bouton('gros', 'Encore', melanger)); s.appendChild(O.bouton('gros clair', 'Mes images', accueil)); p.appendChild(s); O.bruit('tac'); O.dit('Bravo, tu as choisi tout seul ! Montre à quelqu’un comment tu fais 9 et 4.'); }
    tour();
  }
  return { accueil: accueil, jouer: jouer, vignette: vignette, etat: function () { return T; } };
};
