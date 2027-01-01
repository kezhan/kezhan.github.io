/* Six points pour tout écrire : l'accueil est lui-même un signe de braille, un chemin par point ; un point s'allume quand son chemin est fini.
 * Les pas viennent de lecons.js, le braille de points.js, les sons de voix.js. Ici : les écrans, le doigt, le clavier, et ce qu'on garde.
 * Gardé sur l'appareil : braille-v1 { faits: { chemin: 1 } } (joueurs.js en fait des points) ; braille-v1-journal { muet }. Ni le prénom ni le message ne sont gardés ;
 * le message voyage dans l'adresse (#m=⠎⠁…), après le dièse : il n'est envoyé à aucun serveur.
 * Sans la souris : 1 à 6, ou f d s j k l comme sur une machine à écrire le braille, lèvent les points ; les flèches vont d'un point à l'autre ; Entrée valide ; Échap revient. */
(function () {
  'use strict';
  var P = window.Points, L = window.Lecons, S = window.Son, J = window.Joueurs, CLE = 'braille-v1', JOURNAL = 'braille-v1-journal', $ = function (x) { return document.getElementById(x); }, T = function (t) { return window.Langues ? Langues.t(t) : t; };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var faits = {}, lu = lire(CLE).faits; L.CHEMINS.forEach(function (c) { if (lu && lu[c.id] === 1) faits[c.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and paper follow the age
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return typeof n === 'number' && isFinite(n) ? n : 6; }
  function insec(t) { return String(t).replace(/ ([?!:;»×=])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = insec(t); return e; }
  function bouton(c, t, f) { var b = el('button', { fort: 'c-bouton fort', doux: 'c-bouton second doux' }[c] || c, t); b.type = 'button'; b.addEventListener('click', f); return b; }
  function vider() { [].forEach.call(arguments, function (x) { x.textContent = ''; }); }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  function noter(juste) { try { if (J && J.resultat) J.resultat(juste); } catch (e) { /* sans joueur */ } }

  /* ---------- la voix et la bulle ---------- */
  var dernier = '';
  function parler(t) { dernier = t; S.dire(t); }
  function dit(t, plus, ton) { $('bulle').textContent = insec(t); $('bulle').className = ton || ''; parler(t + (plus ? ' ' + plus : '')); }
  $('redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('son').setAttribute('aria-pressed', S.muet); $('son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- un signe : à regarder, ou à poser ---------- */
  function mini(l, nom, combien) { var s = el('span', 'mini'), p, i; s.setAttribute('role', 'img'); s.setAttribute('aria-label', nom || P.enMots(l)); for (p = 1; p < 7; p++) { i = el('i', l.indexOf(p) >= 0 ? 'l' : ''); if (combien && p > combien) i.className = 'rien'; s.appendChild(i); } return s; }
  function avecLettre(c) { var b = el('span', 'signe'); if (c === '?') { b.classList.add('mystere'); b.appendChild(el('span', 'mini', '?')); return b; } b.appendChild(mini(P.points(c), P.nom(c) + ' : ' + P.enMots(P.points(c)))); var t = el('b', '', c); t.setAttribute('aria-hidden', 'true'); b.appendChild(t); return b; }
  function rangee(t) { var r = el('div', 'rangee'); r.style.setProperty('--n', t.length); t.split('').forEach(function (c) { r.appendChild(avecLettre(c)); }); return r; }
  // un mot ne se coupe pas en bout de ligne ; faire(lettre, son rang) rend son signe
  function parMots(t, faire) { var m = el('div', 'mot'), i = 0; m.style.setProperty('--n', Math.max(4, Math.max.apply(null, t.split(' ').map(function (x) { return x.length; })))); t.split(' ').forEach(function (x) { var g = el('span', 'ensemble'); x.split('').forEach(function (c) { g.appendChild(faire(c, i++)); }); i++; m.appendChild(g); }); return m; }
  function mot(t) { return parMots(t, function (c, i) { return mini(P.points(c), 'signe ' + (i + 1) + ' : ' + P.enMots(P.points(c))); }); }
  // la cellule à poser. change(liste des points levés, le point touché, au clavier ?)
  function cellule(leves, change, nom) {
    var c = el('div', 'cellule'), l = leves.slice(); c.setAttribute('role', 'group'); c.setAttribute('aria-label', nom || 'Six points à lever');
    [1, 2, 3, 4, 5, 6].forEach(function (p) {
      var b = bouton('point', null, function (e) { c.basculer(p, e.detail === 0); }); b.dataset.p = p; b.setAttribute('aria-label', 'Point ' + p); b.appendChild(el('span', '', String(p))); c.appendChild(b);
    });
    function montrer() { [].forEach.call(c.children, function (b) { var o = l.indexOf(+b.dataset.p) >= 0; b.classList.toggle('leve', o); b.setAttribute('aria-pressed', o); }); }
    c.basculer = function (p, clavier) { if (c.fige) return; var i = l.indexOf(p), o = i < 0; if (o) l.push(p); else l.splice(i, 1); l.sort(); montrer(); S.point(p, o); change(l.slice(), p, clavier, o); };
    c.fige = false; montrer(); fleches(c); return c;
  }
  function fleches(c) { c.addEventListener('keydown', function (e) { var b = e.target.closest('[data-p]'), p = b && +b.dataset.p, q = { ArrowUp: p % 3 === 1 ? 0 : p - 1, ArrowDown: p % 3 === 0 ? 0 : p + 1, ArrowLeft: p - 3, ArrowRight: p + 3 }[e.key]; if (!p || q === undefined) return; e.preventDefault(); b = c.querySelector('[data-p="' + q + '"]'); if (b) b.focus(); }); }

  /* ---------- les images de l'histoire : de vrais signes, aucun signe des mains ---------- */
  function svg(d, t) { return '<svg viewBox="0 0 240 130" role="img" aria-label="' + t + '">' + d + '</svg>'; }
  function pts(l, x, y, e, r, haut) { var s = '', p, n = haut || 3; for (p = 1; p <= 2 * n; p++) s += '<circle cx="' + (x + (p > n ? e : 0)) + '" cy="' + (y + ((p - 1) % n) * e) + '" r="' + (l.indexOf(p) >= 0 ? r : r * 0.4) + '" fill="' + (l.indexOf(p) >= 0 ? '#2f4aa8' : '#c9bd9f') + '"/>'; return s; }
  function ecrit(t, x, y, e, r) { return t.split('').map(function (c, i) { return pts(P.points(c), x + i * e * 2.6, y, e, r); }).join(''); }
  function feuille(x, y, l, h, c) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="9" fill="' + (c || '#fdf6e3') + '"/>'; }
  function texte(x, y, t, k, c) { return '<text x="' + x + '" y="' + y + '" text-anchor="middle" font-size="' + (k || 15) + '" font-weight="800" fill="' + (c || '#fff6dc') + '">' + t + '</text>'; }
  var DOIGT = '<path d="M-17 74V4a17 17 0 0 1 34 0v70Z" fill="#d99a6c"/><path d="M-10 2a10 11 0 0 1 20 0v7a10 8 0 0 1-20 0Z" fill="#f3cfae"/>';
  var IMAGES = {
    age: function () { return svg('<path d="M20 78H220" stroke="#8fa0dc" stroke-width="5" stroke-linecap="round"/>' + [[40, '1809', 'naissance'], [136, '1824', '?'], [198, '1829', 'le livre']].map(function (q, i) { return '<circle cx="' + q[0] + '" cy="78" r="' + (i === 1 ? 13 : 9) + '" fill="' + (i === 1 ? '#ffc94d' : '#fdf6e3') + '"/>' + texte(q[0], 54, q[1], 19) + texte(q[0], 113, q[2], i === 1 ? 22 : 14, '#cfd8fa'); }).join(''), 'Une ligne du temps : naissance en 1809, les six points en 1824, le livre en 1829'); },
    barbier: function () { return svg(feuille(70, 4, 100, 122) + pts([1, 2, 3, 7, 8, 9, 10, 11], 106, 20, 18, 6, 6), 'Un signe haut de six rangées, avec deux colonnes de points'); },
    doigt: function () { return svg(feuille(14, 4, 96, 122) + pts([1, 2, 3, 4, 5, 7, 8, 9, 11, 12], 50, 18, 19, 6.5, 6) + '<g transform="translate(96 60)" opacity=".92">' + DOIGT + '</g>' + feuille(130, 4, 96, 122) + pts([1, 2, 4, 5, 6], 163, 18, 19, 6.5) + '<g transform="translate(212 60)" opacity=".92">' + DOIGT + '</g>', 'À gauche un signe de douze points, bien plus haut qu’un bout de doigt ; à droite un signe de six points, juste à sa taille'); },
    nuit: function () { return svg('<circle cx="190" cy="34" r="20" fill="#ffe9a8"/><circle cx="198" cy="28" r="18" fill="#26346c"/><path d="M14 120 62 52l48 68ZM112 120l34-48 34 48Z" fill="#5a6bb5"/><path d="M50 120l12-34 12 34ZM138 120l8-24 8 24Z" fill="#1b2550"/>' + texte(126, 48, '?', 44, '#ffc94d'), 'Un camp la nuit, et un point d’interrogation'); },
    livre: function () { return svg('<path d="M120 24C96 8 50 8 20 18v92c30-10 76-10 100 6 24-16 70-16 100-6V18c-30-10-76-10-100 6Z" fill="#fdf6e3"/><path d="M120 24v92" stroke="#cbbf9f" stroke-width="3"/>' + texte(68, 82, 'A', 56, '#cbbf9f') + texte(66, 80, 'A', 56, '#fffdf6') + ecrit(T('lire'), 134, 48, 10, 4), 'Un livre ouvert : à gauche une grosse lettre en relief, à droite un mot en braille'); },
    boite: function () { return svg('<path d="M16 34l14-16h128l-14 16Z" fill="#dfe7fb"/><path d="M144 34l14-16v76l-14 18Z" fill="#a9b8ea"/>' + feuille(16, 34, 128, 78, '#fff') + '<rect x="16" y="50" width="128" height="8" fill="#e2675a"/>' + ecrit(T('sirop'), 28, 74, 9, 3.6) + feuille(176, 12, 52, 108, '#b9c2d6') + [3, 2, 1].map(function (n, i) { return '<circle cx="202" cy="' + (32 + i * 34) + '" r="13" fill="#fdf6e3"/>' + texte(202, 38 + i * 34, n, 17, '#1d2440'); }).join(''), 'Une boîte avec des points en relief, et des boutons d’ascenseur'); },
    mains: function () { return svg('<path d="M20 20h92a12 12 0 0 1 12 12v36a12 12 0 0 1-12 12H56L36 98V80H20A12 12 0 0 1 8 68V32A12 12 0 0 1 20 20Z" fill="#ffc94d"/><path d="M130 44h90a12 12 0 0 1 12 12v34a12 12 0 0 1-12 12h-14v18l-20-18h-56a12 12 0 0 1-12-12V56a12 12 0 0 1 12-12Z" fill="#7fd0c0"/>' + texte(66, 64, 'une langue', 18, '#1d2440') + texte(175, 80, 'une langue', 18, '#1d2440'), 'Deux bulles qui se répondent, chacune dit : une langue'); }
  };
  function vue(v) {
    var z = $('vue'), d; vider(z); z.className = v ? 'v-' + v[0] : ''; if (!v) return;
    if (v[0] === 'r') z.appendChild(rangee(typeof v[1] === 'number' ? P.RANGS[v[1]] : v[1])); else if (v[0] === 'v') { z.appendChild(rangee(v[1])); z.appendChild(rangee(v[2])); } else if (v[0] === 'm') z.appendChild(mot(v[1])); else { d = el('div', 'image'); d.innerHTML = IMAGES[v[1]](); z.appendChild(d); }
  }

  /* ---------- l'accueil : un signe, six chemins ---------- */
  var ICONES = { poser: '<circle cx="8" cy="7" r="3.200" fill="currentColor"/><circle cx="16" cy="7" r="3.200"/><circle cx="8" cy="17" r="3.200"/><circle cx="16" cy="17" r="3.200" fill="currentColor"/>', regle: '<path d="M10 14.500a4.500 4.500 0 1 1 3-1.500l7 7M17 17l2.500-2.500"/>', ecrire: '<path d="M4 20l1-4.500L16.500 4l3.500 3.500L8.500 19Z"/>', lire: '<path d="M9 21v-6L6.500 12a1.600 1.600 0 0 1 2.500-2l1 1V4.500a1.500 1.500 0 0 1 3 0V10l4.500 1a2 2 0 0 1 1.500 2l-1 8"/>', histoire: '<path d="M12 6C9 4 5 4 3 5v13c2-1 6-1 9 1 3-2 7-2 9-1V5c-2-1-6-1-9 1v13"/>', vrai: '<path d="M3 11h18v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2ZM5 11a3 4 0 0 1 6 0M13 11a3 4 0 0 1 6 0"/>' };
  function prochain() { return L.CHEMINS.filter(function (c) { return !faits[c.id]; })[0] || null; }
  function plaque() {
    var z = $('plaque'), ici = prochain(); vider(z);
    L.CHEMINS.forEach(function (c, i) {
      var b = bouton('chemin' + (faits[c.id] ? ' fait' : '') + (c === ici ? ' ici' : ''), null, function () { ouvrir(c.id); }), d = el('span', 'dome'); d.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true">' + ICONES[c.id] + '</svg>'; b.appendChild(d); b.appendChild(el('b', '', c.nom));
      b.dataset.va = c.id; b.setAttribute('aria-label', 'Point ' + (i + 1) + ', ' + c.nom + '. ' + c.dit + (faits[c.id] ? ' Déjà fait.' : '')); z.appendChild(b);
    });
  }
  function ecran(nom) { S.taire(); document.body.dataset.ecran = nom; var a = nom === 'accueil'; $('accueil').hidden = !a; $('pas').hidden = a; $('maison').hidden = a; $('retour').hidden = !a; $('avance').hidden = nom !== 'pas'; vider($('table'), $('bas')); $('table').className = ''; vue(null); scrollTo(0, 0); }
  function accueil(muet) {
    chemin = null; pas = null; ecran('accueil'); if (location.hash) history.replaceState(null, '', location.pathname + location.search); plaque(); var n = Object.keys(faits).length, c = prochain();
    var t = !c ? 'Tes six points sont levés. C’est la lettre é !' : n ? 'Le point qui brille t’attend : ' + c.nom + '.' : 'On lit avec les yeux. On lit aussi avec les doigts. Touche le point qui brille.';
    $('mot').textContent = insec(t); dernier = 'Six points pour tout écrire. ' + t; if (!muet) S.dire(dernier);
  }
  $('maison').onclick = function () { S.bruit('pas'); accueil(); };

  /* ---------- un chemin, pas à pas ---------- */
  var chemin = null, liste = [], k = 0, pas = null, faute = false, fini = false, cell = null, leves = [], trouves = [], sousPas = 0;
  function ouvrir(id, a) { document.body.setAttribute('data-age', niveau() <= 5 ? 4 : 7); chemin = L.un(id); liste = L.pas(id, niveau()); k = 0; if (a) liste.forEach(function (x, i) { if (x.t === a) k = i; }); S.bruit('pas'); montrer(); }
  function avancer() { var z = $('avance'); vider(z); liste.forEach(function (x, i) { z.appendChild(el('i', i < k ? 'fait' : i === k ? 'ici' : '')); }); z.setAttribute('aria-label', chemin.nom + ' : pas ' + (k + 1) + ' sur ' + liste.length); }
  function montrer() { pas = liste[k]; faute = fini = false; cell = null; leves = []; ecran('pas'); avancer(); vue(pas.vue); $('table').className = 't-' + pas.t; PAS[pas.t](pas); $('bulle').focus({ preventScroll: true }); }
  function suite() { S.bruit('pas'); if (k + 1 < liste.length) { k++; montrer(); } else fin(); }
  function bas() { vider($('bas')); [].forEach.call(arguments, function (b) { if (b) $('bas').appendChild(b); }); }
  function reussi(t, plus) { fini = true; if (cell) cell.fige = true; S.bruit('juste'); dit(t, plus, 'oui'); bas(bouton('fort', 'Suite', suite)); }
  function rate(t) { if (!faute) { faute = true; noter(false); } S.bruit('non'); dit(t, '', 'non'); }
  function fin() {
    var c = chemin, neuf = !faits[c.id], tout, n; faits[c.id] = 1; if (neuf) garder(CLE, { faits: faits }); pas = null; cell = null; n = prochain(); tout = !n; ecran('fin'); S.bruit('fini');
    var m = el('div', 'grande'), l = []; L.CHEMINS.forEach(function (x, i) { if (faits[x.id]) l.push(i + 1); }); m.appendChild(mini(l, 'Tes points allumés : ' + P.enMots(l))); $('table').appendChild(m); $('table').className = 't-fin';
    var a = el('a', 'lien', c.suite[1]); a.href = c.suite[0]; $('table').appendChild(a);
    bas(n ? bouton('fort', n.nom, function () { ouvrir(n.id); }) : bouton('fort', 'Revoir les six points', function () { accueil(); }));
    dit(c.retenir, tout ? 'Tes six points sont levés. C’est la lettre é !' : 'Le point suivant : ' + n.nom + '.', 'oui'); if (tout) $('bulle').textContent = insec(c.retenir + ' Tes six points sont levés : c’est la lettre é !'); $('bulle').focus({ preventScroll: true });
  }
  // les points de trop, les points qui manquent : dit sans donner la réponse
  function ecart(but) { var plus = leves.filter(function (p) { return but.indexOf(p) < 0; }).length, moins = but.filter(function (p) { return leves.indexOf(p) < 0; }).length; function n(x) { return x === 1 ? 'un point' : x + ' points'; } return (plus && moins ? 'Il y a ' + n(plus) + ' de trop, et il manque ' + n(moins) : plus ? 'Il y a ' + n(plus) + ' de trop' : 'Il manque ' + n(moins)) + '.'; }
  function choix(rep, f) {
    var z = el('div', 'choix'); if (rep.every(function (r) { return r[0].length < 9; })) z.classList.add('court');
    rep.forEach(function (r) { var b = bouton('rep', r[0], function () { if (fini || b.classList.contains('faux')) return; f(r, b); }); b.dataset.r = r[0]; z.appendChild(b); }); return z;
  }
  function enumere(rep) { return rep.map(function (r) { return r[0]; }).join(' ; ') + ' ?'; }

  var PAS = {
    libre: function (x) {
      trouves = []; var c = el('p', 'trouves'); c.setAttribute('aria-hidden', 'true');
      cell = cellule([], function (l, p, clavier) {
        leves = l; if (fini) return; var q = P.lettre(l); if (!l.length) q = null; var neuf = q && q.length === 1 && P.rang(q) && trouves.indexOf(q) < 0; if (neuf) { trouves.push(q); c.appendChild(el('b', '', q)); }
        if (trouves.length === x.combien) return reussi('C’est ' + P.nom(q) + '. ' + x.oui); var debut = clavier ? 'Point ' + p + (l.indexOf(p) >= 0 ? ' levé. ' : ' baissé. ') : '';
        dit(debut + (!l.length ? 'Plus aucun point : un espace.' : q && P.rang(q) ? 'C’est ' + P.nom(q) + '.' + (neuf ? '' : ' Tu l’as déjà.') : 'Ce signe n’est pas une lettre. Change un point.'));
      });
      $('table').appendChild(cell); $('table').appendChild(c); dit(x.dit);
    },
    pose: function (x) {
      var m = null, z = $('table'); if (x.oeufs) z.classList.add('oeufs');
      function modele(o) { if (m) m.remove(); m = null; if (o) { m = el('div', 'modele'); m.appendChild(mini(P.points(x.c), 'Le modèle : ' + P.enMots(P.points(x.c)))); if (!x.oeufs || x.modele) m.appendChild(el('b', '', x.c)); z.insertBefore(m, cell); } }
      cell = cellule([], function (l, p, clavier, o) { leves = l; if (x.modele === 2) modele(false); if (clavier) S.dire('Point ' + p + (o ? ' levé' : ' baissé')); }); z.appendChild(cell); modele(x.modele);
      var indice = bouton('doux', x.modele === 2 ? 'Revoir' : 'Un indice', function () { if (x.modele === 2) modele(true); dit(x.aide, '', 'aide'); });
      bas(x.modele === 1 ? null : indice, bouton('fort', 'C’est prêt', function () {
        if (P.cle(leves) === P.cle(x.but)) { if (!faute) noter(true); modele(false); if (x.retourne) cell.classList.add('retourne'); return reussi(x.oui); }
        if (!leves.length) return dit('Touche d’abord les points à lever.', '', 'aide'); rate(ecart(x.but) + (faute && x.aide ? ' ' + x.aide : ''));
      }));
      dit(x.dit, x.modele ? 'Ce sont ' + P.enMots(x.but) + '.' : '');
    },
    choix: function (x) {
      var rep = melange(x.rep);
      $('table').appendChild(choix(rep, function (r, b) {
        if (x.pari) { b.classList.add('juste'); return reussi(x.oui); }
        if (r === x.rep[0]) { b.classList.add('juste'); if (!faute) noter(true); if (x.vue && x.vue[0] === 'm') { vue(null); $('vue').className = 'v-r'; $('vue').appendChild(rangee(x.vue[1])); } return reussi(x.oui); }
        b.classList.add('faux'); b.setAttribute('aria-disabled', 'true'); rate(r[1]);
      })); dit(x.dit, enumere(rep));
    },
    double: function (x) {
      sousPas = 0; var z = el('div', 'dessins'), n = el('p', 'compte'); $('table').appendChild(n); $('table').appendChild(z);
      function ajouter() {
        sousPas++; var t = Math.pow(2, sousPas), i, p, l; vider(z); z.dataset.k = sousPas; z.setAttribute('role', 'img'); z.setAttribute('aria-label', t + ' dessins'); for (i = 0; i < t; i++) { l = []; for (p = 0; p < sousPas; p++) if (i >> p & 1) l.push(p + 1); z.appendChild(mini(l, '', sousPas)); }
        [].forEach.call(z.children, function (s) { s.removeAttribute('role'); s.removeAttribute('aria-label'); }); n.textContent = t; if (sousPas === 6) return reussi(x.oui); S.point(sousPas, true);
        dit(sousPas === 1 ? 'Un point : levé, ou non. Cela fait 2 dessins.' : sousPas + ' points : ' + t + ' dessins. ' + (sousPas === 2 ? 'Les 2 d’avant, sans le nouveau point, puis avec.' : 'Encore le double.')); b.textContent = insec('Ajoute le point ' + (sousPas + 1));
      }
      var b = bouton('fort', 'Commence avec un point', ajouter); bas(b); dit(x.dit);
    },
    table: function (x) {
      var g = el('div', 'grille r' + x.rangs), vus = {}, i; g.setAttribute('role', 'group'); g.setAttribute('aria-label', 'Les lettres, rangée par rangée');
      P.RANGS.slice(0, x.rangs).forEach(function (r, j) { r.split('').forEach(function (c) { var b = bouton('case rang' + j, null, function () { vus[c] = 1; [].forEach.call(g.querySelectorAll('.vu'), function (y) { y.classList.remove('vu'); }); [].forEach.call(g.children, function (y) { if (y.dataset.base === P.rang(c).base) y.classList.add('vu'); }); if (!fini && Object.keys(vus).length === 3) { reussi(P.ruse(c) + ' ' + x.oui); } else dit(P.ruse(c), '', fini ? 'oui' : ''); }), s = avecLettre(c); b.dataset.base = P.rang(c).base; b.dataset.c = c; b.setAttribute('aria-label', P.nom(c)); b.appendChild(s); g.appendChild(b); }); });
      $('table').appendChild(g); dit(x.dit);
    },
    doigt: function (x) {
      var but = P.points(x.c), z = el('div', 'cellule cachee'), ou = 0; z.setAttribute('role', 'group'); z.setAttribute('aria-label', 'Six places à sentir');
      function sentir(p, clavier) { if (p === ou && !clavier) return; ou = p; var b = z.children[p - 1], o = but.indexOf(p) >= 0; S.point(p, o); b.classList.remove('senti'); void b.offsetWidth; b.classList.add('senti'); if (o) b.classList.add('leve'); if (clavier) S.dire('Point ' + p + (o ? ' : levé' : ' : lisse')); setTimeout(function () { b.classList.remove('senti'); if (!fini) b.classList.remove('leve'); }, 700); }
      [1, 2, 3, 4, 5, 6].forEach(function (p) { var b = bouton('point', null, function (e) { if (e.detail === 0) sentir(p, true); }); b.dataset.p = p; b.setAttribute('aria-label', 'Sentir la place ' + p); b.appendChild(el('span', '', '')); z.appendChild(b); });
      function glisse(e) { var b = document.elementFromPoint(e.clientX, e.clientY); b = b && b.closest('.cachee [data-p]'); if (b) sentir(+b.dataset.p); else ou = 0; }
      z.addEventListener('pointerdown', function (e) { ou = 0; if (e.target.releasePointerCapture && e.pointerId !== undefined) try { e.target.releasePointerCapture(e.pointerId); } catch (x) { /* pas de capture */ } glisse(e); }); z.addEventListener('pointermove', glisse); z.addEventListener('pointerleave', function () { ou = 0; }); fleches(z); z.sentir = sentir; cell = z; cell.basculer = function (p) { sentir(p, true); };
      var rep = melange(x.rep.map(function (c) { return [c, 'Pas tout à fait. Sens encore, de haut en bas.']; })); $('table').appendChild(z);
      $('table').appendChild(choix(rep, function (r, b) { if (r[0] === x.c) { b.classList.add('juste'); if (!faute) noter(true); fini = true; but.forEach(function (p) { z.children[p - 1].classList.add('leve'); }); return reussi(x.oui); } b.classList.add('faux'); b.setAttribute('aria-disabled', 'true'); rate(r[1]); }));
      dit(x.dit, rep.map(function (r) { return P.nom(r[0]); }).join(', ') + ' ?');
    },
    nom: function (x) {
      var f = saisie('Ton prénom', 12, 'C’est parti', function (t) { if (!/[^ ’-]/.test(t)) return dit('Écris au moins une lettre.', '', 'aide'); epeler(t); }); try { var j = J && J.actif && J.actif(); if (j && j.nom) f.value = P.propre(j.nom, 12); } catch (e) { /* sans joueur */ } dit(x.dit);
      function epeler(t) {
        var i = 0, m = el('div', 'mot nom'), petit = niveau() <= 5; m.style.setProperty('--n', Math.max(4, t.length)); $('bulle').focus({ preventScroll: true });
        function peindre(tout) { vider(m); t.split('').forEach(function (c, q) { var s = avecLettre(q < i || tout || !P.rang(c) ? c : '?'); if (q >= i && !tout && P.rang(c)) { s.querySelector('.mini').textContent = ''; s.appendChild(el('b', '', c)); s.classList.toggle('la', q === i); } m.appendChild(s); }); vider($('vue')); $('vue').className = 'v-nom'; $('vue').appendChild(m); }
        function termine() { i = t.length; peindre(true); vider($('table')); $('table').className = 't-gravure'; var g = el('div', 'gravure'); g.appendChild(mot(t)); $('table').appendChild(g); vider($('vue')); $('vue').className = ''; cell = null; reussi('« ' + t + ' » : ' + x.oui.charAt(0).toLowerCase() + x.oui.slice(1), niveau() >= 8 ? 'Avant une majuscule, on ajoute un signe : les points 4 et 6.' : ''); }
        function une() {
          while (i < t.length && !P.rang(t.charAt(i))) i++; if (i >= t.length) return termine(); var c = t.charAt(i), but = P.points(c); $('table').className = 't-pose'; vider($('table')); leves = []; faute = false; peindre();
          cell = cellule([], function (l, p, clavier, o) { leves = l; if (clavier) S.dire('Point ' + p + (o ? ' levé' : ' baissé')); }, 'La lettre ' + P.nom(c)); var md = null; function modele() { if (md) return; md = el('div', 'modele'); md.appendChild(mini(but, 'Le modèle : ' + P.enMots(but))); md.appendChild(el('b', '', c)); $('table').insertBefore(md, cell); } $('table').appendChild(cell); if (petit) modele();
          bas(petit ? null : bouton('doux', 'Un indice', function () { modele(); dit(P.ruse(c), '', 'aide'); }), i > 1 ? bouton('doux', 'Finis pour moi', termine) : null, bouton('fort', 'C’est prêt', function () { if (P.cle(leves) === P.cle(but)) { if (!faute) noter(true); S.bruit('juste'); i++; return une(); } if (!leves.length) return dit('Touche d’abord les points à lever.', '', 'aide'); rate(ecart(but) + ' ' + (petit ? '' : P.ruse(c))); }));
          dit((i ? 'Maintenant ' : 'On commence par ') + P.nom(c) + '.', petit ? 'Ce sont ' + P.enMots(but) + '.' : '');
        }
        une();
      }
    },
    message: function (x) {
      var f = saisie('Ton message', 24, 'En points !', ecrire), z = el('div', 'prets'); L.TOUTS_PRETS.forEach(function (t) { z.appendChild(bouton('doux', t, function () { f.value = t; ecrire(t); })); }); $('table').appendChild(z); dit(x.dit, 'Écris-le, ou choisis : ' + L.TOUTS_PRETS.join(', ') + '.');
      function ecrire(t) {
        if (!/[^ ’-]/.test(t)) return dit('Écris au moins une lettre.', '', 'aide'); vider($('table')); $('table').className = 't-gravure'; var g = el('div', 'gravure'), u = location.href.split('#')[0] + '#m=' + P.unicode(t); g.appendChild(mot(t)); $('table').appendChild(g); fini = true; S.bruit('juste');
        var r = el('div', 'prets'); r.appendChild(bouton('doux', 'Passer l’écran', function () { deviner(t, true); })); r.appendChild(bouton('doux', 'Envoyer le lien', function () { envoyer(u, r); })); $('table').appendChild(r); bas(bouton('fort', 'Suite', suite)); dit(x.oui, '', 'oui'); $('bulle').focus({ preventScroll: true });
      }
    },
    vrai: function (x) {
      var z = el('div', 'essais'); x.essais.forEach(function (e, i) { var d = el('details'), s = el('summary', '', e[0]), o = el('ol'); d.appendChild(s); d.appendChild(el('p', 'garde', e[1])); e[2].forEach(function (g) { o.appendChild(el('li', '', g)); }); d.appendChild(o); d.appendChild(bouton('clair', 'Je l’ai fait !', function () { reussi(x.oui); })); d.addEventListener('toggle', function () { if (!d.open) return; [].forEach.call(z.children, function (y) { if (y !== d) y.open = false; }); parler(e[0] + '. ' + e[1] + ' ' + e[2].join(' ')); d.scrollIntoView({ block: 'nearest' }); }); z.appendChild(d); });
      $('table').appendChild(z); bas(bouton('doux', 'Plus tard', suite)); dit(x.dit, x.essais.map(function (e) { return e[0]; }).join(', ') + '.');
    }
  };
  function saisie(nom, max, ok, f) { var z = el('form', 'saisie'), i = el('input'); i.type = 'text'; i.maxLength = max; i.setAttribute('aria-label', nom); i.placeholder = nom; i.autocomplete = 'off'; i.autocapitalize = 'none'; i.spellcheck = false; i.enterKeyHint = 'done'; z.appendChild(i); function va() { var t = P.propre(i.value, max); i.value = t; i.blur(); f(t); } z.addEventListener('submit', function (e) { e.preventDefault(); va(); }); $('table').appendChild(z); bas(bouton('fort', ok, va)); return i; }
  function envoyer(u, z) {
    function colle() { var i = z.querySelector('input') || el('input', 'adresse'); i.type = 'text'; i.readOnly = true; i.value = u; i.setAttribute('aria-label', 'Le lien à copier'); z.appendChild(i); i.focus(); i.select(); dit('Voici le lien. Copie-le.'); }
    function copie() { try { navigator.clipboard.writeText(u).then(function () { dit('Le lien est copié. Il ne reste qu’à le coller dans un message.', '', 'oui'); }, colle); } catch (e) { colle(); } }
    if (navigator.share) navigator.share({ title: T('Un message en braille'), url: u }).catch(function (e) { if (!e || e.name !== 'AbortError') copie(); }); else copie();
  }

  /* ---------- deviner le message de quelqu'un : par le lien, ou l'écran que l'on passe ---------- */
  var secret = '';
  function deviner(t, retour) {
    var vus = {}; secret = t; pas = { t: 'devine' }; fini = false; cell = null; ecran('devine'); $('table').className = 't-devine'; var g = el('div', 'gravure');
    g.appendChild(parMots(t, function (c, i) { var b = bouton('touche', null, function () { vus[i] = (vus[i] || 0) + 1; if (vus[i] > 1) { b.classList.add('su'); b.dataset.c = c; } dit(vus[i] > 1 ? P.ruse(c) : 'Ici, ' + P.enMots(P.points(c)) + '. Touche encore pour savoir.', '', 'aide'); }); b.setAttribute('aria-label', 'Signe ' + (i + 1) + ' : ' + P.enMots(P.points(c))); b.appendChild(mini(P.points(c))); return b; })); $('table').appendChild(g);
    function repondre(r) { if (r === t) { noter(true); fini = true; S.bruit('fini'); dit('« ' + t + ' » : tu as lu le message !', '', 'oui'); return bas(retour ? bouton('fort', 'Rendre l’écran', suite) : bouton('fort', 'Répondre', function () { ouvrir('ecrire', 'message'); })); } var n = r.split('').filter(function (c, i) { return c === t.charAt(i) && c !== ' '; }).length; S.bruit('non'); dit(!r ? 'Écris ce que tu lis.' : n ? 'Déjà ' + n + (n > 1 ? ' lettres bien placées.' : ' lettre bien placée.') + ' Continue !' : 'Pas encore. Touche un signe pour l’entendre.', '', 'non'); }
    saisie('Ta réponse', 24, 'Je réponds', repondre); var d = el('details', 'alphabet'); d.appendChild(el('summary', '', 'Voir l’alphabet')); P.RANGS.forEach(function (r) { d.appendChild(rangee(r)); }); $('table').appendChild(d);
    dit('Un message en points ! Que dit-il ?', 'Touche un signe pour l’entendre.'); $('bulle').focus({ preventScroll: true });
  }

  /* ---------- le clavier ---------- */
  var TOUCHES = { KeyF: 1, KeyD: 2, KeyS: 3, KeyJ: 4, KeyK: 5, KeyL: 6 };
  document.addEventListener('keydown', function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey || /^(INPUT|TEXTAREA)$/.test(e.target.tagName)) return; if (e.key === 'Escape' && document.body.dataset.ecran !== 'accueil') { e.preventDefault(); return accueil(); }
    var p = TOUCHES[e.code] || +(/^(?:Digit|Numpad)([1-6])$/.exec(e.code) || [])[1] || 0; if (p && document.body.dataset.ecran === 'accueil') { e.preventDefault(); return $('plaque').children[p - 1].focus(); } if (p && cell && !e.repeat) { e.preventDefault(); return cell.basculer(p, true); }
    if (e.key === 'Enter' && !e.target.closest('button, a, summary')) { var b = $('bas').querySelector('.fort'); if (b && !$('pas').hidden) { e.preventDefault(); b.click(); } }
  });
  function adresse() { var h; try { h = decodeURIComponent(location.hash.slice(1)); } catch (e) { h = ''; } var m = /^m=(.+)$/.exec(h), t = m && P.lire(m[1].slice(0, 40)).slice(0, 24); if (t && /[^ ’-]/.test(t)) { chemin = L.un('ecrire'); liste = []; k = 0; deviner(t, false); } else if (L.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', adresse);
  window.Braille = { ouvrir: ouvrir, accueil: accueil, etat: function () { return { ecran: document.body.dataset.ecran, chemin: chemin && chemin.id, k: k, n: liste.length, pas: pas, fini: fini, leves: leves.slice(), faits: faits, secret: secret, dernier: dernier }; } };
  adresse();
})();
