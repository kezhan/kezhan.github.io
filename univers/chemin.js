/* L'univers, une étoile à la fois. On entre par la question du jour ; une étoile est au centre, cinq à sept voisines autour, toujours aux mêmes places :
 * en haut d'où ça vient, à droite à quoi ça sert, en bas ce qu'on peut essayer, à gauche ce qui lui ressemble. On touche, elle vient au centre, et le fil dit pourquoi.
 * Le réseau est celui de reseau.js, le même que dans le ciel (ciel.html). Les phrases sont dans fils.js et dans les fichiers des jeux : ici, seulement la façon de les montrer.
 * Adresses : #h:septembre une étoile ; #familles, #famille-4 ; #chercher ; #relier ; #chemin ; rien : la question du jour. */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, page = $('#page'), J = window.Joueurs || {}, G = window.GEANTS, L = window.LiensJeux, FI = window.FILS || { fils: [], cartes: {}, questions: [] };
  var PHILO = window.Questions && window.Dessins, SA = window.SAVOIRS ? window.SAVOIRS.lire({ noms: L.noms, histoires: window.Petites, defis: window.DEFIS, experiences: window.Experiences, notes: window.RecettesNotes, philo: window.Questions, regards: window.Donnees, recits: window.Recits, musiques: window.GrandesMusiques, oeuvres: window.GrandesOeuvres, scene: window.ToileScene, decouvertes: window.ToileDecouvertes, objets: window.OBJETS, toileObjets: window.ObjetsToile, liensObjets: window.OBJETS_LIENS }) : null;
  var X = window.reseau(L, window.Notions, CARTES, window.EVOLUTIONS, G, { savoirs: SA, fils: FI, raisons: window.RAISONS }), T = X.etoiles, ON = window.CONNUES ? window.CONNUES(X).on : {}, dire = window.VOIX.dire, CALME = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var niveau = null; try { niveau = J.difficulte ? J.difficulte('jeu-origines') : null; } catch (e) { /* sans joueur */ } var petit = !(niveau >= 8);
  var TEINTES = ['#ffb347', '#ff7f9f', '#c79bff', '#ff8f5a', '#5fe0a0', '#5fc8ff', '#e8c07a', '#93adff', '#ff9fe0', '#a8e05f'];
  var FORMES = [['idee', 'Une idée', 'Des idées'], ['essai', 'Un essai à faire en vrai', 'Des essais à faire en vrai'], ['histoire', 'Une histoire', 'Des histoires'], ['gens', 'Une personne', 'Des personnes'], ['jeu', 'Un jeu', 'Des jeux']];
  var COTES = { vient: 'D’où ça vient', sert: 'À quoi ça sert', essai: 'À essayer', pareil: 'Ça ressemble à' };
  var OUVRIR = { jeu: 'Jouer', savoir: 'Voir l’idée en dessins', carte: 'Voir la carte', gens: 'Voir sa carte', histoire: 'Vivre l’histoire', defi: 'Faire le défi', experience: 'Faire l’expérience', note: 'Fabriquer la note', question: 'Y réfléchir', regard: 'Regarder ainsi', recit: 'Entrer dans l’histoire', musique: 'Entrer dans la musique', oeuvre: 'Entrer dans l’œuvre', scene: 'Entrer en scène', decouverte: 'Refaire la découverte', objet: 'Essayer en 3D' };
  function insec(t) { return String(t).replace(/'/g, '’').replace(/ ([;:!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/-(?=(t-)?(il|elle|on|ce|ils|elles|tu|nous|vous|t|là|je)\b)/g, '-\u2060'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t !== undefined && t !== null) e.textContent = insec(t); return e; }
  function bouton(c, t, f) { var b = el('button', c, t); b.type = 'button'; b.addEventListener('click', f); return b; }
  // dans une autre langue : le nom traduit, pour une liste dite à voix haute et pour chercher un mot ; en français, rien ne change
  function traduit(t) { return window.Langues && Langues.active ? Langues.t(t) : t; }
  function noms(l) { return l.map(traduit).join(', '); }
  function met(p) { for (var i = 1; i < arguments.length; i++) if (arguments[i]) p.appendChild(arguments[i]); return p; }
  function une(id) { return T[id] && T[id].sorte !== 'domaine' ? T[id] : null; }
  function sorte(e) { return FORMES.filter(function (f) { return f[0] === e.forme; })[0] || FORMES[0]; }

  /* ---------- le chemin parcouru : gardé, pour le reprendre demain ---------- */
  var CLE = 'univers-chemin-v1', chemin = [], depart = '';
  try { var g0 = JSON.parse(localStorage.getItem(CLE)); if (g0 && Array.isArray(g0.l)) { chemin = g0.l.filter(une).slice(-30); depart = typeof g0.q === 'string' ? g0.q : ''; } } catch (e) { /* un nouveau chemin */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify({ l: chemin, q: depart })); } catch (e) { /* sans mémoire */ } }

  /* ---------- l'image d'une étoile ---------- */
  var SIGNES = {
    addition: '<path d="M12 5v14M5 12h14"/>', multiplication: '<path d="M6.500 6.500l11 11M17.500 6.500l-11 11"/>', algebre: '<path d="M12 4v16M8 20h8M4 8h16M4 8l-2 6h5zM20 8l-3 6h5z"/>', force: '<path d="M3 12h16M13 6l6 6-6 6"/>', son: '<path d="M9 18V5l10-2v12"/><circle cx="6.500" cy="18" r="2.500"/><circle cx="16.500" cy="15" r="2.500"/>', onde: '<path d="M2 12c2.500-8 5-8 7.500 0s5 8 7.500 0 3.500-6 5-5"/>',
    electricite: '<path d="M13 2L5 13h6l-1 9 9-12h-6z"/>', lumiere: '<circle cx="12" cy="12" r="4"/><path d="M12 2v3M12 19v3M2 12h3M19 12h3M5 5l2 2M17 17l2 2M19 5l-2 2M7 17l-2 2"/>', chaleur: '<path d="M10 14V5a2 2 0 0 1 4 0v9a4.500 4.500 0 1 1-4 0zM12 9v8"/>', energie: '<path d="M12 3a9 9 0 1 0 9 9M12 7v5l5-6M17 3h4v4"/>', quanta: '<circle cx="12" cy="12" r="1.500"/><ellipse cx="12" cy="12" rx="10" ry="4"/><ellipse cx="12" cy="12" rx="4" ry="10"/>',
    cellule: '<circle cx="12" cy="12" r="9"/><circle cx="14" cy="11" r="3"/>', nourrir: '<path d="M12 8c-3-3-8-1-8 5 0 5 4 8 8 7 4 1 8-2 8-7 0-6-5-8-8-5zM12 8c0-3 1-4 3-5"/>', respirer: '<path d="M12 3v8M12 11l-3 2M12 11l3 2M9 7c-4 1-6 6-6 11 0 3 6 2 6-1zM15 7c4 1 6 6 6 11 0 3-6 2-6-1z"/>', coeur: '<path d="M12 20C4 14 3 10 3 8c0-5 7-6 9-1 2-5 9-4 9 1 0 2-1 6-9 12z"/>', defenses: '<path d="M12 3l8 3v5c0 5-3 8-8 10-5-2-8-5-8-10V6z"/>',
    plantes: '<path d="M12 21V11M12 11c0-5 3-7 8-7 0 5-3 7-8 7zM12 15c0-4-3-6-7-6 0 4 3 6 7 6z"/>', naitre: '<path d="M12 3c4 0 7 6 7 11a7 7 0 0 1-14 0c0-5 3-11 7-11zM6 12l3 2 3-2 3 2 3-2"/>', ecosystemes: '<circle cx="12" cy="5" r="2.500"/><circle cx="5" cy="18" r="2.500"/><circle cx="19" cy="18" r="2.500"/><path d="M11 7.500L6 15.500M13 7.500l5 8M8 18h8"/>', classer: '<path d="M3 4h18v16H3zM7 8h10v8H7z"/>', heredite: '<path d="M7 3c0 6 10 6 10 12v6M17 3c0 6-10 6-10 12v6M8 6h8M8 18h8"/>', evolution: '<path d="M12 21v-7M12 14L5 7V3M12 14l7-7V3M8.500 10.500L12 7V3"/>',
    note: '<path d="M9 18V5l10-2v12"/><circle cx="6.500" cy="18" r="2.500"/><circle cx="16.500" cy="15" r="2.500"/>', essai: '<path d="M9 3h6M10 3v6l-6 10a1.500 1.500 0 0 0 1.500 2h13a1.500 1.500 0 0 0 1.500-2L14 9V3M7 15h10"/>', histoire: '<path d="M12 6c-3-2-6-2-9-1v14c3-1 6-1 9 1 3-2 6-2 9-1V5c-3-1-6-1-9 1zM12 6v14"/>', idee: '<path d="M9 18h6M10 21h4M8 14a6 6 0 1 1 8 0c-1 1-1 2-1 4H9c0-2 0-3-1-4z"/>', gens: '<circle cx="12" cy="8" r="4"/><path d="M4 21c1-6 15-6 16 0"/>', jeu: '<path d="M7 5l12 7-12 7z"/>'
  }, NOTION = {}, DE = {}, SANS_MONDE = { 'jeu-flocons': 1, 'jeu-marche-noel': 1, 'jeu-tournee-traineau': 1 };
  window.Notions.notions.forEach(function (n) { n.cases.forEach(function (c) { NOTION['s:' + c.id] = n.id; }); });
  function signe(k) { return '<svg class="signe" viewBox="0 0 24 24" aria-hidden="true">' + (SIGNES[k] || SIGNES.idee) + '</svg>'; }
  function dessin(id) { return window.SIGNES_IDEES ? window.SIGNES_IDEES.de(id) : ''; }   // signes.js : un dessin par idée ; sans lui, le signe de la famille
  function cadre(s, b) { return s ? s.replace('<svg ', '<svg preserveAspectRatio="xMidYMid ' + (b || 'slice') + '" ').replace(/ role="img" aria-label="[^"]*"/, ' aria-hidden="true"') : ''; }
  function dedans(e, z) {
    var i = e.id.slice(2), s = ''; if (e.sorte === 'jeu') { z.style.backgroundImage = 'url("' + (SANS_MONDE[i] ? e.image : '../jeux/monde/' + i + '.webp') + '")'; return; } if (e.image) { z.style.backgroundImage = 'url("' + e.image + '")'; if (e.sorte === 'gens' || e.sorte === 'carte') z.style.backgroundPosition = '50% 35%'; return; }
    try {
      if (e.sorte === 'histoire' && DE.histoire) s = '<svg viewBox="-60 -60 120 120" aria-hidden="true">' + DE.histoire.un(i) + '</svg>'; else if (e.sorte === 'defi' && DE.defi) s = cadre(DE.defi.scene(i)); else if (e.sorte === 'experience' && DE.experience) s = cadre(DE.experience.etape(i, 0, '')); else if (e.sorte === 'question' && PHILO) s = cadre(PHILO.icone(i), 'meet');
    } catch (x) { s = ''; }
    z.innerHTML = s || dessin(e.id) || signe(e.sorte === 'savoir' ? NOTION[e.id] : e.sorte === 'note' ? 'note' : e.forme);
  }
  function astre(id, f, nom) {
    var e = T[id], b = el(f ? 'button' : 'span', 'astre ' + e.forme + (ON[id] ? ' on' : '')), c = el('span', 'corps'), d = el('span', 'dedans'); if (f) { b.type = 'button'; b.addEventListener('click', f); }
    b.style.setProperty('--c', TEINTES[e.dom] || '#fff'); b.dataset.id = id; dedans(e, d); met(b, met(c, d)); if (nom !== false) met(b, el('span', 'nom', e.nom)); else if (f) b.setAttribute('aria-label', insec(e.nom)); return b;
  }
  // les dessins des jeux arrivent après la page, l'un après l'autre : deux d'entre eux portent le même nom
  function charger(l, k) { if (k >= l.length) return repeindre(); var s = document.createElement('script'); s.src = l[k][0]; s.onload = s.onerror = function (e) { if (e.type === 'load' && l[k][1]) l[k][1](); charger(l, k + 1); }; document.body.appendChild(s); }
  function repeindre() { document.querySelectorAll('.astre[data-id]').forEach(function (b) { var e = T[b.dataset.id]; if (/^(histoire|defi|experience)$/.test(e.sorte)) dedans(e, b.querySelector('.dedans')); }); }
  window.addEventListener('load', function () { setTimeout(function () { charger([['../jeu-defi/dessins.js', function () { DE.defi = window.DessinsDefi; }], ['../jeu-experiences/dessins.js', function () { DE.experience = window.Dessins; }], ['../jeu-musee/dessins.js'], ['../jeu-origines/objets.js', function () { DE.histoire = window.Objets; }]], 0); }, 60); });

  /* ---------- la question du jour ---------- */
  var QU = FI.questions.filter(function (q) { return une(q[1]); }), auj = new Date(), jour = Math.round(Date.UTC(auj.getFullYear(), auj.getMonth(), auj.getDate()) / 864e5), rang = 0;
  if (!QU.length) QU = [['Pourquoi cherche-t-on à comprendre ?', 'j:jeu-experiences']];
  function question(k) { return QU[((jour + k) % QU.length + QU.length) % QU.length]; }
  function accueil(muet) {
    var q = question(rang), z = el('div', 'ecran question'), c = el('div', 'carte'), r = el('div', 'rang'); page.textContent = ''; page.dataset.ecran = 'question';
    met(c, astre(q[1]), el('strong', '', q[0]), bouton('gros or', 'Je veux savoir', function () { chemin = []; depart = q[0]; relie = null; aller(q[1]); })); met(z, el('h1', 'surtitre', rang ? 'Une autre question' : 'La question du jour'), c);
    met(r, bouton('gros', 'Une autre question', function () { rang++; accueil(); }), bouton('gros', 'Toutes les matières', function () { location.href = 'grandes-cartes.html'; })); if (chemin.length > 1) r.appendChild(bouton('gros', 'Reprendre mon chemin', function () { aller(chemin[chemin.length - 1]); })); met(page, met(z, r));
    var t = (rang ? '' : 'La question du jour. ') + q[0] + ' Touche « Je veux savoir ».'; if (muet) window.VOIX.suite(t); else dire(t);
  }

  /* ---------- une étoile au centre ---------- */
  var ici = null, avant = null, tour = 0, combien = 7, relie = null, venu = null, plusLong = false;
  function place() { return page.clientWidth && window.matchMedia('(min-width: 640px) and (orientation: landscape)').matches ? page.clientWidth * 0.62 : page.clientWidth; }
  function aller(id) { var h = '#' + id; if (location.hash === h) montrer(id); else location.hash = h; }
  // la page suit l'adresse : le bouton « retour » de la tablette remonte donc le chemin
  function montrer(id) {
    var k = chemin.length - 1; if (id !== ici) { tour = 0; plusLong = false; }
    if (chemin[k] !== id) { if (k > 0 && chemin[k - 1] === id && !relie) chemin.pop(); else { chemin.push(id); if (chemin.length > 30) chemin.shift(); } } avant = chemin[chemin.length - 2] || null; ici = id; garder(); dessiner(true);
  }
  function voisines() {
    var n = Math.min(combien, page.clientHeight < 560 || place() < 370 ? 5 : 7), l = X.autour(ici, n, petit, tour);
    // quand on relie deux étoiles, un bon pas est toujours sous les yeux
    if (relie && !tour && relie.d[ici] > 0 && !l.some(function (v) { return relie.d[v.id] < relie.d[ici]; })) { var bon = X.voisines(ici, petit).filter(function (v) { return relie.d[v.id] < relie.d[ici]; })[0]; if (bon) { var p = l.pages; l = l.slice(0, -1).concat([bon]); l.pages = p; } } return l;
  }
  function phrases() { var e = T[ici], t = e.texte || [e.dit, e.dit]; if (e.sorte === 'savoir') t = [e.dit, e.dit + (e.plus ? ' ' + e.plus : '')]; return petit && !plusLong ? t[0] : t[1]; }
  function dessiner(neuf) {
    var e = T[ici], z = el('div', 'voir'), s = el('div', ''), d = el('section', ''), v, fil = avant ? X.raison(avant, ici) : '', dit = []; s.id = 'scene'; d.id = 'dire'; combien = 7; page.textContent = ''; page.dataset.ecran = 'etoile'; $('#versciel').href = 'ciel.html#' + ici;
    met(z, relie ? barreRelier() : trace(), s, d); page.appendChild(z);
    // trop serré : les formes rapetissent d'abord, puis on montre une voisine de moins (les autres viennent avec « D'autres voisines »)
    for (;;) { v = voisines(); peindre(s, v); if (!serre(s)) break; if (!s.classList.contains('mini')) { s.classList.add('mini'); continue; } if (combien <= (relie ? 1 : 2)) break; combien = Math.min(combien, v.length) - 1; } if (neuf && !CALME) s.classList.add('arrive'); noeuds(s, v);
    if (relie) dit.push(relie.dit); if (fil) { var fb = bouton('fil', '', function () { duo(avant, ici, null, fb); }); met(d, met(fb, astre(X.ordre(avant, ici)[0], null, false), astre(X.ordre(avant, ici)[1], null, false), el('span', 'mots', fil))); fb.setAttribute('aria-haspopup', 'dialog'); dit.push(fil); } else if (neuf && chemin.length === 1 && depart) dit.push('');
    var h = el('h1', '', e.nom), t = phrases(), long = e.sorte === 'savoir' ? e.plus : e.texte && e.texte[1] !== e.texte[0]; h.tabIndex = -1; met(d, el('p', 'quoi', (e.quoi || sorte(e)[1]) + (e.quand ? ', ' + (e.quoi ? e.quand : e.quand.charAt(0).toLowerCase() + e.quand.slice(1)) : '')), h, el('p', 'texte', t)); dit.push(e.nom + '.', t);
    if (e.livre) { met(d, plus('Dans le livre', e.livre)); dit.push('Dans le livre : ' + e.livre); } if (e.essai) { met(d, plus('En vrai', e.essai)); dit.push('En vrai : ' + e.essai); }
    var r = el('div', 'rang'), a; if (e.lien) { a = el('a', 'gros or', e.film ? 'Voir le film' : OUVRIR[e.sorte]); a.href = e.lien; r.appendChild(a); }
    if (v.pages > 1) r.appendChild(petitBouton('D’autres voisines', 'autres', function () { tour++; dessiner(false); dire('Voici d’autres voisines : ' + noms(voisines().map(function (x) { return T[x.id].nom; })) + '.'); }));
    if (petit && long && !plusLong) r.appendChild(petitBouton('Plus loin', 'loin', function () { plusLong = true; dessiner(false); dire(phrases()); }));
    var f = petitBouton('Sa famille', 'famille', function () { location.hash = 'famille-' + e.dom; }); f.setAttribute('aria-label', insec('Sa famille : ' + L.domaines[e.dom])); r.appendChild(f); d.appendChild(r);
    if (petit && v.length) dit.push('Autour : ' + noms(v.map(function (x) { return T[x.id].nom; })) + '.');
    if (relie && ici === relie.but) return arriver(); if (neuf) { dire(dit.filter(Boolean).join(' ')); if (clavier) h.focus({ preventScroll: true }); } var tr = $('#trace'); if (tr) tr.scrollLeft = 9999;
  }
  // sur un petit écran, il ne reste que le dessin du bouton : les mots gardent la place
  var DESSINS = { autres: '<path d="M4 9a8.500 8.500 0 0 1 15-2M20 15a8.500 8.500 0 0 1-15 2M19 2v5h-5M5 22v-5h5"/>', loin: '<path d="M12 5v14M5 12h14"/>', famille: '<circle cx="6" cy="6" r="3"/><circle cx="18" cy="6" r="3"/><circle cx="6" cy="18" r="3"/><circle cx="18" cy="18" r="3"/>' };
  function petitBouton(t, k, f) { var b = bouton('gros aide', '', f); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true">' + DESSINS[k] + '</svg>'; b.appendChild(el('span', '', t)); b.setAttribute('aria-label', t); b.title = t; return b; }
  function plus(t, x) { var p = el('p', 'plus'); met(p, el('b', '', t + ' : '), document.createTextNode(insec(x))); return p; }
  function trace() {
    var t = el('div', ''); t.id = 'trace'; t.hidden = chemin.length < 2; t.setAttribute('role', 'group'); t.setAttribute('aria-label', 'Ton chemin');
    chemin.forEach(function (id, k) { if (k) t.appendChild(el('span', 'tiret')); var b = astre(id, function () { if (k === chemin.length - 1) return dessiner(true); chemin = chemin.slice(0, k + 1); ici = null; aller(id); }, false); if (k === chemin.length - 1) b.className += ' ici'; t.appendChild(b); }); return t;
  }
  // chaque sorte de voisine a sa place : en haut, à droite, en bas, à gauche
  function peindre(s, v) {
    s.textContent = ''; var W = s.clientWidth, H = s.clientHeight, svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), c = astre(ici, function () { dessiner(true); }), m = { vient: [], sert: [], essai: [], pareil: [] }, noms = {}; svg.setAttribute('aria-hidden', 'true'); s.appendChild(svg); c.className += ' centre'; s.appendChild(c);
    v.forEach(function (x) { var b = astre(x.id, function () { toucher(b, x.id); }); b.dataset.cote = x.cote; m[x.cote].push(b); s.appendChild(b); });
    Object.keys(m).forEach(function (k) { if (!m[k].length) return; var n = noms[k] = el('p', 'cote', COTES[k]); s.appendChild(n); });
    var large = m.vient.concat(m.essai), w0 = Math.min(W * 0.44, W > 560 ? 210 : 160); large.forEach(function (b) { var q = m[b.dataset.cote].length; b.style.width = (q > 2 ? W / q - 8 : q > 1 ? w0 : Math.min(w0, W - 2 * Math.min(W * 0.315, W > 560 ? 160 : 118) - 12)) + 'px'; }); var w1 = Math.min(W * 0.315, W > 560 ? 160 : 118); m.sert.concat(m.pareil).forEach(function (b) { b.style.width = w1 + 'px'; });
    var cw = Math.min(W - 2 * w1 - 8, W > 560 ? 230 : 160); c.style.width = cw + 'px';
    function pose(b, x, y) { b.dataset.x = x; b.dataset.y = y; b.style.transform = 'translate(' + Math.round(x - b.offsetWidth / 2) + 'px,' + Math.round(y) + 'px)'; }
    function haut(l) { return l.reduce(function (h, b) { return Math.max(h, b.offsetHeight); }, 0); } var hn = 19, trois = function (k) { return m[k].length > 2 ? hn : 0; }, hv = haut(m.vient) + trois('vient'), he = haut(m.essai), y;
    function rangee(l, y0) { l.forEach(function (b, i) { pose(b, l.length === 1 ? W / 2 : l.length > 2 ? W * (i + 0.5) / l.length : W * (i ? 0.76 : 0.24), y0); }); } rangee(m.vient, trois('vient')); he += 4; rangee(m.essai, H - he);
    // en haut et en bas, le mot de la place se met à côté des formes, pas au-dessus : il ne prend pas de hauteur
    ['vient', 'essai'].forEach(function (k) { if (!m[k].length) return; var c0 = m[k][0].firstChild, t = trois(k) ? (k === 'vient' ? 0 : H - he - hn) : (k === 'vient' ? 0 : H - he) + c0.offsetHeight / 2 - 9; noms[k].style.cssText = 'top:' + Math.round(t) + 'px;' + (m[k].length > 1 ? 'left:0;right:0;text-align:center' : 'right:' + Math.round(W / 2 + c0.offsetWidth / 2 + 8) + 'px'); });
    he += trois('essai'); var y1 = m.vient.length > 1 ? hv : 0, y2 = H - (m.essai.length > 1 ? he : 0);
    [['pareil', 4 + w1 / 2, 'left:6px'], ['sert', W - 4 - w1 / 2, 'right:6px']].forEach(function (q) { var l = m[q[0]]; if (!l.length) return; var h = l.reduce(function (t, b) { return t + b.offsetHeight; }, 0) + hn, jeu = Math.min(26, Math.max(6, (y2 - y1 - h) / (l.length + 1))), y = y1 + Math.max(0, (y2 - y1 - h - jeu * (l.length - 1)) / 2); noms[q[0]].style.cssText = 'top:' + Math.round(y) + 'px;' + q[2]; y += hn; l.forEach(function (b) { pose(b, q[1], y); y += b.offsetHeight + jeu; }); });
    pose(c, W / 2, hv + Math.max(0, (H - hv - he - c.offsetHeight) / 2));
    // les fils, du milieu d'une forme au milieu de l'autre
    svg.setAttribute('viewBox', '0 0 ' + W + ' ' + H); function milieu(b) { return [+b.dataset.x, +b.dataset.y + b.firstChild.offsetHeight / 2]; } var a = milieu(c); v.forEach(function (x) { var b = s.querySelector('[data-id="' + x.id + '"][data-cote]'), q = milieu(b), p = document.createElementNS('http://www.w3.org/2000/svg', 'path'), mx = (a[0] + q[0]) / 2 + (q[1] - a[1]) * 0.1, my = (a[1] + q[1]) / 2 - (q[0] - a[0]) * 0.1; p.setAttribute('d', 'M' + a + 'Q' + mx + ' ' + my + ' ' + q); p.arc = [a, [mx, my], q]; if (x.id === avant) p.setAttribute('class', 'venu'); svg.appendChild(p); });
  }
  // deux noms l'un sur l'autre, ou un bout hors de la scène : on en montre une de moins
  function serre(s) {
    var S = s.getBoundingClientRect(), r = [];
    function boite(b, mots, k) { var h = b.getBoundingClientRect(), q = h; if (mots) { q = document.createRange(); q.selectNodeContents(b); q = q.getBoundingClientRect(); } r.push([q.left, h.top, q.right, h.bottom, k]); }
    // une étoile se touche sur toute sa boîte ; un mot de place, lui, ne doit couvrir ni une forme ni un nom
    s.querySelectorAll('.astre').forEach(function (b) { boite(b, 0, 'astre'); boite(b.firstChild, 0, 'bout'); boite(b.lastChild, 1, 'bout'); }); s.querySelectorAll('.cote').forEach(function (b) { boite(b, 1, 'mot'); });
    return r.some(function (a, i) { if (a[1] < S.top - 1 || a[3] > S.bottom + 1 || a[0] < S.left - 1 || a[2] > S.right + 1) return true; return r.some(function (b, k) { return k > i && (a[4] === 'astre' && b[4] === 'astre' || a[4] !== 'astre' && b[4] === 'mot') && a[0] < b[2] - 1 && b[0] < a[2] - 1 && a[1] < b[3] - 1 && b[1] < a[3] - 1; }); });
  }
  /* ---------- toucher un fil : les deux dessins côte à côte, et pourquoi ils vont ensemble ---------- */
  // un petit nœud sur chaque fil, là où il est le plus à découvert ; toucher près d'un fil, c'est toucher le plus proche
  function noeuds(s, v) {
    var svg = s.querySelector('svg'), fils = [].slice.call(svg.querySelectorAll('path')), pts = [], boites = [], prises = document.createDocumentFragment();
    // une étoile couvre toute sa boîte ; celle du centre, seulement sa forme et son nom (chemin.css)
    s.querySelectorAll('.astre').forEach(function (b) { var x = +b.dataset.x - b.offsetWidth / 2, y = +b.dataset.y; (b.dataset.cote ? [b] : [b.firstChild, b.lastChild]).forEach(function (c) { var X = c === b ? x : x + c.offsetLeft, Y = c === b ? y : y + c.offsetTop; boites.push([X, Y, X + c.offsetWidth, Y + c.offsetHeight]); }); });
    v.forEach(function (x, i) {
      var A = fils[i].arc, l = [], best = null, k, u, q, m; for (k = 1; k < 24; k++) { u = k / 24; q = [0, 1].map(function (j) { return (1 - u) * (1 - u) * A[0][j] + 2 * u * (1 - u) * A[1][j] + u * u * A[2][j]; }); m = 1e9; boites.forEach(function (b) { m = Math.min(m, Math.max(b[0] - q[0], q[0] - b[2], b[1] - q[1], q[1] - b[3])); }); l.push(q); if (!best || m > best[2]) best = [q[0], q[1], m]; }
      pts.push(l); var t = fils[i].cloneNode(); t.setAttribute('class', 'prise'); prises.appendChild(t); if (best[2] < 3.5) return; var n = document.createElementNS('http://www.w3.org/2000/svg', 'circle'); n.setAttribute('cx', best[0]); n.setAttribute('cy', best[1]); n.setAttribute('r', 4.5); if (x.id === avant) n.setAttribute('class', 'venu'); n.dataset.vers = x.id; prises.appendChild(n);
    }); svg.appendChild(prises);
    svg.addEventListener('click', function (e) { var R = svg.getBoundingClientRect(), X = e.clientX - R.left, Y = e.clientY - R.top, m = 1e9, i = 0; pts.forEach(function (l, k) { l.forEach(function (q) { var d = Math.hypot(q[0] - X, q[1] - Y); if (d < m) { m = d; i = k; } }); }); var b = s.querySelector('[data-id="' + v[i].id + '"][data-cote]'); duo(ici, v[i].id, b, b); });
  }
  // b : l'étoile où l'on peut aller (rien si l'on en vient) ; retour : ce qui reprend la main quand on ferme
  function duo(a, id, b, retour) {
    var z = el('div', 'duo'), c = el('div', 'carte'), p = el('div', 'paire'), r = el('div', 'rang'), voir = page.querySelector('.voir'), t = X.raison(a, id), h = el('h2', '', 'Pourquoi ce fil ?'); if (!voir || page.querySelector('.duo')) return;
    function fermer() { z.remove(); voir.inert = false; window.VOIX.taire(); if (retour.isConnected) retour.focus({ preventScroll: true }); }
    z.fermer = fermer; z.setAttribute('role', 'dialog'); z.setAttribute('aria-modal', 'true'); h.id = 'duo-titre'; h.tabIndex = -1; z.setAttribute('aria-labelledby', h.id); if (!CALME) z.className += ' vit'; met(p, astre(X.ordre(a, id)[0]), el('i'), astre(X.ordre(a, id)[1]));
    if (b) r.appendChild(bouton('gros or', 'Y aller', function () { fermer(); toucher(b, id); })); r.appendChild(bouton('gros', 'Fermer', fermer)); z.addEventListener('click', function (e) { if (e.target === z) fermer(); });
    met(page, met(z, met(c, h, p, el('p', '', t), r))); voir.inert = true; h.focus({ preventScroll: true }); dire(t);
  }
  // on regarde ailleurs : plus rien ne bouge
  document.addEventListener('visibilitychange', function () { var z = page.querySelector('.duo'); if (z && document.hidden) z.classList.remove('vit'); });
  function toucher(b, id) {
    if (relie) juger(id); var s = $('#scene'); if (CALME || s.classList.contains('quitte')) return aller(id); var c = s.querySelector('.centre'); s.classList.remove('arrive'); s.classList.add('quitte'); b.className += ' part'; b.style.transform = 'translate(' + Math.round(+c.dataset.x - b.offsetWidth / 2) + 'px,' + Math.round(+c.dataset.y) + 'px) scale(1.25)'; window.VOIX.taire(); setTimeout(function () { aller(id); }, 390);
  }

  /* ---------- relie ces deux-là : trouver un chemin, en devinant à chaque pas ---------- */
  function hasard(l) { return l[Math.floor(Math.random() * l.length)]; }
  var amies = null, retour = null;
  function distances(but) {
    if (!retour) { retour = {}; Object.keys(T).forEach(function (i) { if (!une(i)) return; X.autour(i, 5, petit).forEach(function (v) { (retour[v.id] = retour[v.id] || []).push(i); }); }); }
    var d = {}, f = [but], i; d[but] = 0; while (f.length) { i = f.shift(); (retour[i] || []).forEach(function (j) { if (d[j] === undefined) { d[j] = d[i] + 1; f.push(j); } }); } return d;
  }
  function preparer() {
    amies = amies || Object.keys(T).filter(function (i) { var e = une(i); return e && !/^(savoir|gens)$/.test(e.sorte) && X.voisines(i, petit).length > 2; }); var lo = petit ? 2 : 3, hi = petit ? 3 : 5, k, but, d, l;
    for (k = 0; k < 40; k++) { but = hasard(amies); d = distances(but); l = amies.filter(function (i) { return d[i] >= lo && d[i] <= hi && T[i].dom !== T[but].dom; }); if (l.length > 3) break; } return { de: hasard(l), but: but, d: d, pas: 0, rate: 0, dit: '' };
  }
  function relier() {
    var r = preparer(), z = el('div', 'ecran'), d = el('div', 'deux'), g = el('div', 'rang'); relie = null; page.textContent = ''; page.dataset.ecran = 'relier'; met(d, astre(r.de), el('i'), astre(r.but)); g.style.justifyContent = 'center';
    met(g, bouton('gros or', 'C’est parti', function () { chemin = []; depart = ''; relie = r; r.dit = 'Cherche le chemin vers « ' + T[r.but].nom + ' ».'; ici = null; aller(r.de); }), bouton('gros', 'Deux autres', relier)); met(page, met(z, el('h1', '', 'Relie ces deux-là'), el('p', '', 'Elles ont l’air loin l’une de l’autre. Avance d’étoile en étoile, et devine à chaque pas laquelle te rapproche.'), d, g));
    dire('Relie ces deux-là : ' + T[r.de].nom + ', et ' + T[r.but].nom + '. Avance d’étoile en étoile, et devine laquelle te rapproche. Touche « C’est parti ».');
  }
  function juger(id) { var a = relie.d[ici], b = relie.d[id]; relie.pas++; if (b < a) { relie.rate = 0; relie.dit = b ? 'Tu te rapproches !' : ''; } else { relie.rate++; relie.dit = b === a ? 'Pas plus près, pas plus loin.' : 'Tu t’éloignes un peu. Ce n’est pas grave, on apprend en route.'; } }
  function barreRelier() {
    var z = el('div', 'vers'), t = el('span', 'but', relie.dit || 'Rejoins « ' + T[relie.but].nom + ' »'); met(z, astre(relie.but, function () { dire('Tu cherches : ' + T[relie.but].nom + '.'); }, false), t, bouton('gros', 'Un indice', function () { var bon = [].filter.call(document.querySelectorAll('#scene [data-cote]'), function (b) { return relie.d[b.dataset.id] < relie.d[ici]; })[0]; if (!bon) { tour = 0; dessiner(false); bon = [].filter.call(document.querySelectorAll('#scene [data-cote]'), function (b) { return relie.d[b.dataset.id] < relie.d[ici]; })[0]; } if (!bon) return dire('Reviens d’un pas en arrière.'); bon.classList.remove('indice'); void bon.offsetWidth; bon.classList.add('indice'); dire('Essaie : ' + T[bon.dataset.id].nom + '.'); }), bouton('gros', 'Arrêter', function () { relie = null; dessiner(false); }));
    if (relie.dit && !/«/.test(relie.dit)) t.textContent = insec(relie.dit + ' Vers « ' + T[relie.but].nom + ' ».'); return z;
  }
  function arriver() { relie = null; location.hash = 'chemin'; bravo = true; }
  var bravo = false;

  /* ---------- le chemin se raconte et se rejoue ---------- */
  function raconter() {
    var z = el('div', 'ecran'), l = el('div', 'recit'), g = el('div', 'rang'), n = chemin.length, lignes = []; page.textContent = ''; page.dataset.ecran = 'chemin';
    if (n < 2) { met(z, el('h1', '', 'Ton chemin'), el('p', '', 'Il commence avec ta première étoile. Touche la boussole, et pars d’une question.')); page.appendChild(z); dire('Ton chemin commence avec ta première étoile. Touche la boussole, et pars d’une question.'); return; }
    var debut = (bravo ? 'Bravo, tu les as reliées ! ' : '') + 'Je suis parti de « ' + T[chemin[0]].nom + ' », et je suis arrivé à « ' + T[chemin[n - 1]].nom + ' ».'; met(z, el('h1', '', bravo ? 'Bravo, tu les as reliées !' : 'Ton chemin'), el('p', '', (depart ? 'Ma question : ' + depart + ' ' : '') + 'Je suis parti de « ' + T[chemin[0]].nom + ' », et je suis arrivé à « ' + T[chemin[n - 1]].nom + ' ».'));
    chemin.forEach(function (id, k) { var r = k ? X.raison(chemin[k - 1], id) || 'Et là, j’ai sauté jusqu’à une autre étoile.' : ''; if (k) l.appendChild(el('p', '', r)); var b = astre(id, function () { chemin = chemin.slice(0, k + 1); ici = null; aller(id); }); l.appendChild(b); lignes.push([b, (r ? r + ' ' : '') + T[id].nom + '.']); });
    function jouer(k) { lignes.forEach(function (x, i) { x[0].classList.toggle('lit', i === k); }); if (k >= n) return dire('Voilà mon chemin. À qui vas-tu le raconter ?'); lignes[k][0].scrollIntoView({ block: 'center', behavior: CALME ? 'auto' : 'smooth' }); dire(lignes[k][1], function () { if (l.isConnected) jouer(k + 1); }); }
    met(g, bouton('gros or', 'Rejouer mon chemin', function () { dire(debut, function () { if (l.isConnected) jouer(0); }); }), bouton('gros', 'Relier deux étoiles', function () { location.hash = 'relier'; }), bouton('gros', 'Nouveau chemin', function () { chemin = []; depart = ''; garder(); location.hash = ''; })); met(page, met(z, g, l));
    g.style.marginBottom = '12px'; dire(debut + ' Touche « Rejouer mon chemin », et raconte-le à quelqu’un.'); bravo = false;
  }

  /* ---------- reculer d'un cran : les familles, sans aucun fil ---------- */
  function familles() {
    var z = el('div', 'ecran'), g = el('div', 'familles'), le = el('div', 'legende'); page.textContent = ''; page.dataset.ecran = 'familles';
    L.domaines.forEach(function (n, d) { var l = Object.keys(T).filter(function (i) { return une(i) && T[i].dom === d; }), o = l.filter(function (i) { return ON[i]; }).length, b = bouton('', n, function () { location.hash = 'famille-' + d; }); b.style.setProperty('--c', TEINTES[d]); met(b, el('small', '', l.length + ' étoiles')); if (o) met(b, el('small', 'or', o > 1 ? o + ' brillent déjà' : '1 brille déjà')); g.appendChild(b); });
    FORMES.forEach(function (f) { var a = el('span', 'astre ' + f[0]), c = el('span', 'corps'), d = el('span', 'dedans'); d.innerHTML = signe(f[0]); a.style.setProperty('--c', '#fff'); met(a, met(c, d), el('span', 'nom', f[1])); le.appendChild(a); });
    met(page, met(z, el('h1', '', 'Les dix familles'), g, el('h2', '', 'La forme dit ce que c’est'), le)); dire('Les dix familles d’étoiles : ' + noms(L.domaines) + '. Touche une famille.');
  }
  function famille(d) {
    var z = el('div', 'ecran'); page.textContent = ''; page.dataset.ecran = 'famille'; met(z, el('h1', '', L.domaines[d]), el('p', 'doux', 'Celles qui brillent, tu les connais déjà.')); var h = bouton('gros', 'Les dix familles', function () { location.hash = 'familles'; }); z.appendChild(h);
    FORMES.forEach(function (f) { var l = Object.keys(T).filter(function (i) { return une(i) && T[i].dom === d && T[i].forme === f[0]; }), g = el('div', 'lot'); if (!l.length) return; l.forEach(function (i) { g.appendChild(astre(i, function () { venir(i); })); }); met(z, el('h2', '', f[2]), g); });
    page.appendChild(z); dire(L.domaines[d] + '. Touche une étoile. Celles qui brillent, tu les connais déjà.');
  }
  // en venant d'une liste, on ne suit pas un fil : le chemin repart de là
  function venir(i) { if (chemin.length && !X.entre(chemin[chemin.length - 1], i) && chemin[chemin.length - 1] !== i) { chemin = []; depart = ''; } relie = null; aller(i); }

  /* ---------- chercher un mot ---------- */
  function plat(t) { return String(t).toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/œ/g, 'oe').replace(/[’']/g, ' '); }
  var index = null, ailleurs = false;      // ailleurs : la page est dans une autre langue, on y cherche les mots de cette langue
  function trouver(t) {
    if (ailleurs !== !!(window.Langues && Langues.active)) { ailleurs = !ailleurs; index = null; }
    index = index || Object.keys(T).filter(une).map(function (i) { var e = T[i], q = QU.filter(function (x) { return x[1] === i; }).map(function (x) { return x[0]; }); return { id: i, n: plat(traduit(e.nom)), k: ailleurs ? '' : plat(i.slice(2) + ' ' + (e.notion || '')), t: ' ' + plat([e.dit, (e.texte || [])[1], e.question].filter(Boolean).concat(q).map(traduit).join(' ')) }; });
    var m = plat(t).trim().split(/\s+/).filter(function (x) { return x.length > 1; }).map(function (x) { return x.length > 4 ? x.replace(/s$/, '') : x; }); if (!m.length) return [];
    return index.map(function (x) { var s = 0; m.forEach(function (k) { s += x.n.indexOf(k) === 0 || x.n.indexOf(' ' + k) >= 0 ? 10 : x.k.indexOf(k) === 0 ? 7 : x.n.indexOf(k) >= 0 ? 5 : x.k.indexOf(' ' + k) >= 0 ? 4 : x.t.indexOf(' ' + k) >= 0 ? 2 : -20; }); return [s, x.id]; }).filter(function (x) { return x[0] > 0; }).sort(function (a, b) { return b[0] - a[0]; }).slice(0, 12).map(function (x) { return x[1]; });
  }
  function chercher() {
    var z = el('div', 'ecran'), i = el('input'), r = el('div', 'trouves'), attend; page.textContent = ''; page.dataset.ecran = 'chercher'; i.id = 'mot'; i.type = 'search'; i.autocomplete = 'off'; i.setAttribute('aria-label', 'Un mot à chercher'); i.placeholder = 'Lune, chocolat, musique…'; r.setAttribute('aria-live', 'polite');
    function vois() {
      r.textContent = ''; var l = trouver(i.value); if (i.value.trim().length > 1 && !l.length) r.appendChild(el('p', '', 'Rien avec ce mot. Essaie un autre mot, ou le début du mot.'));
      if (!i.value.trim()) { r.appendChild(el('p', '', 'Tu ne sais pas quoi chercher ? Prends une question :')); [1, 2, 3, 4].forEach(function (k) { var q = question(rang + k); r.appendChild(resultat(q[1], q[0], q)); }); } else l.forEach(function (id) { r.appendChild(resultat(id, '')); });
    }
    function resultat(id, t, q) { var b = astre(id, function () { venir(id); if (q) { depart = q[0]; garder(); } }), n = b.querySelector('.nom'); if (t) n.textContent = insec(t); n.appendChild(el('small', '', (T[id].quoi || sorte(T[id])[1]) + ' · ' + L.domaines[T[id].dom])); return b; }
    i.addEventListener('input', function () { vois(); clearTimeout(attend); attend = setTimeout(function () { var l = trouver(i.value); if (i.isConnected && i.value.trim().length > 1) dire(l.length ? 'J’ai trouvé : ' + noms(l.slice(0, 3).map(function (x) { return T[x].nom; })) + '.' : 'Rien avec ce mot.'); }, 900); });
    met(page, met(z, el('h1', '', 'Chercher un mot'), i, r)); vois(); dire('Écris un mot, ou touche une question.');
  }

  /* ---------- les outils, toujours à la même place ---------- */
  var OUTILS = [['', 'Boussole', '<circle cx="12" cy="12" r="9.500"/><path d="M15.500 8.500l-2 5-5 2 2-5z"/>'], ['familles', 'Familles', '<circle cx="6" cy="6" r="3"/><circle cx="18" cy="6" r="3"/><circle cx="6" cy="18" r="3"/><circle cx="18" cy="18" r="3"/>'], ['chercher', 'Chercher', '<circle cx="10.500" cy="10.500" r="6.500"/><path d="M15.500 15.500L21 21"/>'], ['relier', 'Relier', '<circle cx="5" cy="18" r="3"/><circle cx="19" cy="6" r="3"/><path d="M7 16c3-1 2-5 5-5s3-2 5-3.500"/>'], ['chemin', 'Raconter', '<path d="M4 5h16v11h-8l-5 4v-4H4zM8 9h8M8 12h5"/>']];
  OUTILS.forEach(function (o) { var b = bouton('', '', function () { relie = null; if (!o[0]) rang = 0; if (location.hash.slice(1) === o[0]) route(); else location.hash = o[0]; }); b.dataset.ou = o[0]; b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true">' + o[2] + '</svg>' + '<span>' + o[1] + '</span>'; if (!o[0]) b.setAttribute('aria-label', 'Boussole : revenir à la question du jour'); $('#outils').appendChild(b); });
  var clavier = false; document.addEventListener('keydown', function (e) { clavier = true; var z = page.querySelector('.duo'); if (e.key === 'Escape' && z) z.fermer(); else if (e.key === 'Escape') { relie = null; location.hash = ''; } }); document.addEventListener('pointerdown', function () { clavier = false; }, true);
  function route(e) {
    var h = decodeURIComponent(location.hash.slice(1)), f = /^famille-(\d)$/.exec(h); document.querySelectorAll('#outils button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.ou === h || !!f && b.dataset.ou === 'familles')); }); if (!une(h)) { ici = null; $('#versciel').href = 'ciel.html'; window.VOIX.taire(); }
    if (/^(geants|ciel|moi)$/.test(h)) location.replace('ciel.html' + (h === 'ciel' ? '' : '#' + h)); else if (une(h)) { if (!e && chemin[chemin.length - 1] !== h && !(chemin.length && X.entre(chemin[chemin.length - 1], h))) { chemin = []; depart = ''; } montrer(h); } else if (h === 'familles') familles(); else if (f) famille(+f[1]); else if (h === 'chercher') chercher(); else if (h === 'relier') relier(); else if (h === 'chemin') raconter(); else accueil();
    if (clavier && !une(h)) { var t = page.querySelector('h1'); if (t) { t.tabIndex = -1; t.focus({ preventScroll: true }); } }
  }
  window.addEventListener('hashchange', route); document.addEventListener('joueur', function () { location.reload(); }); var large = 0; window.addEventListener('resize', function () { clearTimeout(large); large = setTimeout(function () { if (page.dataset.ecran === 'etoile') dessiner(false); }, 120); }); if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { if (page.dataset.ecran === 'etoile') dessiner(false); });
  window.Chemin = { reseau: X, questions: QU, aller: aller, trouver: trouver, viser: function (but) { relie = { but: but, d: distances(but), pas: 0, rate: 0, dit: 'Pas plus près, pas plus loin.' }; }, etat: function () { return { ecran: page.dataset.ecran, ici: ici, avant: avant, chemin: chemin.slice(), relie: relie && { but: relie.but, reste: relie.d[ici] }, petit: petit, connues: Object.keys(ON).length }; } };
  route();
})();
