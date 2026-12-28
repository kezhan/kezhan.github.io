/* L'entrée de la carte des idées. D'abord le monde : quelques îles, une question sur chacune, et son vrai dessin. Puis la balade : une question, un essai, une découverte, qui ouvre la question suivante. Au bout, ce que ces idées ont en commun ; et de retour sur la carte, le chemin parcouru reste dessiné.
 * Les questions sont dans entree-donnees.js, les dessins dans dessins*.js, la planche dans planche.js. Trois mondes, du plus simple au plus difficile : celui qui s'ouvre suit l'âge du joueur, les autres sont à un bouton. Rien n'est fermé, aucune réponse n'est une faute.
 * Gardé dans « notions-v1 » : balades: { balade: 1 }, monde: '0', '1' ou '2' si l'enfant a choisi (en lettres : un nombre qui monte rapporterait des points). */
window.Entree = function (A) {
  'use strict';
  var M = window.Balades, $ = function (s) { return document.querySelector(s); }, CALME = window.matchMedia('(prefers-reduced-motion: reduce)'), B = null, pas = 0, etats = [], vu = {}, trouve = false, dite = false, garee = null, danse = 0, neuve = null;
  function el(t, x, c) { var e = document.createElement(t); if (x) e.textContent = x; if (c) e.className = c; return e; }
  // un tiret de question ne se coupe pas en bout de ligne : « sais-tu »
  function propre(t) { return A.propre(t).replace(/-(?=t-|tu\b|ce\b|elles?\b|ils?\b|on\b|vous\b|nous\b)/g, '-\u2060'); }
  function niveau() { if (A.memo.monde !== undefined) return +A.memo.monde; var J = window.Joueurs, j = J && J.actif && J.actif(), a = j ? J.age(j) : 7; return a >= 9 ? 2 : a >= 6 ? 1 : 0; }
  function fait(b) { return !!(A.memo.balades && A.memo.balades[b.id]); }
  // un dessin arrêté, tel qu'il est dans sa planche ; il peut arriver après la page
  function dessin(id, e) { var f = window.DessinsNotions && window.DessinsNotions[A.cases[id].dessin]; if (!f) return ''; var d = f(); Object.keys(e || {}).forEach(function (k) { d.e[k] = e[k]; }); return d.vue(d.e); }
  function cadre(id, e, coupe) { var c = el('span', null, 'cadre'); c.setAttribute('aria-hidden', 'true'); c.innerHTML = '<svg viewBox="' + (coupe || '0 0 600 340') + '">' + dessin(id, e) + '</svg>'; return c; }
  function quand(f) { if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', f, { once: true }); else f(); }

  /* ---------- le monde ---------- */
  function rond(x, y, r, f) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"/>'; }
  function trait(d, f, w) { return '<path d="' + d + '" fill="none" stroke="' + f + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
  function plein(d, f) { return '<path d="' + d + '" fill="' + f + '"/>'; }
  function arbre(x, y, k, f) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')"><rect x="-4" y="-16" width="8" height="22" rx="3" fill="#9a6a3f"/>' + rond(0, -32, 20, f) + rond(-13, -22, 13, f) + rond(13, -22, 13, f) + rond(-6, -38, 6, '#ffffff40') + '</g>'; }
  function cube(x, y, f) { return '<rect x="' + x + '" y="' + y + '" width="20" height="20" rx="4" fill="' + f + '"/><rect x="' + (x + 3) + '" y="' + (y + 3) + '" width="14" height="4" rx="2" fill="#ffffff60"/>'; }
  function sapin(x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')"><rect x="-4" y="-8" width="8" height="14" fill="#8a5f3c"/>' + plein('M0-58L20-30H-20zM0-42L25-8H-25z', '#3f9a76') + plein('M0-58L9-45Q0-40-9-45z', '#fff') + '</g>'; }
  // le paysage de chaque île, derrière son image : 300 sur 80, le sol à 74
  var PAYS = {
    nombres: ['#a9dc8a', function () { return cube(8, 56, '#ee6b4d') + cube(29, 56, '#ffc531') + cube(29, 35, '#ffc531') + cube(50, 56, '#3f9be0') + cube(50, 35, '#3f9be0') + cube(50, 14, '#3f9be0') + arbre(276, 72, 0.9, '#58b368'); }],
    formes: ['#a6dfc4', function () { return plein('M6 76L36 14L66 76z', '#ef7d5c') + plein('M36 14L46 35Q36 42 26 35z', '#fff') + rond(262, 50, 24, '#3f9be0') + rond(254, 42, 7, '#ffffff50') + '<rect x="214" y="44" width="30" height="32" rx="4" fill="#ffc531"/>'; }],
    force: ['#b4e08d', function () { return plein('M30 76L37 24H47L54 76z', '#fbfdff') + [10, 130, 250].map(function (a) { return '<path d="M42 24Q52 2 42-18Q34 2 42 24z" fill="#ef7d5c" transform="rotate(' + a + ' 42 24) translate(0 8) "/>'; }).join('') + rond(42, 24, 5, '#2b3358') + arbre(270, 74, 0.95, '#4faa74'); }],
    vie: ['#9fd87c', function () { return arbre(26, 74, 1.05, '#4faa58') + arbre(58, 76, 0.7, '#7cc255') + trait('M262 76V52', '#4f9a45', 4) + [0, 1, 2, 3, 4].map(function (i) { var a = i * 1.257; return rond((262 + 10 * Math.cos(a)).toFixed(1), (44 + 10 * Math.sin(a)).toFixed(1), 8, '#ee6b8f'); }).join('') + rond(262, 44, 6, '#ffc531') + trait('M284 76V62', '#4f9a45', 3) + rond(284, 58, 7, '#b083e0'); }],
    signes: ['#c4dd8f', function () { return trait('M24 76V14', '#8a5f3c', 5) + plein('M27 14H74L62 28L74 42H27z', '#8f6be0') + trait('M38 35L44 20L50 35M40 30H48', '#fff', 3) + trait('M262 60V26q4 10 14 12', '#2b3358', 4) + '<ellipse cx="254" cy="62" rx="10" ry="8" fill="#2b3358"/>' + arbre(286, 76, 0.7, '#58b368'); }],
    eau: ['#a7dfb8', function () { return [18, 34, 50].map(function (x, i) { return trait('M' + x + ' 78Q' + (x + 5) + ' 50 ' + (x + 2) + ' ' + (22 + i * 9), '#4f9a45', 4) + '<rect x="' + (x - 3) + '" y="' + (16 + i * 9) + '" width="10" height="20" rx="5" fill="#9a6a3f"/>'; }).join('') + arbre(272, 75, 0.95, '#3f9a86'); }],
    nuit: ['#8fcf9c', function () { return rond(40, 36, 24, '#ffd95e') + rond(52, 28, 20, '#bfe6fa') + plein('M252 78V44L274 24L296 44V78z', '#ef9a5c') + '<rect x="266" y="52" width="16" height="16" rx="3" fill="#ffe89a"/>' + plein('M246 46L274 18L302 46L294 50L274 30L254 50z', '#b3503a'); }],
    neige: ['#f2f8fc', function () { return sapin(28, 74, 1) + sapin(60, 78, 0.7) + sapin(274, 76, 0.95); }]
  };
  var COTES = ['M24 20C70 2 128 14 172 6C226 -2 288 14 294 62C300 104 290 132 296 172C300 218 262 240 214 234C170 230 136 244 88 236C38 232 2 214 6 166C8 130 -2 108 6 70C8 44 10 30 24 20z', 'M40 12C92 -2 140 10 196 6C250 4 296 28 292 76C288 112 302 146 292 188C282 230 236 236 190 232C146 230 102 242 58 234C14 226 0 190 8 148C14 112 0 88 6 58C10 32 20 18 40 12z'];
  function mer(m) { return '<svg class="flots" viewBox="0 0 1000 700" preserveAspectRatio="xMidYMid slice">' + [[90, 60], [430, 40], [880, 90], [60, 350], [500, 345], [930, 380], [330, 640], [690, 660], [120, 600], [870, 620], [260, 330], [720, 350]].map(function (p) { return trait('M' + p[0] + ' ' + p[1] + 'q9-10 18 0t18 0t18 0', '#ffffffb0', 4); }).join('') + '</svg>'; }
  // la place des îles : [large, debout, couché], en pour cent de la mer
  var PLACES = { 4: [[[27, 26], [73, 27], [27, 76], [73, 75]], [[27, 24], [73, 29], [27, 71], [73, 76]], [[13, 48], [37.7, 52], [62.3, 48], [87, 52]]], 5: [[[18, 27], [50, 24], [82, 27], [33, 75], [67, 76]], [[27, 17], [73, 22], [27, 50], [73, 55], [44, 84]], [[10.3, 47], [30.1, 53], [50, 47], [69.900, 53], [89.700, 47]]] };
  function placer() {
    var z = $('#mer'); z.style.minHeight = window.innerHeight > window.innerWidth && z.clientWidth < 600 ? z.clientWidth * (M[niveau()].length === 4 ? 1.2 : 1.65) + 'px' : ''; var W = z.clientWidth, H = z.clientHeight, n = M[niveau()].length; if (!W || !H) return; var f = W / H > 2 ? 2 : W > H * 1.05 ? 0 : 1, l = PLACES[n][f], part = [[n === 4 ? 0.4 : 0.315, 0.58], [0.46, n === 4 ? 0.6 : 0.33], [n === 4 ? 0.24 : 0.197, 1]][f], w = Math.min(W * part[0], H * part[1], 400);
    z.querySelectorAll('.ile').forEach(function (b, i) { b.style.left = l[i][0] + '%'; b.style.top = l[i][1] + '%'; b.style.width = Math.floor(w) + 'px'; b.style.setProperty('--l', w / 300); }); traversees();
  }
  // les chemins déjà faits : d'une île à celle où sa dernière idée habite
  function terreDe(id) { var n = A.cases[id].notion; return n.region || (n.matiere === 'Mathématiques' ? 'Les nombres' : n.matiere); }
  function traversees() {
    var z = $('#mer'), s = $('#traversees'), R = z.getBoundingClientRect(), l = M[niveau()], d = ''; s.setAttribute('viewBox', '0 0 ' + z.clientWidth + ' ' + z.clientHeight);
    function ou(i) { var r = z.querySelectorAll('.ile')[i].getBoundingClientRect(); return [r.left - R.left + r.width / 2, r.top - R.top + r.height / 2]; }
    l.forEach(function (b, i) { if (!fait(b)) return; var la = l.map(function (x) { return x.terre; }).indexOf(terreDe(b.pas[b.pas.length - 1].c)); if (la < 0 || la === i || niveau() === 0) return; var a = ou(i), c = ou(la), m = [(a[0] + c[0]) / 2 + (c[1] - a[1]) * 0.18, (a[1] + c[1]) / 2 - (c[0] - a[0]) * 0.18]; d += '<path class="' + (b.id === neuve ? 'neuve' : '') + '" d="M' + a + 'Q' + m + ' ' + c + '"/>'; }); s.innerHTML = d;
  }
  function monde() {
    var k = niveau(), z = $('#mer'); ranger(); B = null; document.body.dataset.ton = 'monde'; A.montrer('monde'); z.querySelectorAll('.ile, .flots').forEach(function (x) { x.remove(); }); z.insertAdjacentHTML('afterbegin', mer());
    M[k].forEach(function (b, i) {
      var x = el('button', null, 'ile' + (fait(b) ? ' faite' : '') + (b.id === neuve ? ' neuve' : '')), P = PAYS[b.decor], q = el('b', propre(b.pas[0].q)); x.type = 'button'; x.dataset.balade = b.id;
      x.innerHTML = '<svg class="sol" viewBox="-8 -8 316 256" preserveAspectRatio="none" aria-hidden="true"><path class="ecume" d="' + COTES[i % 2] + '"/><path d="' + COTES[i % 2] + '" fill="#f7e3b0"/><path d="' + COTES[i % 2] + '" fill="' + P[0] + '" transform="translate(150 120) scale(.93 .92) translate(-150 -120)"/></svg><svg class="pays" viewBox="0 0 300 80" aria-hidden="true">' + P[1]() + '</svg>';
      x.appendChild(cadre(b.pas[0].c, b.image, b.coupe)); x.appendChild(q);
      if (fait(b)) { var t = el('span', null, 'collier'); t.setAttribute('aria-hidden', 'true'); b.pas.forEach(function (p) { t.appendChild(A.astre(p.c)); }); x.appendChild(t); x.appendChild(el('span', 'Déjà faite.', 'cache')); }
      x.onclick = function () { partir(b, 0); }; z.appendChild(x);
    });
    var a = $('#autres'); a.textContent = ''; function vers(t, c, f) { var b = el(typeof f === 'string' ? 'a' : 'button', t, c); if (typeof f === 'string') b.href = f; else { b.type = 'button'; b.onclick = f; } a.appendChild(b); }
    function change(n) { return function () { A.memo.monde = String(n); A.garder(); neuve = null; monde(); A.dire('Où veux-tu aller ?'); }; }
    if (k) vers('Plus facile', 'facile', change(k - 1)); vers('Toute la carte', 'toute', A.grande); if (k < 2) vers('Plus difficile', 'dur', change(k + 1)); else vers('Encore plus loin', 'dur', 'schemas.html');
    window.scrollTo(0, 0); placer(); quand(function () { if ($('#monde').hidden) return; M[niveau()].forEach(function (b, i) { var c = z.querySelectorAll('.ile .cadre svg')[i]; if (c && !c.innerHTML) c.innerHTML = dessin(b.pas[0].c, b.image); }); vivre(); });
  }
  // les images s'animent l'une après l'autre, un tour, puis se posent : on voit qu'il se passe quelque chose
  function vivre() {
    cancelAnimationFrame(danse); if (CALME.matches) return; var l = M[niveau()], s = document.querySelectorAll('#mer .ile .cadre svg'), t0 = 0, D = 3200, ici = -1;
    (function tour(t) {
      if ($('#monde').hidden) return; if (!t0) t0 = t || 0; var u = Math.max(0, (t || 0) - t0) / D, i = Math.floor(u), b = l[i]; if (ici >= 0 && ici !== i && l[ici]) s[ici].innerHTML = dessin(l[ici].pas[0].c, l[ici].image); ici = i; if (i >= l.length) return;
      if (b.vie) { var v = b.vie, e = {}, w = u - i; w = w < 0.5 ? 2 * w : 2 - 2 * w; w = w * w * (3 - 2 * w); for (var k in b.image) e[k] = b.image[k]; e[v[0]] = v[1] + (v[2] - v[1]) * w; if (v[3] || v[0] === 'j' || v[0] === 'z' || v[0] === 'k') e[v[0]] = Math.round(e[v[0]]); s[i].innerHTML = dessin(b.pas[0].c, e); }
      danse = requestAnimationFrame(tour);
    })(performance.now());
  }

  /* ---------- la balade ---------- */
  function partir(b, i) { B = b; etats = []; dite = false; if (!garee) garee = $('.planche').parentNode; $('#scene').appendChild($('.planche')); document.body.dataset.ton = niveau() === 2 ? '1' : '0'; A.montrer('balade'); $('#balade').dataset.monde = niveau(); if (location.hash) history.replaceState(null, '', location.pathname + location.search); quand(function () { if (B === b) aller(i); }); }
  // la planche appartient à l'écran d'une idée : on la rend en partant
  function ranger() { cancelAnimationFrame(danse); window.Planche.bouge = null; if (garee) garee.insertBefore($('.planche'), garee.querySelector('.texte')); garee = null; }
  function traces() {
    var z = $('#traces'); z.textContent = ''; B.pas.forEach(function (p, i) { var b = el('button', null, etats[i] ? 'vu' : ''); b.type = 'button'; b.setAttribute('aria-label', (i + 1) + ' : ' + p.q); if (i === pas && $('#bout').hidden) b.setAttribute('aria-current', 'step'); b.appendChild(A.astre(p.c)); b.onclick = function () { dite = false; aller(i); }; z.appendChild(b); });
  }
  function aller(i) {
    var p = B.pas[i], c = A.cases[p.c]; pas = i; vu = {}; trouve = false; $('#bout').hidden = true; ['#demande', '#scene', '#guide'].forEach(function (s) { $(s).hidden = false; }); $('#demande').textContent = propre(p.q); $('#trouve').textContent = ''; $('#geste').textContent = propre(p.fais); traces(); avis(p); suite();
    window.Planche.bouge = null; window.Planche.poser(c.dessin, p.e, p.outils); p.but(window.Planche.etat(), '', vu); window.Planche.bouge = bouge; window.scrollTo(0, 0); A.dire((dite ? '' : p.q + ' ') + (p.avis ? p.avis[0] + ' ? Ou : ' + p.avis[1] + ' ?' : p.fais)); dite = false;
  }
  // d'abord ce que l'on pense, puis le geste pour le savoir ; toucher le dessin suffit aussi
  function avis(p) {
    var z = $('#avis'); z.textContent = ''; z.hidden = !p.avis; $('#balade').classList.remove('trouvee'); $('#geste').hidden = !!p.avis; muette(!!p.avis); if (!p.avis) return;
    [0, 1].forEach(function (k) { var b = el('button', propre(p.avis[k]), 'pense'); b.type = 'button'; b.setAttribute('aria-pressed', 'false'); b.onclick = function () { z.querySelectorAll('button').forEach(function (x) { x.setAttribute('aria-pressed', String(x === b)); }); if (!trouve) { $('#geste').hidden = false; muette(false); A.dire('Voyons ! ' + p.fais); } }; z.appendChild(b); });
  }
  // la phrase sous le dessin peut souffler la réponse : elle attend que l'on ait dit ce que l'on pense
  function muette(oui) { $('#balade').classList.toggle('muette', oui); }
  function bouge(e, dit) {
    var p = B.pas[pas]; if ($('#geste').hidden && !trouve) { $('#geste').hidden = false; muette(false); } if (trouve || !p.but(e, dit, vu)) return; trouve = true; etats[pas] = JSON.parse(JSON.stringify(e));
    $('#trouve').textContent = propre(p.oh); $('#geste').hidden = true; muette(false); if (p.avis) $('#avis').children[p.avis[2]].classList.add('juste'); traces(); suite(); $('#balade').classList.add('trouvee'); var bas = $('#suite').getBoundingClientRect().bottom, haut = $('#trouve').getBoundingClientRect().top; if (haut > window.innerHeight - 190 || bas > window.innerHeight) window.scrollTo(0, document.documentElement.scrollHeight); var n = B.pas[pas + 1]; dite = !!n; A.dire(p.oh + (n ? ' ' + n.q : ''));
  }
  // la découverte ouvre la question d'après, avec son image ; avant elle, on peut déjà passer
  function suite() {
    var b = $('#suite'), n = B.pas[pas + 1]; b.textContent = ''; b.className = trouve ? 'prete' : ''; if (trouve) { if (n) b.appendChild(cadre(n.c, n.vu || n.e, n.coupe)); b.appendChild(el('b', n ? propre(n.q) : 'Voir tout mon chemin')); } else b.appendChild(el('span', n ? 'Passer' : 'Finir')); b.insertAdjacentHTML('beforeend', '<svg class="va" viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7"/></svg>'); b.onclick = function () { if (n) aller(pas + 1); else bout(); };
  }
  // au bout (la carte retient la balade si l'on a découvert au moins deux choses, pas si l'on a tout passé) : les images de la balade côte à côte, et ce qui les relie ; chacune s'ouvre pour creuser
  function bout() {
    window.Planche.bouge = null; window.Planche.arreter(); ['#demande', '#scene', '#guide'].forEach(function (s) { $(s).hidden = true; }); $('#bout').hidden = false; if (!A.memo.balades) A.memo.balades = {}; if (!A.memo.balades[B.id] && etats.filter(Boolean).length > 1) { A.memo.balades[B.id] = 1; A.garder(); } neuve = B.id; traces();
    $('#lien').textContent = propre(B.lien); $('#ensuite').textContent = propre('Raconte ton chemin à quelqu’un ! Et touche une image pour aller plus loin.'); var v = $('#vues'); v.textContent = ''; B.pas.forEach(function (p, i) { var b = el('button', null, 'vue'); b.type = 'button'; b.dataset.vers = p.c; b.appendChild(cadre(p.c, p.fin || etats[i] || p.e)); b.appendChild(el('b', propre(A.cases[p.c].nom))); b.onclick = function () { A.ouvrir(p.c); }; v.appendChild(b); }); window.scrollTo(0, 0); A.dire(B.lien + ' Raconte ton chemin à quelqu’un !');
  }
  $('#rentrer').onclick = function () { monde(); A.dire('Où veux-tu aller, maintenant ?'); };
  // on creuse une idée depuis le bout d'une balade : « La carte » ramène à ce bout
  function retour() { if (!B || $('#bout').hidden) return false; var b = B, e = etats; partir(b, b.pas.length - 1); etats = e; quand(bout); return true; }
  function redire() {
    if (!$('#monde').hidden) { A.dire('Où veux-tu aller ? ' + M[niveau()].map(function (b) { return b.pas[0].q; }).join(' ')); return; }
    if (!$('#bout').hidden) { A.dire(B.lien); return; } var p = B.pas[pas]; A.dire(trouve ? p.oh : p.q + ' ' + p.fais);
  }
  window.addEventListener('resize', placer); if (document.fonts && document.fonts.ready) document.fonts.ready.then(placer);
  return { monde: monde, partir: partir, aller: aller, quitter: function () { ranger(); }, retour: retour, redire: redire, cherche: function () { return !!B && !trouve && $('#bout').hidden; }, niveau: niveau, etat: function () { return { balade: B && B.id, pas: pas, trouve: trouve, bout: !$('#bout').hidden }; } };
};
// la mémoire peut être abîmée : on n'en garde que les balades qui existent
window.Entree.relire = function (o) { var r = {}; if (o && typeof o === 'object') window.Balades.forEach(function (m) { m.forEach(function (b) { if (o[b.id]) r[b.id] = 1; }); }); return r; };
