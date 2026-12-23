// L'atelier des formes : les activités qui ne se jouent pas sur l'établi (cartes à toucher, colliers, polygones,
// aire et périmètre, géoplan, tracés). Chaque activité reçoit le défi « d » et la scène « S » fournie par jeu.js :
//   S.racine (où dessiner), S.reussi(chute, voix), S.rate(message), S.bouton(nom, action), S.son, S.fini().
(function () {
  'use strict';
  var D = window.FORMES_DONNEES, G = window.FORMES_GEO, DS = window.FORMES_DESSIN, K = D.couleurs, NS = 'http://www.w3.org/2000/svg';
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }
  function cree(tag, attrs, parent, texte) { var e = document.createElementNS(NS, tag), k; for (k in attrs) e.setAttribute(k, attrs[k]); if (texte != null) e.textContent = texte; if (parent) parent.appendChild(e); return e; }
  function point(svg, ev) { var p = svg.createSVGPoint(); p.x = ev.clientX; p.y = ev.clientY; p = p.matrixTransform(svg.getScreenCTM().inverse()); return [p.x, p.y]; }
  function secouer(e) { e.classList.remove('secoue'); void e.getBoundingClientRect(); e.classList.add('secoue'); }
  function cliquable(e, nom, action) {
    e.setAttribute('role', 'button'); e.setAttribute('tabindex', '0'); e.setAttribute('aria-label', nom);
    e.addEventListener('click', function (ev) { action(ev); });
    e.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); action(ev); } });
  }
  function pluriel(n, mot, mots) { return n + ' ' + (n > 1 ? (mots || mot + 's') : mot); }
  function virgule(v) { return String(Math.round(v * 10) / 10).replace('.', ','); }
  function majuscule(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function quadrillage(w, h) { var s = '', i; for (i = 0; i <= w; i++) s += 'M' + i + ' 0V' + h; for (i = 0; i <= h; i++) s += 'M0 ' + i + 'H' + w; return s; }
  // une figure sur son quadrillage de 6 carreaux
  function figure(pts) { return '<svg viewBox="-0.5 -0.5 7 7" class="figure" aria-hidden="true"><path class="quadri" d="' + quadrillage(6, 6) + '"/><path class="poly" d="' + DS.polygone(pts) + '"/></svg>'; }
  function droitsTexte(n) { return n === 0 ? 'n’a aucun angle droit' : 'a ' + pluriel(n, 'angle droit', 'angles droits'); }

  var A = {};

  // ---------- toucher toutes les bonnes cartes : objets (4 ans) ou polygones (7 ans) ----------
  A.trouver = function (d, S) {
    var liste = d.objets ? d.objets.map(function (o) { return { html: DS.objet(o), bon: D.objets[o].f === d.forme, nom: D.objets[o].nom, f: D.objets[o].f }; }) :
      d.polys.map(function (nom, i) { var m = G.analyser(D.polys[nom]); return { html: figure(D.polys[nom]), bon: G.respecte(m, d.regle), m: m, nom: 'figure ' + (i + 1) }; });
    var total = liste.filter(function (c) { return c.bon; }).length, bons = 0, grille = el('div', 'cartes n' + liste.length + (d.objets ? ' objets' : ' polys')), boutons = [];
    liste.forEach(function (c) {
      var b = el('button', 'carte', c.html); b.setAttribute('aria-label', c.nom); boutons.push(b); c.b = b;
      b.addEventListener('click', function () {
        if (S.fini() || b.classList.contains('ok')) return;
        if (c.bon) {
          b.classList.add('ok'); bons++; S.son.note(bons);
          if (bons === total) S.reussi(d.chute, d.objets ? 'Bravo ! Tu as trouvé tous ' + D.formes[d.forme].les + ' !' : null);
        } else {
          secouer(b);
          S.rate(d.objets ? majuscule(c.nom) + ', c’est ' + D.formes[c.f].un + '.' : d.regle.cotes ? 'Cette figure a ' + pluriel(c.m.cotes, 'côté') + '.' : 'Cette figure ' + droitsTexte(c.m.droits) + '.');
        }
      });
      grille.appendChild(b);
    });
    S.racine.appendChild(grille);
    S.bouton('indice', function () { var c = liste.filter(function (x) { return x.bon && !x.b.classList.contains('ok'); })[0]; if (c) { c.b.classList.remove('montre'); void c.b.offsetWidth; c.b.classList.add('montre'); } });
  };

  // ---------- grand, petit, long, court ----------
  var OBJ = { ballon: ['ballon', 'ballons', 'm'], cadeau: ['cadeau', 'cadeaux', 'm'], sapin: ['sapin', 'sapins', 'm'], crayon: ['crayon', 'crayons', 'm', 1], chenille: ['chenille', 'chenilles', 'f', 1] };
  function consigneMesure(d) {
    var o = OBJ[d.objet], f = o[2] === 'f', le = f ? 'la' : 'le';
    if (d.t === 'ranger') return 'Touche les ' + o[1] + (o[3] ? (f ? ', de la plus courte à la plus longue.' : ', du plus court au plus long.') : (f ? ', de la plus petite à la plus grande.' : ', du plus petit au plus grand.'));
    if (d.quoi === 'grand') return 'Touche ' + le + ' plus grand' + (f ? 'e ' : ' ') + o[0] + '.';
    if (d.quoi === 'petit') return 'Touche ' + le + ' plus petit' + (f ? 'e ' : ' ') + o[0] + '.';
    return 'Touche ' + le + ' ' + o[0] + ' ' + le + ' plus ' + (d.quoi === 'long' ? (f ? 'longue' : 'long') : (f ? 'courte' : 'court')) + '.';
  }
  function rangee(d, S, surToucher) {
    var enLong = !!OBJ[d.objet][3], boite = el('div', 'mesures ' + (enLong ? 'longs' : 'tailles') + ' n' + d.tailles.length), boutons = [];
    d.tailles.forEach(function (t, i) {
      var b = el('button', 'mesure', enLong ? DS.long(d.objet, t) : DS.objet(d.objet));
      b.style.setProperty('--t', t); b.setAttribute('aria-label', OBJ[d.objet][0] + ' ' + (i + 1));
      b.addEventListener('click', function () { if (!S.fini()) surToucher(i, b); });
      boutons.push(b); boite.appendChild(b);
    });
    S.racine.appendChild(boite);
    return boutons;
  }
  A.comparer = function (d, S) {
    var haut = d.quoi === 'grand' || d.quoi === 'long', but = d.tailles.indexOf((haut ? Math.max : Math.min).apply(null, d.tailles));
    var boutons = rangee(d, S, function (i, b) {
      if (i === but) { b.classList.add('ok'); S.reussi(null, 'Oui, bravo !'); } else { secouer(b); S.rate('Regarde bien, et essaie encore. ' + consigneMesure(d)); }
    });
    S.bouton('indice', function () { boutons[but].classList.remove('montre'); void boutons[but].offsetWidth; boutons[but].classList.add('montre'); });
  };
  A.ranger = function (d, S) {
    var ordre = d.tailles.map(function (t, i) { return i; }).sort(function (a, b) { return d.tailles[a] - d.tailles[b]; }), rang = 0;
    var boutons = rangee(d, S, function (i, b) {
      if (b.classList.contains('ok')) return;
      if (i === ordre[rang]) { rang++; b.classList.add('ok'); b.appendChild(el('span', 'rang', String(rang))); S.son.note(rang); if (rang === ordre.length) S.reussi(null, 'Bravo ! Tout est bien rangé.'); }
      else { secouer(b); S.rate(rang === 0 ? 'Commence par ' + (OBJ[d.objet][2] === 'f' ? 'la plus ' + (OBJ[d.objet][3] ? 'courte' : 'petite') : 'le plus ' + (OBJ[d.objet][3] ? 'court' : 'petit')) + '.' : 'Pas encore ! Cherche ' + (OBJ[d.objet][2] === 'f' ? 'celle' : 'celui') + ' qui vient juste après.'); }
    });
    S.bouton('indice', function () { var b = boutons[ordre[rang]]; if (b) { b.classList.remove('montre'); void b.offsetWidth; b.classList.add('montre'); } });
  };
  A.consigneMesure = consigneMesure;

  // ---------- les colliers : quelle perle continue ? ----------
  A.suite = function (d, S) {
    var bonne = G.bonnesPerles(d)[0], boite = el('div', 'atelierCollier'), fil = el('div', 'collier'), choix = el('div', 'perles'), trou = null, boutons = [];
    d.ligne.forEach(function (p, i) {
      var s = el('span', p === null ? 'grain trou' : 'grain', p === null ? '?' : DS.perle(p)); s.style.setProperty('--i', i);
      if (p === null) trou = s; fil.appendChild(s);
    });
    d.choix.forEach(function (c) {
      var b = el('button', 'choixPerle', DS.perle(c)); b.setAttribute('aria-label', DS.nomPerle(c)); boutons.push(b);
      b.addEventListener('click', function () {
        if (S.fini()) return;
        if (c === bonne) { trou.innerHTML = DS.perle(c); trou.classList.remove('trou'); trou.classList.add('arrive'); b.classList.add('ok'); S.reussi(null, 'Bravo ! Le collier est fini.'); }
        else { secouer(b); S.rate('Regarde comment les perles se répètent, depuis le début.'); }
      });
      choix.appendChild(b);
    });
    boite.appendChild(fil); boite.appendChild(choix); S.racine.appendChild(boite);
    S.bouton('indice', function () { var grains = fil.querySelectorAll('.grain'), i = 0; [].forEach.call(grains, function (g) { g.classList.remove('saute'); void g.offsetWidth; g.style.setProperty('--i', i++); g.classList.add('saute'); }); d.ligne.forEach(function (p, k) { if (p) S.son.note(d.choix.indexOf(p) >= 0 ? d.choix.indexOf(p) * 2 : 5, k * 0.16); }); });
  };

  // ---------- polygones : montrer les sommets ou les angles droits ----------
  function scenePoly(S, pts) {
    var boite = el('div', 'scene'), svg = cree('svg', { viewBox: '-0.8 -0.8 7.6 7.6', 'class': 'figure grande' }, boite);
    cree('path', { 'class': 'quadri', d: quadrillage(6, 6) }, svg); cree('path', { 'class': 'poly', d: DS.polygone(pts) }, svg);
    S.racine.appendChild(boite);
    return { boite: boite, svg: svg };
  }
  A.pointer = function (d, S) {
    var pts = D.polys[d.poly], m = G.analyser(pts), sc = scenePoly(S, pts), svg = sc.svg, n = pts.length, cands = [], sommets = d.quoi === 'sommets';
    pts.forEach(function (p, i) {
      cands.push({ x: p[0], y: p[1], bon: sommets || m.lesDroits.indexOf(i) >= 0, i: i, sommet: true });
      if (sommets) { var q = pts[(i + 1) % n]; cands.push({ x: (p[0] + q[0]) / 2, y: (p[1] + q[1]) / 2, bon: false }); }
    });
    cands.forEach(function (c, k) {
      var g = cree('g', { 'class': 'cand' }, svg), a, b, u, v, lu, lv, t = 0.62;
      if (sommets) cree('circle', { 'class': 'marque', cx: c.x, cy: c.y, r: 0.3 }, g);
      else {      // le petit carré qui code un angle droit
        a = pts[(c.i + n - 1) % n]; b = pts[(c.i + 1) % n]; u = [a[0] - c.x, a[1] - c.y]; v = [b[0] - c.x, b[1] - c.y]; lu = Math.sqrt(u[0] * u[0] + u[1] * u[1]); lv = Math.sqrt(v[0] * v[0] + v[1] * v[1]);
        u = [u[0] / lu * t, u[1] / lu * t]; v = [v[0] / lv * t, v[1] / lv * t];
        cree('path', { 'class': 'marque equerre', d: 'M' + (c.x + u[0]) + ' ' + (c.y + u[1]) + 'L' + (c.x + u[0] + v[0]) + ' ' + (c.y + u[1] + v[1]) + 'L' + (c.x + v[0]) + ' ' + (c.y + v[1]) }, g);
        cree('circle', { 'class': 'marque', cx: c.x, cy: c.y, r: 0.2 }, g);
      }
      cree('circle', { 'class': 'zoneTouche', cx: c.x, cy: c.y, r: sommets ? 0.55 : 0.8 }, g);
      c.g = g;
      cliquable(g, (sommets ? 'point ' : 'coin ') + (k + 1), function () { if (S.fini()) return; c.on = !c.on; g.classList.toggle('on', c.on); g.setAttribute('aria-pressed', c.on ? 'true' : 'false'); S.son.tap(); });
    });
    S.bouton('verifier', function () {
      var faux = cands.filter(function (c) { return c.on && !c.bon; }), manque = cands.filter(function (c) { return c.bon && !c.on; });
      if (!faux.length && !manque.length) { S.reussi(d.chute); return; }
      faux.forEach(function (c) { secouer(c.g); c.on = false; setTimeout(function () { c.g.classList.remove('on'); }, 500); });
      S.rate(faux.length ? (sommets ? 'Un sommet, c’est un coin. Le milieu d’un côté n’en est pas un.' : 'Ce coin n’est pas un angle droit : il est trop pointu ou trop ouvert.') :
        cands.some(function (c) { return c.on; }) ? (sommets ? 'Il manque encore des sommets.' : 'Il reste encore un angle droit à trouver.') : 'Touche d’abord la figure pour marquer ta réponse.');
    });
    S.bouton('indice', function () { var c = cands.filter(function (x) { return x.bon && !x.on; })[0]; if (c) { c.g.classList.remove('montre'); void c.g.getBoundingClientRect(); c.g.classList.add('montre'); } });
  };
  A.compter = function (d, S) {
    var pts = D.polys[d.poly], m = G.analyser(pts), sc = scenePoly(S, pts), n = pts.length, compte = 0, rep = el('div', 'reponses');
    var bonne = d.quoi === 'cotes' ? m.cotes : d.quoi === 'sommets' ? m.cotes : m.droits;
    if (d.quoi === 'cotes') pts.forEach(function (p, i) {      // on peut toucher les côtés pour les compter
      var q = pts[(i + 1) % n], g = cree('g', { 'class': 'cote' }, sc.svg), t;
      cree('line', { 'class': 'trait', x1: p[0], y1: p[1], x2: q[0], y2: q[1] }, g); cree('line', { 'class': 'zoneTouche', x1: p[0], y1: p[1], x2: q[0], y2: q[1] }, g);
      cree('circle', { 'class': 'pastille', cx: (p[0] + q[0]) / 2, cy: (p[1] + q[1]) / 2, r: 0.42 }, g); t = cree('text', { 'class': 'numero', x: (p[0] + q[0]) / 2, y: (p[1] + q[1]) / 2 }, g, '');
      cliquable(g, 'côté ' + (i + 1), function () { if (S.fini() || g.classList.contains('on')) return; compte++; t.textContent = compte; g.classList.add('on'); S.son.note(compte); });
    });
    d.choix.forEach(function (c) {
      var b = el('button', 'nombre', String(c));
      b.addEventListener('click', function () {
        if (S.fini()) return;
        if (c === bonne) { b.classList.add('ok'); S.reussi(d.chute); }
        else { secouer(b); S.rate(d.quoi === 'droits' ? 'Regarde chaque coin : est-il bien carré, comme le coin d’une feuille ?' : 'Compte encore : touche chaque côté pour ne pas en oublier.'); }
      });
      rep.appendChild(b);
    });
    sc.boite.appendChild(rep);
  };

  // ---------- aire et périmètre ----------
  function compteur(S, parent, max) {
    var boite = el('div', 'compteur'), moins = el('button', 'pm', '−'), plus = el('button', 'pm', '+'), val = el('output', 'valeur', '0'), v = 0;
    moins.setAttribute('aria-label', 'Un de moins'); plus.setAttribute('aria-label', 'Un de plus'); val.setAttribute('aria-live', 'polite');
    function mettre(x) { v = Math.max(0, Math.min(max, x)); val.textContent = v; }
    moins.addEventListener('click', function () { if (!S.fini()) { mettre(v - 1); S.son.tap(); } }); plus.addEventListener('click', function () { if (!S.fini()) { mettre(v + 1); S.son.tap(); } });
    boite.appendChild(moins); boite.appendChild(val); boite.appendChild(plus); parent.appendChild(boite);
    return { mettre: mettre, lire: function () { return v; } };
  }
  A.mesurer = function (d, S) {
    var cases = G.casesDe(d.fig), m = G.mesurerCases(cases), b = G.boite(cases), w = b.x1 + 1, h = b.y1 + 1, boite = el('div', 'scene'), n = 0;
    var svg = cree('svg', { viewBox: '-1.2 -1.2 ' + (w + 2.4) + ' ' + (h + 2.4), 'class': 'figure grande carreaux' }, boite), aire = d.quoi === 'aire';
    cree('path', { 'class': 'quadri', d: quadrillage(w + 2, h + 2), transform: 'translate(-1 -1)' }, svg);
    var cpt, bonne = aire ? m.aire : m.perimetre;
    cases.forEach(function (c, i) {
      var g = cree('g', { 'class': 'case' }, svg), t;
      cree('rect', { x: c[0], y: c[1], width: 1, height: 1 }, g);
      if (!aire) return;
      t = cree('text', { 'class': 'numero', x: c[0] + 0.5, y: c[1] + 0.5 }, g, '');
      cliquable(g, 'carreau ' + (i + 1), function () { if (S.fini() || g.classList.contains('on')) return; n++; t.textContent = n; g.classList.add('on'); cpt.mettre(n); S.son.note(n); });
    });
    cree('path', { 'class': 'bord', d: G.contour(cases.map(function (c) { return [[c[0], c[1]], [c[0] + 1, c[1]], [c[0] + 1, c[1] + 1], [c[0], c[1] + 1]]; })).map(DS.polygone).join('') }, svg);
    if (!aire) G.bordCases(cases).forEach(function (s, i) {
      var g = cree('g', { 'class': 'cote' }, svg), t;
      cree('line', { 'class': 'trait', x1: s[0], y1: s[1], x2: s[2], y2: s[3] }, g); cree('line', { 'class': 'zoneTouche', x1: s[0], y1: s[1], x2: s[2], y2: s[3] }, g);
      cree('circle', { 'class': 'pastille', cx: (s[0] + s[2]) / 2, cy: (s[1] + s[3]) / 2, r: 0.3 }, g); t = cree('text', { 'class': 'numero petit', x: (s[0] + s[2]) / 2, y: (s[1] + s[3]) / 2 }, g, '');
      cliquable(g, 'côté ' + (i + 1), function () { if (S.fini() || g.classList.contains('on')) return; n++; t.textContent = n; g.classList.add('on'); cpt.mettre(n); S.son.note(n); });
    });
    var bas = el('div', 'reponses'); bas.appendChild(el('span', 'unite', aire ? 'Aire :' : 'Périmètre :')); cpt = compteur(S, bas, 40); boite.appendChild(bas);
    S.racine.appendChild(boite);
    S.bouton('verifier', function () {
      if (cpt.lire() === bonne) S.reussi(d.chute);
      else S.rate(aire ? 'Ce n’est pas ça. Touche chaque carreau de la figure pour bien les compter.' : 'Ce n’est pas ça. Fais tout le tour de la figure, côté de carreau par côté de carreau.');
    });
  };
  A.colorier = function (d, S) {
    var w = d.grille[0], h = d.grille[1], boite = el('div', 'scene'), svg = cree('svg', { viewBox: '-0.4 -0.4 ' + (w + 0.8) + ' ' + (h + 0.8), 'class': 'figure grande carreaux coloriage' }, boite), on = {}, rects = {}, peint = null;
    var lecture = el('p', 'lecture'); lecture.setAttribute('aria-live', 'polite');
    function liste() { return Object.keys(on).map(function (k) { return k.split(',').map(Number); }); }
    function relire() { var m = G.mesurerCases(liste()); lecture.innerHTML = 'Aire : <b>' + m.aire + '</b> · Périmètre : <b>' + m.perimetre + '</b>'; }
    function mettre(x, y, v) { var k = x + ',' + y; if (!rects[k] || !!on[k] === v) return; if (v) on[k] = 1; else delete on[k]; rects[k].classList.toggle('on', v); rects[k].setAttribute('aria-pressed', v ? 'true' : 'false'); S.son.tap(); relire(); }
    var x, y;
    for (y = 0; y < h; y++) for (x = 0; x < w; x++) (function (x, y) {
      var r = cree('rect', { 'class': 'pix', x: x, y: y, width: 1, height: 1, role: 'button', tabindex: '0', 'aria-pressed': 'false', 'aria-label': 'carreau, colonne ' + (x + 1) + ', ligne ' + (y + 1) }, svg);
      rects[x + ',' + y] = r;
      r.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); if (!S.fini()) mettre(x, y, !on[x + ',' + y]); } });
    })(x, y);
    // on peint en glissant le doigt
    function sous(ev) { var p = point(svg, ev); return [Math.floor(p[0]), Math.floor(p[1])]; }
    svg.addEventListener('pointerdown', function (ev) { if (S.fini()) return; var c = sous(ev); if (!rects[c.join(',')]) return; ev.preventDefault(); peint = !on[c.join(',')]; try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } mettre(c[0], c[1], peint); });
    svg.addEventListener('pointermove', function (ev) { if (peint === null || S.fini()) return; var c = sous(ev); mettre(c[0], c[1], peint); });
    function leve() { peint = null; } svg.addEventListener('pointerup', leve); svg.addEventListener('pointercancel', leve);
    boite.appendChild(lecture); S.racine.appendChild(boite); relire();
    S.bouton('effacer', function () { liste().forEach(function (c) { mettre(c[0], c[1], false); }); });
    S.bouton('verifier', function () {
      var m = G.mesurerCases(liste()), r = d.regle;
      if (G.respecteCases(m, r)) { S.reussi(d.chute); return; }
      S.rate(!m.aire ? 'Colorie d’abord des carreaux en les touchant.' : !m.entier ? 'Ta figure est en plusieurs morceaux : les carreaux doivent se toucher par un côté.' :
        r.carre && !m.carre ? 'Ce n’est pas un carré.' : r.rectangle && !m.rectangle ? 'Ce n’est pas un rectangle.' :
        r.aire != null && m.aire !== r.aire ? 'L’aire de ta figure est de ' + m.aire + ' : il faut ' + r.aire + '.' : 'Le périmètre de ta figure est de ' + m.perimetre + ' : il faut ' + r.perimetre + '.');
    });
    return { essai: { mettre: mettre } };
  };

  // ---------- le géoplan : une planche à clous et un élastique ----------
  function pourquoi(m, r) {
    if (r.cotes != null && m.cotes !== r.cotes) return 'Ta figure a ' + pluriel(m.cotes, 'côté') + ' : il en faut ' + r.cotes + '.';
    if (r.carre && !m.carre) return m.rectangle ? 'C’est un rectangle, mais pas un carré : ses côtés n’ont pas tous la même longueur.' : m.cotes === 4 && m.egaux ? 'C’est un losange : ses coins ne sont pas des angles droits.' : 'Ce n’est pas un carré : il faut 4 côtés égaux et 4 angles droits.';
    if (r.rectangle && m.carre) return 'C’est un carré ! Il faut un rectangle plus long que large.';
    if (r.rectangle && !m.rectangle) return 'Ce n’est pas un rectangle : il faut 4 angles droits.';
    if (r.droits != null && m.droits !== r.droits) return 'Ta figure ' + droitsTexte(m.droits) + ' : ' + (r.droits === 0 ? 'il n’en faut aucun.' : 'il en faut ' + r.droits + '.');
    if (r.aire != null && Math.abs(m.aire - r.aire) > 1e-9) return 'L’aire de ta figure est de ' + pluriel(virgule(m.aire), 'carreau', 'carreaux') + ' : il en faut ' + r.aire + '.';
    if (r.penche && !m.penche) return 'Ton carré est bien droit. Penche-le : aucun côté ne doit suivre les lignes de clous.';
    return 'Ce n’est pas encore ça.';
  }
  A.geoplan = function (d, S) {
    var n = d.n, boite = el('div', 'scene'), svg = cree('svg', { viewBox: '-0.8 -0.8 ' + (n + 0.6) + ' ' + (n + 0.6), 'class': 'figure grande geoplan' }, boite), pts = [], ferme = false, tire = false, dernier = null, x, y;
    cree('rect', { 'class': 'planche', x: -0.6, y: -0.6, width: n + 0.2, height: n + 0.2, rx: 0.3 }, svg);
    var fant = cree('path', { 'class': 'exemple', d: '' }, svg), bande = cree('path', { 'class': 'elastique', d: '' }, svg), fil = cree('line', { 'class': 'apercu', x1: 0, y1: 0, x2: 0, y2: 0, visibility: 'hidden' }, svg), clous = {};
    function dessiner() {
      bande.setAttribute('d', pts.length ? 'M' + pts.map(function (p) { return p[0] + ' ' + p[1]; }).join('L') + (ferme ? 'Z' : '') : ''); bande.classList.toggle('ferme', ferme);
      Object.keys(clous).forEach(function (k) { clous[k].classList.remove('pris', 'premier'); });
      pts.forEach(function (p, i) { clous[p.join(',')].classList.add(i === 0 && !ferme && pts.length > 2 ? 'premier' : 'pris'); });
      if (!pts.length || ferme) fil.setAttribute('visibility', 'hidden');
    }
    function toucher(p) {
      if (S.fini()) return;
      fant.setAttribute('d', '');
      var k = p.join(','), i = pts.map(function (q) { return q.join(','); }).indexOf(k);
      if (ferme) { pts = [p]; ferme = false; S.son.clou(0); }
      else if (i === 0 && pts.length >= 3) { ferme = true; S.son.clou(pts.length); dessiner(); controler(); return; }
      else if (i === pts.length - 1 && i >= 0) { pts.pop(); S.son.tap(); }
      else if (i >= 0) { secouer(clous[k]); return; }
      else { pts.push(p); S.son.clou(pts.length); }
      dessiner();
    }
    function controler() {
      var m = G.analyser(pts);
      if (!m) { S.rate('L’élastique se croise, ou la figure est toute plate. Recommence !'); return; }
      if (G.respecte(m, d.regle)) S.reussi(d.chute || 'Bravo ! Ta figure a ' + pluriel(m.cotes, 'côté') + ', ' + (m.droits ? pluriel(m.droits, 'angle droit', 'angles droits') : 'aucun angle droit') + ' et une aire de ' + pluriel(virgule(m.aire), 'carreau', 'carreaux') + '.');
      else S.rate(pourquoi(m, d.regle));
    }
    for (y = 0; y < n; y++) for (x = 0; x < n; x++) (function (x, y) {
      var g = cree('g', { 'class': 'clou' }, svg); cree('circle', { 'class': 'zoneTouche', cx: x, cy: y, r: 0.48 }, g); cree('circle', { 'class': 'tete', cx: x, cy: y, r: 0.17 }, g);
      clous[x + ',' + y] = g; g.setAttribute('role', 'button'); g.setAttribute('tabindex', '0'); g.setAttribute('aria-label', 'clou, colonne ' + (x + 1) + ', ligne ' + (y + 1));
      g.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toucher([x, y]); } });
    })(x, y);
    function pres(ev, r) { var p = point(svg, ev), cx = Math.round(p[0]), cy = Math.round(p[1]); return cx >= 0 && cy >= 0 && cx < n && cy < n && Math.abs(p[0] - cx) < r && Math.abs(p[1] - cy) < r ? [cx, cy] : null; }
    svg.addEventListener('pointerdown', function (ev) { var c = pres(ev, 0.48); if (!c || S.fini()) return; ev.preventDefault(); try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } tire = true; dernier = c.join(','); toucher(c); });
    svg.addEventListener('pointermove', function (ev) {
      var p = point(svg, ev), c;
      if (pts.length && !ferme && (tire || ev.pointerType === 'mouse')) { var q = pts[pts.length - 1]; fil.setAttribute('x1', q[0]); fil.setAttribute('y1', q[1]); fil.setAttribute('x2', p[0]); fil.setAttribute('y2', p[1]); fil.setAttribute('visibility', 'visible'); }
      if (!tire) return; c = pres(ev, 0.36); if (c && c.join(',') !== dernier) { dernier = c.join(','); toucher(c); }
    });
    function leve() { tire = false; dernier = null; fil.setAttribute('visibility', 'hidden'); } svg.addEventListener('pointerup', leve); svg.addEventListener('pointercancel', leve);
    svg.addEventListener('pointerleave', function () { if (!tire) fil.setAttribute('visibility', 'hidden'); });
    S.racine.appendChild(boite);
    S.bouton('effacer', function () { pts = []; ferme = false; fant.setAttribute('d', ''); dessiner(); });
    S.bouton('indice', function () { fant.setAttribute('d', DS.polygone(d.exemple)); fant.classList.remove('montre'); void fant.getBoundingClientRect(); fant.classList.add('montre'); });
    return { essai: { toucher: toucher } };
  };

  // ---------- reproduire une figure sur quadrillage, ou la compléter par symétrie ----------
  A.tracer = function (d, S) {
    var w = d.grille[0], h = d.grille[1], modele = [], traits = [], boite = el('div', 'scene'), svg, depart = null, glisse = null, gT, gA, ap, ox = 0, oy = 0;
    d.chemins.forEach(function (c) { for (var i = 0; i + 1 < c.length; i++) modele.push([c[i][0], c[i][1], c[i + 1][0], c[i + 1][1]]); });
    var donnes = d.miroir ? G.bouts(modele) : [], but = d.miroir ? G.bouts(G.miroir(modele, w)).filter(function (b) { return donnes.indexOf(b) < 0; }) : G.bouts(modele);
    function ligne(t, cls, parent, dx, dy) { return cree('line', { 'class': cls, x1: t[0] + (dx || 0), y1: t[1] + (dy || 0), x2: t[2] + (dx || 0), y2: t[3] + (dy || 0) }, parent); }
    function grille(dx, dy, cls) {
      var g = cree('g', { transform: 'translate(' + dx + ' ' + dy + ')', 'class': cls }, svg);
      cree('rect', { 'class': 'feuille', x: -0.5, y: -0.5, width: w + 1, height: h + 1, rx: 0.3 }, g); cree('path', { 'class': 'quadri', d: quadrillage(w, h) }, g);
      return g;
    }
    function construire() {
      var large = S.racine.clientWidth >= S.racine.clientHeight, x, y, gm, gd;
      boite.innerHTML = '';
      if (d.miroir) { svg = cree('svg', { viewBox: '-0.9 -0.9 ' + (w + 1.8) + ' ' + (h + 1.8), 'class': 'figure grande tracer' }, boite); ox = 0; oy = 0; }
      else if (large) { svg = cree('svg', { viewBox: '-0.9 -0.9 ' + (2 * w + 3.4) + ' ' + (h + 1.8), 'class': 'figure grande tracer' }, boite); ox = w + 1.6; oy = 0; }
      else { svg = cree('svg', { viewBox: '-0.9 -0.9 ' + (w + 1.8) + ' ' + (2 * h + 3.4), 'class': 'figure grande tracer' }, boite); ox = 0; oy = h + 1.6; }
      if (!d.miroir) { gm = grille(0, 0, 'modele'); modele.forEach(function (t) { ligne(t, 'trait', gm); }); }
      gd = grille(ox, oy, 'dessin');
      if (d.miroir) { modele.forEach(function (t) { ligne(t, 'trait donne', gd); }); cree('line', { 'class': 'axe', x1: w / 2, y1: -0.7, x2: w / 2, y2: h + 0.7 }, gd); }
      gT = cree('g', {}, gd); ap = cree('line', { 'class': 'apercu', visibility: 'hidden', x1: 0, y1: 0, x2: 0, y2: 0 }, gd); gA = cree('g', {}, gd);
      for (y = 0; y <= h; y++) for (x = 0; x <= w; x++) (function (x, y) {
        var g = cree('g', { 'class': 'noeud', role: 'button', tabindex: '0', 'aria-label': 'nœud, colonne ' + (x + 1) + ', ligne ' + (y + 1) }, gA);
        cree('circle', { 'class': 'pointN', cx: x, cy: y, r: 0.11 }, g); g.__n = x + ',' + y;
        g.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); choisir([x, y]); } });
      })(x, y);
      svg.addEventListener('pointerdown', bas); svg.addEventListener('pointermove', bouge); svg.addEventListener('pointerup', haut); svg.addEventListener('pointercancel', function () { glisse = null; ap.setAttribute('visibility', 'hidden'); });
      redessiner();
    }
    function redessiner(rouges) {
      gT.innerHTML = '';
      traits.forEach(function (t, i) { ligne(t, 'trait mien' + (rouges && rouges[i] ? ' faux' : ''), gT); });
      [].forEach.call(gA.querySelectorAll('.noeud'), function (g) { g.classList.toggle('depart', !!depart && g.__n === depart.join(',')); });
    }
    function ajouter(a, b) {
      if (a[0] === b[0] && a[1] === b[1]) return;
      traits.push([a[0], a[1], b[0], b[1]]); S.son.trait(); redessiner();
      var mes = G.bouts(traits).filter(function (x) { return donnes.indexOf(x) < 0; });
      if (mes.length === but.length && mes.every(function (x) { return but.indexOf(x) >= 0; })) S.reussi(d.chute || (d.miroir ? 'Bravo ! Les deux moitiés sont pareilles, comme dans un miroir.' : 'Bravo ! Ta figure est exactement la même que le modèle.'));
    }
    function choisir(n) { if (S.fini()) return; if (depart) { var a = depart; depart = null; ajouter(a, n); redessiner(); } else { depart = n; S.son.tap(); redessiner(); } }
    function local(ev) { var p = point(svg, ev); return [p[0] - ox, p[1] - oy]; }
    function noeud(p, r) { var x = Math.round(p[0]), y = Math.round(p[1]); return x >= 0 && y >= 0 && x <= w && y <= h && Math.abs(p[0] - x) < r && Math.abs(p[1] - y) < r ? [x, y] : null; }
    function bas(ev) {
      if (S.fini()) return; var p = local(ev), n = noeud(p, 0.45), i, t, dx, dy, l, k, proche = -1;
      if (n) { ev.preventDefault(); try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } glisse = { n: n, bouge: false }; return; }
      // toucher un de ses traits, loin des nœuds, l'enlève
      for (i = traits.length - 1; i >= 0 && proche < 0; i--) {
        t = traits[i]; dx = t[2] - t[0]; dy = t[3] - t[1]; l = dx * dx + dy * dy; k = Math.max(0, Math.min(1, ((p[0] - t[0]) * dx + (p[1] - t[1]) * dy) / l));
        if (Math.sqrt(Math.pow(p[0] - t[0] - k * dx, 2) + Math.pow(p[1] - t[1] - k * dy, 2)) < 0.22) proche = i;
      }
      if (proche >= 0) { traits.splice(proche, 1); depart = null; S.son.tap(); redessiner(); }
    }
    function bouge(ev) {
      if (!glisse) return; var p = local(ev);
      if (Math.abs(p[0] - glisse.n[0]) + Math.abs(p[1] - glisse.n[1]) > 0.3) glisse.bouge = true;
      if (glisse.bouge) { ap.setAttribute('x1', glisse.n[0]); ap.setAttribute('y1', glisse.n[1]); ap.setAttribute('x2', p[0]); ap.setAttribute('y2', p[1]); ap.setAttribute('visibility', 'visible'); }
    }
    function haut(ev) {
      if (!glisse) return; var g = glisse, n = noeud(local(ev), 0.5); glisse = null; ap.setAttribute('visibility', 'hidden');
      if (g.bouge && n && (n[0] !== g.n[0] || n[1] !== g.n[1])) { depart = null; ajouter(g.n, n); redessiner(); } else if (!g.bouge) choisir(g.n);
    }
    S.racine.appendChild(boite); construire();
    S.bouton('annuler', function () { traits.pop(); depart = null; redessiner(); });
    S.bouton('effacer', function () { traits = []; depart = null; redessiner(); });
    S.bouton('verifier', function () {
      var rouges = traits.map(function (t) { return G.bouts([t]).some(function (b) { return but.indexOf(b) < 0 && donnes.indexOf(b) < 0; }); }), mes = G.bouts(traits), manque = but.filter(function (b) { return mes.indexOf(b) < 0; }).length;
      redessiner(rouges);
      S.rate(rouges.some(Boolean) ? 'Les traits en rouge ne sont pas ' + (d.miroir ? 'le reflet du dessin' : 'sur le modèle') + '. Touche-les pour les enlever.' : manque ? 'C’est bien parti, mais il manque encore des traits.' : 'Trace d’abord ta figure, de point en point.');
    });
    return { redimension: construire, essai: { ajouter: ajouter, origine: function () { return [ox, oy]; }, svg: function () { return svg; } } };
  };

  window.FORMES_ACTIVITES = A;
})();
