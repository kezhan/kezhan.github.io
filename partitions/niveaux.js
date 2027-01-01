// La scène commune aux trois versions du jeu (partitions.js, partitions_a.js, partitions_base.js), chargée avant elles :
// les niveaux repliés, la langue des paroles, la pleine page qui défile seule, l'écran qui reste allumé, le clavier qui montre les touches, le son du piano.
window.Scene = (function () {
  'use strict';
  var C = window.CHANSON, doc = document, un = function (s) { return doc.querySelector(s); }, tous = function (s) { return [].slice.call(doc.querySelectorAll(s)); };
  var S = { vitesse: 1, muet: false, jouer: null, arreter: null }, feuille = un('.feuille'), calme = window.matchMedia('(prefers-reduced-motion: reduce)');
  var verrou = null, veut = false, tenu = false, ligne = null, touches = {}, ecrit = 0;
  function lire(cle) { try { return localStorage.getItem(cle); } catch (e) { return null; } }
  function garder(cle, v) { try { localStorage.setItem(cle, v); } catch (e) { /* navigation privée */ } }
  function creer(balise, classe, dans, html) { var e = doc.createElement(balise); if (balise === 'button') e.type = 'button'; e.className = classe; e.innerHTML = html || ''; dans.appendChild(e); return e; }

  // ---- les niveaux : un seul bouton, qui ouvre la liste
  var choix = un('.choix_niveau'), liste = un('.niveaux');
  function deplier(oui) { liste.hidden = !oui; choix.setAttribute('aria-expanded', String(oui)); }
  choix.addEventListener('click', function () { deplier(liste.hidden); });
  S.niveau = function (k) {
    var b = tous('.niveau')[k];
    choix.innerHTML = '<span class="rang">' + (k + 1) + '</span><span class="nom_niveau"></span><span aria-hidden="true">▾</span>';
    choix.querySelector('.nom_niveau').textContent = b.querySelector('span').textContent;
    choix.setAttribute('aria-label', 'Niveau ' + (k + 1) + ', ' + b.querySelector('span').textContent + '. Changer de niveau');
    garder('partitions-niveau', String(k)); deplier(false); dresser(k);
    doc.body.setAttribute('data-niveau', k); disposer(); bientot();
  };
  // le niveau de départ : celui de l'adresse (#n5, ou les anciens #4, #7, #7-deux), sinon le dernier joué, sinon selon le personnage
  S.depart = function () {
    var h = location.hash.slice(1), n = { '4': 1, '7': 2, '7-deux': 3, 'plus': 2, 'plus-deux': 3 }[h], g = lire('partitions-niveau');
    if (/^n\d+$/.test(h)) n = +h.slice(1) - 1;
    if (n === undefined) n = g !== null && g !== '' ? +g : lire('partitions-age') === '7' ? 2 : 0;
    return Math.max(0, Math.min(C.notes.length - 1, n || 0));
  };

  // ---- la langue des paroles : celle choisie la dernière fois, sinon celle de l'enfant s'il ne lit pas le français, sinon celle de la chanson
  function langue(l) {
    if (C.langues.indexOf(l) < 0) l = C.langues.indexOf(C.origine) < 0 ? C.langues[0] : C.origine;
    doc.documentElement.setAttribute('data-langue', l || '');
    tous('[data-langue]').forEach(function (b) { if (b.tagName === 'BUTTON') b.setAttribute('aria-pressed', String(b.getAttribute('data-langue') === l)); });
  }
  langue(lire('partitions-langue') || (window.Joueurs && Joueurs.langue && Joueurs.langue() !== 'fr' ? Joueurs.langue() : null));
  tous('.langues button').forEach(function (b) { b.addEventListener('click', function () { var l = b.getAttribute('data-langue'); garder('partitions-langue', l); langue(l); }); });

  // ---- l'écran ne se met pas en veille tant qu'on joue
  function veiller(oui) {
    veut = oui;
    if (!oui) { if (verrou) verrou.release().catch(function () {}); verrou = null; return; }
    if (verrou || !navigator.wakeLock || doc.visibilityState !== 'visible') return;
    navigator.wakeLock.request('screen').then(function (v) {
      if (!veut) { v.release(); return; }
      verrou = v; v.addEventListener('release', function () { if (verrou === v) verrou = null; });   // le système le rend quand la page est cachée
    }, function () { /* batterie faible, ou refus : l'écran suit ses réglages */ });
  }
  doc.addEventListener('visibilitychange', function () { if (veut && doc.visibilityState === 'visible') veiller(true); });
  S.veiller = function (oui) { veiller(oui || tenu); };

  // ---- la pleine page : la partition prend tout l'écran, une petite barre reste en haut
  var barre = creer('div', 'barre', doc.body, '<button class="quitter" type="button" aria-label="Arrêter et revenir">✕</button><button class="defiler" type="button"></button>' +
    '<button class="vitesse" type="button" aria-label="Vitesse"></button><span class="allume" title="L’écran reste allumé">☀️</span>');
  var jeJoue = creer('button', 'je_joue', un('.commandes'), '<span aria-hidden="true">⛶</span> Plein écran');
  un('.lancer').parentNode.insertBefore(jeJoue, un('.lancer').nextSibling);
  function plein(oui) {
    if (doc.body.classList.contains('plein') === oui) return;
    doc.body.classList.toggle('plein', oui);
    ligne = null;
    var r = doc.documentElement;
    if (oui && r.requestFullscreen && !doc.fullscreenElement) r.requestFullscreen().catch(function () { /* la feuille remplit déjà la fenêtre */ });
    if (!oui && doc.fullscreenElement) doc.exitFullscreen().catch(function () {});
    if (!oui) { feuille.scrollTop = 0; clavier.hidden = true; }
  }
  S.debut = function (quoi) {   // 'ecouter', 'atoi' ou 'rythme'
    veiller(true); ligne = null; if (window.Points) Points.commencer();
    doc.body.classList.toggle('ecoute', quoi === 'ecouter'); doc.body.classList.toggle('au-rythme', quoi === 'rythme'); bientot();
    if (quoi === 'rythme') { plein(false); return; }   // ce mode a sa propre mise en page, avec le sapin
    plein(true); clavier.hidden = quoi !== 'ecouter'; feuille.scrollTop = 0; dire();
  };
  // la musique s'arrête : en « Je joue » la page reste ouverte, sinon on revient aux commandes
  S.fin = function () { eteindre(); doc.body.classList.remove('ecoute', 'au-rythme'); bientot(); clavier.hidden = true; S.muet = false; if (!tenu) { plein(false); veiller(false); } dire(); };
  function dire() {
    var b = un('.defiler'), joue = doc.body.classList.contains('ecoute');
    b.textContent = joue ? '■ Arrêter' : '▶ Défiler tout seul'; b.hidden = !joue && !tenu;
    un('.vitesse').textContent = { 1: '🐇 100 %', 0.75: '🚶 75 %', 0.5: '🐢 50 %' }[S.vitesse]; un('.vitesse').hidden = b.hidden;
  }
  jeJoue.addEventListener('click', function () { S.arreter(); tenu = true; plein(true); veiller(true); dire(); });
  un('.quitter').addEventListener('click', function () { tenu = false; S.arreter(); S.fin(); });
  un('.defiler').addEventListener('click', function () { if (doc.body.classList.contains('ecoute')) S.arreter(); else { S.muet = true; S.jouer(); } });
  un('.vitesse').addEventListener('click', function () {
    var joue = doc.body.classList.contains('ecoute'), muet = S.muet;
    S.vitesse = { 1: 0.75, 0.75: 0.5, 0.5: 1 }[S.vitesse];
    if (joue) { var t = tenu; tenu = true; S.arreter(); tenu = t; S.muet = muet; S.jouer(); }
    dire();
  });
  doc.addEventListener('keydown', function (e) { if (e.key === 'Escape' && doc.body.classList.contains('plein')) un('.quitter').click(); });

  // la ligne en cours vient d'elle-même en haut de la feuille
  S.suivre = function (tete) {
    if (!feuille.classList.contains('defile') || !tete) return;
    var svg = tete.closest('svg'), r = tete.getBoundingClientRect(), pas = svg.getScreenCTM().a, guide = un('.guide'), haut = guide.hidden ? 0 : guide.offsetHeight;
    var y = r.top + feuille.scrollTop - feuille.getBoundingClientRect().top;
    if (ligne !== null && Math.abs(y - ligne) < 15 * pas && r.top > feuille.getBoundingClientRect().top + haut && r.bottom < feuille.getBoundingClientRect().bottom - 8 * pas) return;
    ligne = y;
    feuille.scrollTo({ top: Math.max(0, y - haut - 13 * pas), behavior: calme.matches ? 'auto' : 'smooth' });
  };

  // ---- « Premières notes » : la gravure tient sur une ou deux lignes minuscules. On la recoupe aux barres de mesure en grandes lignes qui
  // remplissent la feuille. Rien n'est redessiné : chaque note garde son dessin et son numéro, les mesures sont seulement posées ailleurs.
  var P = { page: un('.page[data-niveau="0"]'), mesures: null }, SVG = 'http://www.w3.org/2000/svg';
  function lieu(e) {   // où commence un dessin, dans l'unité de la gravure : l'espace entre deux lignes de la portée
    var g = /^translate/.test(e.getAttribute('transform') || '') ? e : e.querySelector('[transform^="translate"]'), t = g.getAttribute('transform').match(/-?[\d.]+/g), f = g.firstElementChild, x = +t[0];
    if (f && f.tagName === 'rect') x += +f.getAttribute('x');
    if (f && f.tagName === 'polygon') x += Math.min.apply(null, f.getAttribute('points').trim().split(/[\s,]+/).filter(function (_, i) { return i % 2 === 0; }).map(Number));
    return { e: e, f: f, x: x, y: +t[1] };
  }
  function boite(classe, dans) { var g = doc.createElementNS(SVG, 'g'); if (classe) g.setAttribute('class', classe); dans.appendChild(g); return g; }
  var regleMots = doc.createElement('canvas').getContext('2d'); regleMots.font = '100px serif';
  function mot(o) { return regleMots.measureText(o.e.textContent.trim()).width * +(o.e.querySelector('text') || o.e).getAttribute('font-size') / 100; }   // la largeur d'un mot
  // une mesure en colonnes : une note (ou un silence) avec tout ce qu'elle porte, ou un groupe de notes sous la même barre. Rapprocher ou écarter les
  // colonnes ne change aucun dessin. m.serre : jusqu'où les rapprocher sans que les mots se touchent, dans aucune langue.
  function colonnes(m) {
    var tetes = m.l.filter(function (o) { return o.c === 'tete'; }), c = tetes.map(function (o) { return { x: o.x, a: o.x, b: o.x, l: [], mots: {} }; });
    m.l.forEach(function (o) { if (!o.c && o.f && o.f.tagName === 'use' && Math.abs(o.y - m.y) < 2.1 && o.e !== o.f && tetes.every(function (t) { return Math.abs(t.x - o.x) > 2.6; })) c.push({ x: o.x, a: o.x, b: o.x, l: [], mots: {} }); });
    m.l.forEach(function (o) {   // les barres qui relient les croches
      if (!o.f || o.f.tagName !== 'polygon') return;
      var p = o.f.getAttribute('points').trim().split(/[\s,]+/).filter(function (_, i) { return i % 2 === 0; }).map(Number), b = o.x + Math.max.apply(null, p) - Math.min.apply(null, p), dans = c.filter(function (q) { return q.b > o.x - 2.2 && q.a < b + 0.4; });
      if (dans.length < 2) return;
      var un1 = { l: [], mots: {}, a: Math.min.apply(null, dans.map(function (q) { return q.a; })), b: Math.max.apply(null, dans.map(function (q) { return q.b; })) }; un1.x = un1.a;
      c = c.filter(function (q) { return dans.indexOf(q) < 0; }).concat(un1);
    });
    c.push({ x: m.fin - 0.19, a: m.fin - 0.19, b: m.fin, l: [], mots: {}, barre: true }); c.sort(function (a, b) { return a.x - b.x; });
    function loin(q, x) { return x < q.a ? q.a - x : x > q.b ? x - q.b : 0; }
    m.l.forEach(function (o) {
      var a = o; while (a.avec) a = a.avec;
      var barre = !a.c && a.f && a.f.tagName === 'rect' && +a.f.getAttribute('height') === 4, q = barre ? c[c.length - 1] : c.filter(function (z) { return !z.barre; }).sort(function (y, z) { return loin(y, a.x) - loin(z, a.x); })[0] || c[0];
      q.l.push(o);
      if (o.c === 'par') { var l = o.e.getAttribute('lang'), g = q.mots[l] = q.mots[l] || [q.a, q.b + 1.3]; g[0] = Math.min(g[0], o.x); g[1] = Math.max(g[1], o.x + mot(o)); }
    });
    m.serre = 0.55;
    c.forEach(function (q, i) {   // la place qu'il faut entre deux colonnes, comparée à celle qu'il y a
      var s = c[i + 1]; if (!s || s.x - q.x < 0.5) return;
      var faut = q.b - q.x + (s.barre ? 2.2 : 4);
      Object.keys(q.mots).forEach(function (l) { faut = Math.max(faut, q.mots[l][1] - q.x + (s.barre ? -0.6 : 0.5 + s.x - (s.mots[l] ? s.mots[l][0] : s.a - 0.5))); });
      m.serre = Math.max(m.serre, Math.min(1, faut / (s.x - q.x)));
    });
    m.colonnes = c;
  }
  function decouper() {
    var svg = P.page && P.page.querySelector('svg'), l, ys, centres = [], bas = [], parole = 0, ecart, k;
    if (!svg || tous('.page[data-niveau="0"]').length > 1) return false;
    l = [].map.call(svg.children, lieu);
    var lignes = l.filter(function (o) { return o.f && o.f.tagName === 'line' && +o.f.getAttribute('x2') > 20; });
    ys = lignes.map(function (o) { return o.y; }).sort(function (a, b) { return a - b; });
    if (!ys.length || ys.length % 5) return false;
    for (k = 2; k < ys.length; k += 5) centres.push(ys[k]);
    l = l.filter(function (o) { return lignes.indexOf(o) < 0; });
    var tetes = {};
    l.forEach(function (o) { o.c = o.e.getAttribute('class') || ''; if (o.c === 'tete') tetes[o.e.getAttribute('data-n')] = o; });
    centres.forEach(function (y, i) { bas[i] = i + 1 < centres.length ? Math.max.apply(null, l.filter(function (o) { return o.c === 'par' && o.y > y && o.y < centres[i + 1]; }).map(function (o) { return o.y; }).concat((y + centres[i + 1]) / 2)) + 0.6 : 1e4; });
    // le nom et les paroles vont avec leur note, même quand le mot commence avant la barre
    l.forEach(function (o) {
      if (o.c === 'nom') o.avec = tetes[o.e.getAttribute('data-n')];
      if (o.c !== 'par') return;
      var m = o.x + mot(o) / 2 - 0.65; o.avec = Object.keys(tetes).map(function (n) { return tetes[n]; }).filter(function (t) { return o.y > t.y && o.y - t.y < 14; }).sort(function (a, b) { return Math.abs(a.x - m) - Math.abs(b.x - m); })[0];
    });
    var mesures = [], cle = [], chiffres = [], dessus = 0;
    centres.forEach(function (y, i) {
      var ici = l.filter(function (o) { return o.y <= bas[i] && (!i || o.y > bas[i - 1]); }), signes = ici.filter(function (o) { return !o.c && o.f && o.f.tagName === 'use'; }).sort(function (a, b) { return a.x - b.x; });
      var barres = ici.filter(function (o) { return !o.c && o.f && o.f.tagName === 'rect' && +o.f.getAttribute('height') === 4 && +o.f.getAttribute('width') < 0.7; }).sort(function (a, b) { return a.x - b.x; }), fins = [], tete = [];
      if (!i) {   // la clé, l'armure, puis les deux chiffres l'un sur l'autre
        for (k = 1; k < signes.length - 1; k++) if (Math.abs(signes[k].x - signes[k + 1].x) < 0.6 && Math.abs(Math.abs(signes[k].y - signes[k + 1].y) - 2) < 0.2) break;
        if (k >= signes.length - 1) return;
        cle = signes.slice(0, k); chiffres = signes.slice(k, k + 2); tete = signes.slice(0, k + 2); P.x0 = cle[0].x;
      } else tete = signes.slice(0, cle.length);
      ici = ici.filter(function (o) { return tete.indexOf(o) < 0; });
      barres.forEach(function (b) { var d = fins[fins.length - 1]; if (d && b.x - d.x < 1) d.fin = b.x + +b.f.getAttribute('width'); else fins.push({ x: b.x, fin: b.x + 0.19 }); });
      var debut = mesures.length; fins.forEach(function () { mesures.push({ l: [], notes: 0 }); });
      ici.forEach(function (o) {
        var x = o; while (x.avec) x = x.avec;
        for (var j = 0; j < fins.length - 1 && x.x > fins[j].fin - 0.05; j++) { /* la mesure où tombe ce dessin */ }
        var m = mesures[debut + j]; if (!m) return; m.l.push(o); if (o.c === 'tete') m.notes++;
        if (o.c === 'par') parole = Math.max(parole, o.y - y); else if (o.c !== 'nom' && !o.c) dessus = Math.min(dessus, o.y - y);
      });
      fins.forEach(function (f, j) { var m = mesures[debut + j]; m.y = y; m.parole = Math.max.apply(null, ici.filter(function (o) { return o.c === 'par'; }).map(function (o) { return o.y - y; })); m.fin = f.fin; m.debut = Math.min.apply(null, m.l.filter(function (o) { return !/nom|par/.test(o.c); }).map(function (o) { return o.x; })); m.large = m.fin - m.debut; colonnes(m); });
    });
    // entre deux mesures : 1,7, ou plus quand le dernier mot et le premier se toucheraient par-dessus la barre
    mesures.forEach(function (m, i) {
      var s = mesures[i + 1], c = m.colonnes, a, d; m.apres = 1.7; if (!s) return;
      a = c[c.length - 2]; d = s.colonnes[0]; if (!a || !d) return;
      Object.keys(a.mots).forEach(function (l) { if (d.mots[l]) m.apres = Math.max(m.apres, a.mots[l][1] - a.x - (c[c.length - 1].x - a.x) * m.serre - (m.fin - c[c.length - 1].x) + s.debut - d.mots[l][0] + 0.5); });
    });
    if (!chiffres.length || mesures.some(function (m) { return !m.l.length; })) return false;
    P.haut = -dessus + 1.9; P.bas = parole + 1; P.y0 = centres[0];
    P.cle = cle; P.chiffres = chiffres; P.marge = chiffres[0].x - P.x0; P.entree = P.marge + 3.6;
    var garde = boite('', svg); garde.setAttribute('visibility', 'hidden'); garde.style.display = 'none';
    lignes.concat(l.filter(function (o) { return cle.indexOf(o) >= 0 || chiffres.indexOf(o) >= 0; })).forEach(function (o) { garde.appendChild(o.e); });
    P.lignes = boite('lignes', svg);
    mesures.forEach(function (m) { m.g = boite('mesure', svg); m.colonnes.forEach(function (q) { q.g = boite('', m.g); var mots = boite('', q.g);
        mots.setAttribute('transform', 'translate(0 ' + (parole - m.parole).toFixed(2) + ')');   // d'une ligne gravée à l'autre, les paroles n'étaient pas à la même hauteur
        q.l.forEach(function (o) { (/nom|par/.test(o.c) ? mots : q.g).appendChild(o.e); }); }); });
    // ce qui n'a pas trouvé sa mesure (la clé de la deuxième ligne) ne sert plus
    [].slice.call(svg.children).forEach(function (e) { if (e !== garde && e !== P.lignes && e.getAttribute('class') !== 'mesure') garde.appendChild(e); });
    P.svg = svg; P.page.cadree = true; P.mesures = mesures;
    return true;
  }
  function rangees(L, H) {   // la meilleure coupe : celle qui donne les plus grosses notes, puis la plus régulière
    var n = P.mesures.length, mieux = null, c, k, r, i, hr = P.haut + P.bas + P.air;
    for (c = 0; c < 1 << (n - 1); c++) {
      r = [[0]]; for (k = 1; k < n; k++) if (c >> (k - 1) & 1) r.push([k]); else r[r.length - 1].push(k);
      var larges = r.map(function (q, j) { return (j ? P.marge : P.entree) + 1.5 + q.reduce(function (a, m) { return a + P.mesures[m].large * P.mesures[m].serre + P.mesures[m].apres; }, 0); });
      var grand = Math.max.apply(null, larges), petit = Math.min.apply(null, larges), e = Math.min(26, L / (grand + 1.5), H / (r.length * hr));
      var note = e * (0.86 + 0.14 * petit / grand); for (i = 0; i < r.length; i++) if (r.length > 1 && r[i].reduce(function (a, m) { return a + P.mesures[m].notes; }, 0) < 2) note *= 0.9;
      if (!mieux || note > mieux.note + 1e-6) mieux = { note: note, r: r, larges: larges, e: e, grand: grand };
    }
    return mieux;
  }
  function disposer() {
    if (doc.body.getAttribute('data-niveau') !== '0' || P.mesures === false) return;
    if (!P.mesures && !decouper()) { P.mesures = false; return; }
    var st = getComputedStyle(feuille), pad = parseFloat(st.paddingTop) + parseFloat(st.paddingBottom), L = feuille.clientWidth - parseFloat(st.paddingLeft) - parseFloat(st.paddingRight), H, guide = un('.guide'), foret = un('.foret');
    if (doc.body.classList.contains('plein') || couche.matches) H = feuille.clientHeight - pad;
    else { H = window.innerHeight - feuille.getBoundingClientRect().top - window.scrollY - pad - 12; if (foret && !foret.hidden) H -= foret.offsetHeight + 12; }
    if (!guide.hidden) H -= guide.offsetHeight + 8;
    piano.style.height = ''; if (piano.offsetHeight) H -= piano.offsetHeight + 10;
    H = Math.max(H - 2, 150); P.air = doc.body.classList.contains('au-rythme') ? 4 : 1.6;
    var c = rangees(L, H), h = P.haut + P.bas, k = c.r.length, reste = Math.min(piano.offsetHeight * 0.8, H - k * (h + 3) * c.e);
    if (reste > 12) { piano.style.height = Math.round(piano.offsetHeight + reste) + 'px'; H -= Math.round(reste); }   // la place qui reste va d'abord au piano
    var vue = [L / c.e, H / c.e], pas = Math.min(vue[1] / k, h * 1.45), y = (vue[1] - pas * k) / 2 + (pas - h) * (P.air > 2 ? 0.85 : 0.5) + P.haut,   // en rythme, la balle rebondit au-dessus de la ligne
        large = Math.min(vue[0] - 1.5, c.grand * 1.6), x0 = (vue[0] - large) / 2, bout = large;
    P.lignes.textContent = '';
    c.r.forEach(function (q, j) {
      var cy = y + j * pas, x = x0 + (j ? P.marge : P.entree) + 1.5, t = boite('', P.lignes), i, ligne, fin = 0;
      // chaque ligne s'étire pour finir au bord, sans jamais trop écarter les notes
      var fixe = x - x0 + q.reduce(function (a, m, i) { return a + (i < q.length - 1 ? P.mesures[m].apres : 0); }, 0), souple = q.reduce(function (a, m) { return a + P.mesures[m].large * P.mesures[m].serre; }, 0), tire = Math.max(1, Math.min(1.9, (bout - fixe) / souple));
      q.forEach(function (m) { m = P.mesures[m]; var f = m.serre * tire; m.colonnes.forEach(function (z) { z.g.setAttribute('transform', 'translate(' + ((f - 1) * (z.x - m.debut)).toFixed(2) + ' 0)'); }); m.g.setAttribute('transform', 'translate(' + (x - m.debut).toFixed(2) + ' ' + (cy - m.y).toFixed(2) + ')'); x += (m.colonnes[m.colonnes.length - 1].x - m.debut) * f + m.fin - m.colonnes[m.colonnes.length - 1].x + m.apres; fin = m.apres; });
      for (i = -2; i < 3; i++) { ligne = t.appendChild(doc.createElementNS(SVG, 'line')); [['x1', x0], ['x2', x - fin], ['y1', cy + i], ['y2', cy + i], ['stroke', 'currentColor'], ['stroke-width', 0.1]].forEach(function (a) { ligne.setAttribute(a[0], typeof a[1] === 'number' ? +a[1].toFixed(2) : a[1]); }); }
      var signes = boite('', t); signes.setAttribute('transform', 'translate(' + (x0 + 0.5 - P.x0).toFixed(2) + ' ' + (cy - P.y0).toFixed(2) + ')');
      P.cle.concat(j ? [] : P.chiffres).forEach(function (o) { signes.appendChild(o.e.cloneNode(true)); });
    });
    P.svg.setAttribute('viewBox', '0 0 ' + vue[0].toFixed(2) + ' ' + vue[1].toFixed(2));
    window.dispatchEvent(new Event('dispose'));
  }
  var couche = window.matchMedia('(orientation: landscape) and (min-width: 820px)'), prevu = 0;
  function bientot() { if (!prevu) prevu = requestAnimationFrame(function () { prevu = 0; disposer(); }); }

  // le piano sous les premières notes : où poser les doigts, avec les couleurs de la partition. Au repos, une touche s'entend ; pendant une partie, elle montre seulement.
  var piano = creer('div', 'piano', feuille), oreillette = null;
  piano.setAttribute('role', 'group'); piano.setAttribute('aria-label', 'Le piano');
  (function () {
    var NOMS = ['do', 'do dièse', 'ré', 'mi bémol', 'mi', 'fa', 'fa dièse', 'sol', 'la bémol', 'la', 'si bémol', 'si'], NOIRE = [1, 3, 6, 8, 10], teintes = {}, h = C.notes[0].map(function (n) { return n[2]; }), a = Math.min.apply(null, h), b = Math.max.apply(null, h), m, x = 0, blanches = '', noires = '';
    C.notes[0].forEach(function (n, j) { var t = un('.tete[data-c="0"][data-n="' + j + '"]'); if (t) teintes[n[2]] = t.getAttribute('color'); });
    if (b - a + a % 12 > 14) a -= NOIRE.indexOf(a % 12) < 0 ? 0 : 1; else a -= a % 12;
    b = Math.max(b, a + 12); if (NOIRE.indexOf(b % 12) >= 0) b++;
    function touche(k, noire) { return '<button type="button" data-m="' + k + '" class="' + (noire ? 'noire' : 'blanche') + (teintes[k] ? ' jouee' : '') + '" style="--x:' + x + (teintes[k] ? ';--c:' + teintes[k] : '') + '" aria-label="' + NOMS[k % 12] + '">' + (teintes[k] ? '<span>' + (noire ? '' : NOMS[k % 12]) + '</span>' : '') + '</button>'; }
    for (m = a; m <= b; m++) if (NOIRE.indexOf(m % 12) < 0) { blanches += touche(m, false); x++; } else noires += touche(m, true);
    piano.style.setProperty('--n', x); piano.innerHTML = blanches + noires;
  })();
  piano.addEventListener('click', function (e) {
    var t = e.target.closest('button'), AC = window.AudioContext || window.webkitAudioContext;
    if (!t || !AC || doc.body.classList.contains('plein') || doc.body.classList.contains('au-rythme')) return;
    if (!oreillette) { oreillette = new AC(); oreillette.sortie = S.sortie(oreillette); }
    oreillette.resume(); S.son(oreillette, oreillette.sortie, [0, 0.5, +t.getAttribute('data-m'), 0], oreillette.currentTime + 0.01);
    t.classList.remove('sonne'); void t.offsetWidth; t.classList.add('sonne');
  });

  // ---- le clavier : les touches s'enfoncent, une couleur par main
  var clavier = creer('div', 'clavier', doc.body); clavier.setAttribute('aria-hidden', 'true'); clavier.hidden = true;
  function dresser(k) {
    var h = C.notes[k].map(function (n) { return n[2]; }), a = Math.min.apply(null, h), b = Math.max.apply(null, h), m, x = 0, noires = '', blanches = '', NOIRE = [1, 3, 6, 8, 10];
    a -= a % 12; b += 11 - b % 12;
    if (b - a < 23) b = a + 23;
    for (m = a; m <= b; m++) {
      if (NOIRE.indexOf(m % 12) < 0) blanches += '<i data-m="' + m + '">' + (m % 12 ? '' : 'do') + '</i>', x++;
      else noires += '<b data-m="' + m + '" style="--x:' + x + '"></b>';
    }
    clavier.style.setProperty('--n', x); clavier.innerHTML = blanches + noires; touches = {};
    [].forEach.call(clavier.children, function (t) { touches[t.getAttribute('data-m')] = t; });
  }
  S.touche = function (n, etat) {
    var t = touches[n[2]], p = !n[3] && piano.querySelector('[data-m="' + n[2] + '"]');
    if (p) p.classList.toggle('ici', etat === 'active' || etat === 'prete');
    if (!t || clavier.hidden) return;
    if (etat === 'active') { t.className = ''; void t.offsetWidth; t.className = n[3] ? 'gauche' : 'droite'; t.jusqua = n[0] + n[1]; }
    else if (t.jusqua === undefined || t.jusqua <= n[0] + n[1] + 0.01) t.className = '';
  };
  function eteindre() { Object.keys(touches).forEach(function (m) { touches[m].className = ''; }); [].forEach.call(piano.children, function (t) { t.classList.remove('ici', 'sonne'); }); }

  // ---- le son : une corde frappée, qui s'éteint plus vite dans l'aigu ; la main gauche est plus douce
  S.sortie = function (ctx) {
    var g = ctx.createGain(), c = ctx.createDynamicsCompressor();
    g.gain.value = S.muet ? 0 : 0.8; g.connect(c); c.connect(ctx.destination);
    var im = new Float32Array(9); [0, 1, 0.42, 0.24, 0.16, 0.08, 0.05, 0.02, 0.02].forEach(function (v, i) { im[i] = v; });
    g.onde = ctx.createPeriodicWave(new Float32Array(9), im);
    return g;
  };
  S.son = function (ctx, sortie, n, t) {
    var o = ctx.createOscillator(), g = ctx.createGain(), d = Math.max(n[4] || n[1], 0.12) / S.vitesse, fort = n[3] ? 0.15 : 0.27, vie = Math.max(0.5, 3.2 - (n[2] - 36) * 0.04);
    o.setPeriodicWave(sortie.onde); o.frequency.value = 440 * Math.pow(2, (n[2] - 69) / 12);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(fort, t + 0.006); g.gain.setTargetAtTime(0, t + 0.006, vie / 2.2); g.gain.setTargetAtTime(0, t + d, 0.07);
    o.connect(g); g.connect(sortie); o.start(t); o.stop(t + d + 0.5);
  };
  window.addEventListener('resize', bientot);
  if (window.ResizeObserver) { var veilleur = new ResizeObserver(bientot); veilleur.observe(un('.guide')); veilleur.observe(un('.commandes')); }
  if (doc.fonts && doc.fonts.ready) doc.fonts.ready.then(bientot);
  dire();
  return S;
})();
