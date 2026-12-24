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
  };
  // le niveau de départ : celui de l'adresse (#n5, ou les anciens #4, #7, #7-deux), sinon le dernier joué, sinon selon le personnage
  S.depart = function () {
    var h = location.hash.slice(1), n = { '4': 1, '7': 2, '7-deux': 3, 'plus': 2, 'plus-deux': 3 }[h], g = lire('partitions-niveau');
    if (/^n\d+$/.test(h)) n = +h.slice(1) - 1;
    if (n === undefined) n = g !== null && g !== '' ? +g : lire('partitions-age') === '7' ? 2 : 0;
    return Math.max(0, Math.min(C.notes.length - 1, n || 0));
  };

  // ---- la langue des paroles : celle choisie la dernière fois, sinon celle de la chanson
  function langue(l) {
    if (C.langues.indexOf(l) < 0) l = C.langues.indexOf(C.origine) < 0 ? C.langues[0] : C.origine;
    doc.documentElement.setAttribute('data-langue', l || '');
    tous('[data-langue]').forEach(function (b) { if (b.tagName === 'BUTTON') b.setAttribute('aria-pressed', String(b.getAttribute('data-langue') === l)); });
  }
  langue(lire('partitions-langue'));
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
    doc.body.classList.toggle('ecoute', quoi === 'ecouter');
    if (quoi === 'rythme') { plein(false); return; }   // ce mode a sa propre mise en page, avec le sapin
    plein(true); clavier.hidden = quoi !== 'ecouter'; feuille.scrollTop = 0; dire();
  };
  // la musique s'arrête : en « Je joue » la page reste ouverte, sinon on revient aux commandes
  S.fin = function () { eteindre(); doc.body.classList.remove('ecoute'); clavier.hidden = true; S.muet = false; if (!tenu) { plein(false); veiller(false); } dire(); };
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
    var t = touches[n[2]];
    if (!t || clavier.hidden) return;
    if (etat === 'active') { t.className = ''; void t.offsetWidth; t.className = n[3] ? 'gauche' : 'droite'; t.jusqua = n[0] + n[1]; }
    else if (t.jusqua === undefined || t.jusqua <= n[0] + n[1] + 0.01) t.className = '';
  };
  function eteindre() { Object.keys(touches).forEach(function (m) { touches[m].className = ''; }); }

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
  dire();
  return S;
})();
