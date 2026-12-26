// La ferme des quatre saisons : le déroulement du jeu. Les dessins sont dans dessins.js, les missions dans missions.js.
(function () {
  'use strict';
  var D = window.Dessins, MI = window.Missions, NOMS = MI.NOMS;
  function $(s) { return document.querySelector(s); }
  // jamais de « ? », « ! » ou « : » seul en début de ligne : l'espace qui les précède devient insécable
  function typo(s) { return String(s).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function tous(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');

  /* ───────────── mémoire ───────────── */
  var CLE = 'ferme-quatre-saisons-1', mem = { son: true, faits: { 4: {}, 7: {}, 9: {} } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    // une sauvegarde abîmée (autre chose qu'un objet par âge) ne doit pas bloquer la fin d'une mission
    var bon = function (o) { return o && typeof o === 'object' && !Array.isArray(o) ? o : {}; };
    if (lu && typeof lu === 'object' && lu.faits) { mem.son = lu.son !== false; mem.faits[4] = bon(lu.faits[4]); mem.faits[7] = bon(lu.faits[7]); mem.faits[9] = bon(lu.faits[9]); }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  /* ───────────── sons (WebAudio) et voix ───────────── */
  var ac = null;
  function note(f, quand, duree, forme, vol) {
    if (!mem.son) return;
    try {
      if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)();
      if (ac.state === 'suspended') ac.resume();
      var o = ac.createOscillator(), g = ac.createGain(), t = ac.currentTime + (quand || 0);
      o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(ac.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { ac = null; }
  }
  var son = {
    clic: function () { note(520, 0, 0.08, 'triangle', 0.1); },
    pose: function () { note(330, 0, 0.12, 'triangle', 0.12); },
    bon: function () { note(523, 0, 0.16, 'triangle'); note(659, 0.1, 0.16, 'triangle'); note(784, 0.2, 0.28, 'triangle'); },
    aide: function () { note(300, 0, 0.2, 'sine', 0.13); note(250, 0.16, 0.28, 'sine', 0.13); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047].forEach(function (f, i) { note(f, i * 0.13, 0.3, 'triangle', 0.15); }); }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(texte) {
    if (!mem.son || !window.speechSynthesis || !texte) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(texte.replace(/→/g, ', flèche, '));
      u.lang = 'fr-FR'; u.rate = 0.92; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : le texte reste à l'écran */ }
  }

  /* ───────────── état, minuteries, écrans ───────────── */
  var etat = { ecran: 'accueil', age: 0, mission: null, file: [], acquis: 0, tour: null, source: null, rate: false, fautes: 0, question: '', verrou: false, attend: null, dit: '' };
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); etat.verrou = false; etat.attend = null; }
  function montrer(nom) {
    etat.ecran = nom; document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fin'].forEach(function (s) { $('#' + s).hidden = s !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'carte' ? 'Revenir à l’accueil' : 'Revenir aux missions');
    $('#progres').hidden = nom !== 'jeu'; $('#redire').hidden = nom !== 'jeu' && nom !== 'carte';
  }
  function decor(saison) { document.body.dataset.saison = saison; $('#decor').innerHTML = D.collines(saison); }

  /* ───────────── accueil et carte des missions ───────────── */
  function accueil() {
    toutArreter(); document.body.dataset.age = ''; document.body.dataset.saison = 'ete'; $('#decor').innerHTML = '';
    montrer('accueil');
  }
  function nbFaits(age) { return MI[age].filter(function (m) { return mem.faits[age][m.id]; }).length; }
  /* le niveau de l'enfant (joueurs.js) : la série proposée, et les missions ouvertes d'avance */
  var JR = window.Joueurs, NIVEAUX = { 4: [3, 3.4, 3.8, 4.2, 4.5, 4.8, 5.2, 5.6], 7: [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.2, 8.6], 9: [8.8, 9, 9.3, 9.6, 10, 10.5, 11, 11.6, 12.3] }, avances = {}, loin = 0;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return nbFaits(a) >= MI[a].length; }
  function serieDe(porte) { return porte === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && nbFaits(9) > 0) ? 9 : porte; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(MI[a].length - 1, (avances[porte] || 0) - (a === 9 ? MI[7].length : 0)));
  }
  function carte(age) {
    toutArreter();
    etat.age = age; etat.mission = null; document.body.dataset.age = age; decor(MI.SAISONS[nbFaits(age) % 4]);
    var faits = nbFaits(age), liste = MI[age], prochaine = -1;
    loin = dAvance(age); document.body.dataset.serie = age;
    liste.forEach(function (m, i) { if (prochaine < 0 && i >= loin && !mem.faits[age][m.id]) prochaine = i; });
    if (prochaine < 0) liste.forEach(function (m, i) { if (prochaine < 0 && !mem.faits[age][m.id]) prochaine = i; });
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || nbFaits(9) > 0 || cran() >= 8.8);
    $('#carteTitre').textContent = typo(faits === liste.length ? 'Toute la ferme te dit bravo !' : 'Les missions de la ferme');
    etat.dit = faits === liste.length ? 'Tu as gagné toutes les étoiles. Tu peux rejouer la mission que tu veux.' : (age === 4 ? 'Touche une image pour choisir une mission.' : 'Chaque mission réussie te donne une étoile. Il en faut ' + liste.length + ' !');
    $('#carteTexte').textContent = typo(etat.dit);
    $('#missions').innerHTML = liste.map(function (m, i) {
      var fait = !!mem.faits[age][m.id], ouvert = fait || i <= Math.max(loin, faits) || i === prochaine;
      return '<li><button type="button" class="tuile' + (fait ? ' faite' : '') + (i === prochaine ? ' prochaine' : '') + '" data-i="' + i + '"' + (ouvert ? '' : ' disabled') + ' aria-label="Mission ' + (i + 1) + ' : ' + m.titre
        + (fait ? ', réussie' : ouvert ? '' : ', pas encore ouverte') + '"><i class="num">' + (i + 1) + '</i>' + D.svg(m.icone, 'ic') + '<span>' + typo(m.titre) + '</span>' + (fait ? D.svg('etoile', 'medaille') : ouvert ? '' : D.svg('cadenas', 'verrou')) + '</button></li>';
    }).join('');
    $('#compte').innerHTML = D.svg('etoile') + '<b>' + faits + ' / ' + liste.length + '</b>';
    montrer('carte');
    if (age === 4) plusTard(function () { dire(etat.dit); }, 350);
  }

  /* ───────────── une mission ───────────── */
  function preparer(m) { var l = m.manches(); return m.ordonne ? l.slice() : MI.melange(l); }
  function lancer(i) {
    toutArreter();
    var m = MI[etat.age][i];
    etat.mission = m; etat.indice = i; etat.file = preparer(m); etat.acquis = 0; etat.rates = 0; etat.tour = null;
    decor(m.saison); $('#scene').innerHTML = '';
    $('#progres').innerHTML = new Array(m.but + 1).join('<li>' + D.svg('etoile') + '</li>');
    $('#progres').setAttribute('aria-label', 'Réussites du premier coup : 0 sur ' + m.but);
    montrer('jeu'); suivante();
  }
  function majProgres(pop) {
    tous('#progres li').forEach(function (li, k) { li.classList.toggle('fait', k < etat.acquis); li.classList.toggle('pop', !!pop && k === etat.acquis - 1); });
    $('#progres').setAttribute('aria-label', 'Réussites du premier coup : ' + etat.acquis + ' sur ' + etat.mission.but);
  }
  function suivante() {
    etat.attend = null; $('#suite').hidden = true;
    if (etat.acquis >= etat.mission.but) return gagner();
    if (!etat.file.length) etat.file = preparer(etat.mission);
    var src = etat.file.shift();
    if (etat.source === src && etat.file.length) { etat.file.push(src); src = etat.file.shift(); }
    etat.source = src; etat.tour = src.gen ? src.gen() : src; etat.rate = false; etat.fautes = 0; etat.verrou = false;
    bulle(etat.tour.texte, '', '');
    ({ choix: poserChoix, tri: poserTri, ordre: poserOrdre, calcul: poserCalcul })[etat.tour.type](etat.tour);
    etat.dit = etat.question = etat.age === 4 ? aVoixHaute(etat.tour) : etat.tour.texte;
    if (etat.age === 4) plusTard(function () { dire(etat.question); }, 250);
  }
  // à 4 ans, on ne lit pas : la voix dit la consigne et le nom de chaque carte (sauf « Où est la vache ? », où ce serait répondre)
  function aVoixHaute(t) {
    var l = t.type === 'tri' ? etat.mission.bacs.map(function (b) { return b.nom; }) : t.muet ? [] : tous(t.type === 'ordre' ? '#scene .etape' : '#scene .carte').map(function (b) { return NOMS[b.dataset.v] || b.dataset.v; });
    if (!l.length) return t.texte;
    var fin = l.pop(), lien = t.type === 'ordre' ? ' et ' : ' ou ', s = l.join(', ') + lien + fin;
    return t.texte + ' ' + s.charAt(0).toUpperCase() + s.slice(1) + (t.type === 'ordre' ? '.' : ' ?');
  }
  function bulle(consigne, aide, genre) {
    if (consigne !== null) $('#consigne').textContent = typo(consigne);
    var a = $('#aide'); a.textContent = typo(aide || ''); a.className = genre || ''; a.hidden = !aide;
    etat.dit = (aide ? aide : $('#consigne').textContent);
    var p = $('#bulle'); p.classList.remove('parle'); void p.offsetWidth; p.classList.add('parle');
  }
  function secoue(el) { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); }
  function erreur(el, texte) {
    etat.rate = true; etat.fautes++; son.aide(); if (el) secoue(el);
    bulle(null, texte, 'astuce'); if (etat.age === 4) dire(texte);
    etat.dit = texte + ' ' + etat.question;   // « réécouter » redit l'aide et la consigne
  }
  function reussi(el) {
    var t = etat.tour, propre = !etat.rate, m = etat.mission;
    etat.verrou = true;
    if (propre) { etat.acquis++; son.bon(); majProgres(true); if (el) eclats(el); } else { etat.file.push(etat.source); son.pose(); etat.rates++; }
    var texte = t.fait + (propre ? '' : (etat.age === 4 ? ' On la refera tout à l’heure.' : ' Cette question reviendra : tu pourras gagner son étoile.'));
    bulle(null, texte, propre ? 'bon' : 'astuce');
    if (etat.age === 4) dire(t.fait);
    var auto = etat.age === 4 || (t.type === 'tri' && propre);
    var s = $('#suite'); s.hidden = false; s.textContent = etat.acquis >= m.but ? 'Bravo !' : 'Continuer';
    etat.attend = suivante;
    if (auto) plusTard(function () { if (etat.attend) suivante(); }, etat.age === 4 ? Math.max(2600, t.fait.length * 75) : 2200);
    else s.focus({ preventScroll: true });
  }

  /* ───────────── glisser un objet vers une cible ───────────── */
  function glisser(el, lacher) {
    el.addEventListener('pointerdown', function (e) {
      if (etat.verrou || e.button > 0) return;
      var x0 = e.clientX, y0 = e.clientY, bouge = false, vise = null;
      try { el.setPointerCapture(e.pointerId); } catch (err) { /* rien */ }
      function cible(ev) {
        el.style.visibility = 'hidden';
        var sous = document.elementFromPoint(ev.clientX, ev.clientY);
        el.style.visibility = '';
        return sous && sous.closest ? sous.closest('[data-cible]:not(:disabled)') : null;
      }
      function mv(ev) {
        var dx = ev.clientX - x0, dy = ev.clientY - y0;
        if (!bouge && Math.abs(dx) + Math.abs(dy) < 12) return;
        bouge = true; el.classList.add('porte'); el.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.72)';
        var c = cible(ev); if (c !== vise) { if (vise) vise.classList.remove('vise'); vise = c; if (vise) vise.classList.add('vise'); }
      }
      function fin(ev) {
        el.removeEventListener('pointermove', mv); el.removeEventListener('pointerup', fin); el.removeEventListener('pointercancel', fin);
        var c = bouge && ev.type === 'pointerup' ? cible(ev) : null;
        el.classList.remove('porte'); el.style.transform = ''; if (vise) vise.classList.remove('vise');
        if (c && !etat.verrou) lacher(c);
      }
      el.addEventListener('pointermove', mv); el.addEventListener('pointerup', fin); el.addEventListener('pointercancel', fin);
    });
  }

  /* ───────────── manche à choix ───────────── */
  function estDessin(v) { return D.existe(v) && !!NOMS[v]; }
  function tableauHTML(s) {
    var t = s.tableau, h = '<table><caption>La récolte de la semaine, en cagettes</caption><thead><tr><td></td>' + t.jours.map(function (j, c) { return '<th scope="col" data-c="' + c + '">' + j + '</th>'; }).join('') + '</tr></thead><tbody>';
    t.produits.forEach(function (p, l) {
      h += '<tr><th scope="row" data-l="' + l + '">' + D.svg(p.id) + '<span>' + p.nom.charAt(0).toUpperCase() + p.nom.slice(1) + '</span></th>'
        + t.v[l].map(function (n, c) { var vu = s.lignes ? s.lignes.indexOf(l) >= 0 : s.croix ? (c === s.c || s.l === l) : s.deux ? (c === s.c && s.deux.indexOf(l) >= 0) : ((s.l < 0 || s.l === l) && (s.c < 0 || s.c === c)); return '<td' + (vu ? ' class="vu"' : '') + '>' + n + '</td>'; }).join('') + '</tr>';
    });
    return h + '</tbody></table>';
  }
  function barresHTML(b) {
    var h = '<svg class="graphe" viewBox="0 0 300 226" role="img" aria-label="Diagramme en barres : ' + b.titre + '"><text x="150" y="14" text-anchor="middle" class="gt">' + b.titre + '</text>', y0 = 190, u = 13.5, n;
    for (n = 0; n <= 12; n++) h += '<path d="M38 ' + (y0 - n * u) + 'H292" class="' + (n % 2 ? 'gl' : 'gL') + '"/>' + (n % 2 ? '' : '<text x="32" y="' + (y0 - n * u + 4) + '" text-anchor="end" class="gn">' + n + '</text>');
    b.v.forEach(function (v, i) {
      var x = 54 + i * 62;
      h += '<rect x="' + x + '" y="' + (y0 - v * u) + '" width="38" height="' + v * u + '" rx="3" class="gb' + (i === b.c ? ' vu' : '') + '"/><text x="' + (x + 19) + '" y="208" text-anchor="middle" class="gj">' + b.noms[i] + '</text>';
    });
    return h + '<path d="M38 22V190H292" class="ga"/></svg>';
  }
  function sujetHTML(s) {
    if (s.tableau) return '<div class="sujet tableau">' + tableauHTML(s) + '</div>';
    if (s.barres) return '<div class="sujet tableau">' + barresHTML(s.barres) + '</div>';
    if (s.fiche) return '<div class="sujet fiche"><ul>' + s.fiche.map(function (x) { return '<li>' + D.svg(x[0]) + '<span>' + typo(x[1]) + '</span><b>' + String(x[2]).replace(/ /g, '\u00a0') + '</b></li>'; }).join('') + '</ul></div>';
    if (s.ronde) return '<div class="sujet ronde">' + s.ronde.map(function (v, k) { return '<div class="coin c' + k + (k === s.ici ? ' ici' : '') + '">' + D.svg(v) + (k === s.ici ? '<b>' + new Date().getFullYear() + '</b>' : '') + '</div>'; }).join('')
      + '<svg class="tour" viewBox="0 0 100 100" aria-hidden="true">' + [0, 90, 180, 270].map(function (a) { return '<g transform="rotate(' + a + ' 50 50)"><path d="M40 20h18M53 14l7 6-7 6"/></g>'; }).join('') + '</svg><i>un an</i></div>';
    var c = s.champ, l = c.l || c.dl;
    return '<div class="sujet champ" style="--r:' + (c.L / l).toFixed(3) + '"><b class="long">' + c.L + ' m</b><div class="pre">' + D.svg(c.animal) + (c.portail ? '<i class="portail">portail : ' + c.portail + ' m</i>' : '') + '</div><b class="large2">' + (c.l ? c.l + ' m' : '?') + '</b></div>';
  }
  /* ───────────── manche à calculer : les données, puis un pavé de chiffres ───────────── */
  function poserCalcul(t) {
    var sc = $('#scene'); etat.saisie = ''; sc.dataset.tri = ''; sc.className = 'duo cote calcul' + (t.sujet.tableau || t.sujet.barres ? ' large' : '');
    function touche(v, nom, dedans) { return '<button type="button" class="touche' + (v === 'ok' ? ' ok' : '') + '" data-t="' + v + '" aria-label="' + nom + '">' + dedans + '</button>'; }
    sc.innerHTML = sujetHTML(t.sujet) + '<div class="pave"><output class="saisie" aria-live="polite"></output>' + [1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (n) { return touche(n, n, n); }).join('')
      + touche('efface', 'Effacer', '⌫') + touche(0, 0, 0) + touche('ok', 'Valider', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.8 5L19.5 7"/></svg>') + '</div>';
    montrerSaisie();
  }
  function montrerSaisie() { var o = $('#scene .saisie'), t = etat.tour; if (o) o.innerHTML = '<b>' + (etat.saisie ? etat.saisie.replace(/\B(?=(\d{3})+$)/g, t.d.k === 'retour' ? '' : '\u00a0') : '…') + '</b>' + (t.unite ? ' <small>' + t.unite + '</small>' : ''); }
  function taper(v) {
    var t = etat.tour, o = $('#scene .saisie'), n;
    if (etat.verrou || !t || t.type !== 'calcul') return;
    o.classList.remove('secoue');
    if (v === 'efface') { etat.saisie = etat.saisie.slice(0, -1); son.clic(); }
    else if (v !== 'ok') { if (etat.saisie.length < 5) etat.saisie = etat.saisie === '0' ? v : etat.saisie + v; son.clic(); }
    else if (!etat.saisie) return bulle(null, 'Tape ta réponse sur les touches, puis touche la coche.', 'astuce');
    else {
      n = +etat.saisie;
      if (n === t.bon) { o.classList.add('juste'); $('#scene').classList.add('montre'); return reussi(o); }
      etat.saisie = ''; montrerSaisie(); $('#scene').classList.add('montre');
      return erreur(o, etat.fautes ? t.fait : t.pieges[n] || t.aide);
    }
    montrerSaisie();
  }
  function poserChoix(t) {
    var n = t.n || 3, o;
    if (t.fixe) o = t.fixe.slice(); else { o = [t.bon].concat(MI.tire(t.faux, n - 1)); o = t.croissant ? o.sort(function (a, b) { return a - b; }) : MI.melange(o); }
    var s = t.sujet, h = '', mots = t.mots || !o.every(estDessin), phrases = mots && o.some(function (x) { return x.length > 22; });
    if (typeof s === 'string') h = '<div class="sujet image' + (t.sansNom ? '' : ' nomme') + '">' + D.svg(s, 'vivant') + (t.sansNom ? '' : '<b>' + NOMS[s] + '</b>') + '</div>';
    else if (s && s.mot) h = '<div class="sujet panneau"><b>' + s.mot + '</b></div>';
    else if (s && s.tableau) h = '<div class="sujet tableau">' + tableauHTML(s) + '</div>';
    else if (s && s.barres) h = '<div class="sujet tableau">' + barresHTML(s.barres) + '</div>';
    else if (s && s.ronde) h = sujetHTML(s);
    h += '<div class="choix n' + o.length + (mots ? ' mots' : '') + (phrases ? ' phrases' : '') + '">' + o.map(function (v) {
      return '<button type="button" class="carte" data-cible data-v="' + v + '">' + (mots ? '' : D.svg(v)) + (t.muet ? '' : '<span>' + typo(mots ? v : NOMS[v]) + '</span>') + '</button>';
    }).join('') + '</div>';
    var sc = $('#scene'); sc.className = 'duo' + (mots ? ' cote' : '') + (s && (s.tableau || s.barres) ? ' large' : ''); sc.innerHTML = h;
    var suj = sc.querySelector('.sujet.image');
    if (suj && (t.glisse || etat.age === 4)) { suj.classList.add('mobile'); glisser(suj, function (c) { choisir(c); }); }
  }
  function choisir(b) {
    var t = etat.tour;
    if (etat.verrou || !t || t.type !== 'choix' || b.disabled) return;
    if (b.dataset.v === String(t.bon)) {
      b.classList.add('bon'); tous('#scene .carte').forEach(function (c) { c.classList.remove('indice'); if (c !== b) c.classList.add('pale'); });
      if (!etat.rate) $('#scene').classList.add('montre');
      reussi(b);
    } else {
      b.classList.add('non'); b.disabled = true; $('#scene').classList.add('montre');
      // d'abord une piste ; la réponse n'est donnée (et montrée) qu'à la deuxième erreur
      if (!etat.fautes) return erreur(b, MI.piste(etat.mission.id, t, b.dataset.v) || t.fait);
      erreur(b, (t.nomme && NOMS[b.dataset.v] ? 'Ça, c’est ' + NOMS[b.dataset.v] + '. ' : '') + t.fait);
      var bon = tous('#scene .carte').filter(function (c) { return c.dataset.v === String(t.bon); })[0];
      if (bon) bon.classList.add('indice');
    }
  }

  /* ───────────── manche à ranger ───────────── */
  function poserTri(t) {
    var m = etat.mission, sc = $('#scene');
    if (sc.dataset.tri !== m.id || !sc.querySelector('.bacs')) {
      sc.className = 'tri n' + m.bacs.length; sc.dataset.tri = m.id;
      sc.innerHTML = '<div class="pile"></div><div class="bacs">' + m.bacs.map(function (b) {
        return '<button type="button" class="bac" data-cible data-v="' + b.id + '"><span class="tete2">' + D.svg(b.icone) + '<b>' + b.nom + '</b></span><span class="dedans"></span></button>';
      }).join('') + '</div>';
    }
    tous('.bac', sc).forEach(function (b) { b.classList.remove('indice', 'bon'); });
    var long = t.mot.length > 26;
    sc.querySelector('.pile').innerHTML = '<div class="objet' + (long ? ' long' : '') + '">' + D.svg(t.id, 'vivant') + '<b>' + typo(t.mot) + '</b></div>';
    glisser(sc.querySelector('.objet'), ranger);
  }
  function ranger(bac) {
    var t = etat.tour;
    if (etat.verrou || !t || t.type !== 'tri') return;
    var obj = $('#scene .objet');
    if (bac.dataset.v === t.bon) {
      tous('#scene .bac').forEach(function (b) { b.classList.remove('indice'); });
      bac.classList.add('bon'); bac.querySelector('.dedans').insertAdjacentHTML('beforeend', D.svg(t.id, 'range'));
      if (obj) obj.classList.add('parti');
      reussi(bac);
    } else {
      if (!etat.fautes) return erreur(bac, MI.piste(etat.mission.id, t, bac.dataset.v) || t.fait);
      erreur(bac, t.fait);
      var bon = tous('#scene .bac').filter(function (b) { return b.dataset.v === t.bon; })[0];
      if (bon) bon.classList.add('indice');
    }
  }

  /* ───────────── manche à ordonner ───────────── */
  function legende(t, v) { return (t.legendes && t.legendes[v]) || NOMS[v]; }
  function poserOrdre(t) {
    var cartes = MI.melange(t.suite), essais = 0;
    while (cartes.join() === t.suite.join() && essais++ < 20) cartes = MI.melange(t.suite);
    var sc = $('#scene'), h = '<ol class="rail">';
    t.suite.forEach(function (_, i) { h += '<li class="maillon">' + (i ? '<span class="fleche" aria-hidden="true"><svg viewBox="0 0 40 24"><path d="M3 12h30M24 4l10 8l-10 8"/></svg>' + (t.fleche ? '<i>' + t.fleche + '</i>' : '') + '</span>' : '') + '<div class="case" data-i="' + i + '"><i>' + (i + 1) + '</i></div></li>'; });
    h += '</ol><div class="reserve">' + cartes.map(function (v) { return '<button type="button" class="etape" data-v="' + v + '">' + D.svg(v) + '<span>' + typo(legende(t, v)) + '</span></button>'; }).join('') + '</div>'
      + '<button type="button" id="verifier" class="gros" hidden>Vérifier</button>';
    sc.className = 'ordre n' + t.suite.length + (t.legendes ? ' legendes' : '') + (t.fleche ? ' chaine' : ''); sc.dataset.tri = ''; sc.innerHTML = h;
  }
  function bougerEtape(b) {
    var t = etat.tour, sc = $('#scene');
    if (etat.verrou || !t || t.type !== 'ordre' || b.classList.contains('ok')) return;
    tous('.etape', sc).forEach(function (e) { e.classList.remove('indice'); });
    if (b.parentNode.classList.contains('case')) { sc.querySelector('.reserve').appendChild(b); son.clic(); }
    else {
      var vide = tous('.case', sc).filter(function (c) { return !c.querySelector('.etape'); })[0];
      if (!vide) return;
      vide.appendChild(b); son.pose();
    }
    var plein = tous('.case', sc).every(function (c) { return c.querySelector('.etape'); });
    $('#verifier').hidden = !plein || etat.age === 4;
    if (plein && etat.age === 4) { etat.verrou = true; plusTard(verifierOrdre, 550); }
    else if (plein) $('#verifier').focus({ preventScroll: true });
  }
  function verifierOrdre() {
    var t = etat.tour, sc = $('#scene'), cases = tous('.case', sc), faux = [];
    if (!t || t.type !== 'ordre') return;
    etat.verrou = false; $('#verifier').hidden = true;
    cases.forEach(function (c, i) { var e = c.querySelector('.etape'); if (e && e.dataset.v === t.suite[i]) e.classList.add('ok'); else if (e) faux.push(e); });
    if (!faux.length) { sc.classList.add('fini'); return reussi(cases[cases.length - 1]); }
    var k = t.suite.length - faux.length, i0 = cases.map(function (c, i) { var e = c.querySelector('.etape'); return e.dataset.v === t.suite[i]; }).indexOf(false);
    var nom = function (v) { return '« ' + legende(t, v) + ' »'; };
    var texte = (etat.age !== 4 ? (k ? (k === 1 ? 'Une carte est à sa place. ' : k + ' cartes sont à leur place. ') : 'Ce n’est pas encore ça. ') : '')
      + (!etat.fautes && t.aide ? t.aide : i0 === 0 ? 'Tout commence par ' + nom(t.suite[0]) + '.' : 'Après ' + nom(t.suite[i0 - 1]) + ', vient ' + nom(t.suite[i0]) + '.');
    var montre = etat.fautes > 0 || !t.aide;
    etat.verrou = true;
    faux.forEach(secoue); erreur(null, texte);
    plusTard(function () {
      faux.forEach(function (e) { sc.querySelector('.reserve').appendChild(e); });
      var prochain = tous('.reserve .etape', sc).filter(function (e) { return e.dataset.v === t.suite[i0]; })[0];
      if (prochain && montre) prochain.classList.add('indice');
      etat.verrou = false;
    }, 700);
  }

  /* ───────────── mission gagnée ───────────── */
  function gagner() {
    var age = etat.age, m = etat.mission, deja = !!mem.faits[age][m.id], liste = MI[age], adresse = '';
    if (!deja) { try { if (joueur()) JR.resultat(etat.rates <= 2); } catch (e) { /* sans joueur */ } }
    mem.faits[age][m.id] = 1; noter();
    // un paquet de cartes par étape réussie, une seule fois (la raison le garantit aussi du côté de l'album)
    if (!deja) { try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(age === 4 ? '4' : '7', 'ferme-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; } }
    var faits = nbFaits(age), tout = faits === liste.length, apres = etat.indice + 1 < liste.length;
    toutArreter(); montrer('fin');
    $('#finDessin').innerHTML = '<div class="rayons2"></div>' + D.svg(m.icone, 'vivant') + D.svg('etoile', 'medaille');
    $('#finSur').textContent = typo('Mission ' + (etat.indice + 1) + ' : ' + m.titre);
    $('#finTitre').textContent = typo(tout && !deja ? 'Toute la ferme te dit bravo !' : 'Mission réussie !');
    $('#finTexte').textContent = typo(m.bilan) + (tout ? ' Tu as gagné les ' + liste.length + ' étoiles de la ferme.' : '');
    $('#finEtoiles').innerHTML = liste.map(function (x) { return D.svg('etoile', mem.faits[age][x.id] ? 'oui' : 'non'); }).join('');
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    $('#encore').hidden = !apres; $('#encore').dataset.i = etat.indice + 1;
    son.fanfare(); fete();
    plusTard(function () { dire((tout && !deja ? 'Toute la ferme te dit bravo ! ' : 'Mission réussie ! ') + m.bilan + (adresse ? ' Tu gagnes un paquet de cartes !' : '')); }, 500);
    (apres ? $('#encore') : $('#versCarte')).focus({ preventScroll: true });
  }

  /* ───────────── petites fêtes (le canvas ne tourne que tant qu'il reste des confettis) ───────────── */
  var grains = [], enRoute = false, COULEURS = ['#ffd23f', '#e5483b', '#58b24a', '#56b7e6', '#f58a1f', '#ff9ec0'];
  function semer(x, y, n, force) {
    if (CALME.matches) return;
    for (var i = 0; i < n; i++) { var a = Math.random() * Math.PI * 2, v = force * (0.4 + Math.random()); grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - force * 0.6, r: 4 + Math.random() * 5, c: COULEURS[i % COULEURS.length], t: 1, a: Math.random() * 6 }); }
    if (!enRoute) { enRoute = true; requestAnimationFrame(tourner); }
  }
  function tourner() {
    var cv = $('#fete'), k = Math.min(window.devicePixelRatio || 1, 2), w = window.innerWidth, h = window.innerHeight;
    if (cv.width !== Math.round(w * k)) { cv.width = Math.round(w * k); cv.height = Math.round(h * k); }
    var c = cv.getContext('2d'); c.setTransform(k, 0, 0, k, 0, 0); c.clearRect(0, 0, w, h);
    grains = grains.filter(function (g) { return g.t > 0 && g.y < h + 20; });
    grains.forEach(function (g) {
      g.x += g.vx; g.y += g.vy; g.vy += 0.32; g.vx *= 0.985; g.t -= 0.011; g.a += 0.2;
      c.globalAlpha = Math.max(0, Math.min(1, g.t * 2)); c.fillStyle = g.c; c.save(); c.translate(g.x, g.y); c.rotate(g.a); c.fillRect(-g.r, -g.r * 0.6, g.r * 2, g.r * 1.2); c.restore();
    });
    if (grains.length && !document.hidden) requestAnimationFrame(tourner); else { enRoute = false; grains = []; c.clearRect(0, 0, w, h); }
  }
  function eclats(el) { var r = el.getBoundingClientRect(); semer(r.left + r.width / 2, r.top + r.height / 2, 14, 6); }
  function fete() { var w = window.innerWidth, h = window.innerHeight; semer(w * 0.25, h * 0.5, 60, 11); plusTard(function () { semer(w * 0.75, h * 0.5, 60, 11); }, 250); }

  /* ───────────── branchements ───────────── */
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', mem.son ? 'false' : 'true'); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  var repos = 0;
  function actif() { document.body.classList.remove('repos'); clearTimeout(repos); repos = setTimeout(function () { document.body.classList.add('repos'); }, 40000); }

  $('#paysage').innerHTML = D.paysage();
  $('#poule').innerHTML = D.svg('poule');
  $('.age[data-age="4"]').insertAdjacentHTML('beforeend', D.svg('poussin')); $('.age[data-age="7"]').insertAdjacentHTML('beforeend', D.svg('cheval'));
  majSon(); actif();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }

  tous('.age').forEach(function (b) { b.addEventListener('click', function () { son.clic(); carte(serieDe(+b.dataset.age)); }); });
  $('#plusFacile').addEventListener('click', function () { son.clic(); carte(etat.age === 9 ? 7 : 4); });
  $('#plusDifficile').addEventListener('click', function () { son.clic(); carte(etat.age === 4 ? 7 : 9); });
  $('#missions').addEventListener('click', function (e) { var b = e.target.closest('.tuile'); if (b && !b.disabled) { son.clic(); lancer(+b.dataset.i); } });
  $('#maison').addEventListener('click', function () { son.clic(); if (etat.ecran === 'carte') accueil(); else carte(etat.age); });
  $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (mem.son) son.clic(); else taire(); });
  $('#redire').addEventListener('click', function () { dire(etat.dit); });
  $('#suite').addEventListener('click', function () { if (etat.attend) { son.clic(); taire(); suivante(); } });
  $('#scene').addEventListener('click', function (e) {
    var c = e.target.closest('.carte'), b = e.target.closest('.bac'), et = e.target.closest('.etape'), k = e.target.closest('.touche');
    if (k) taper(k.dataset.t); else if (c) choisir(c); else if (b) ranger(b); else if (et) bougerEtape(et); else if (e.target.closest('#verifier')) { son.clic(); verifierOrdre(); }
  });
  $('#encore').addEventListener('click', function () { son.clic(); lancer(+this.dataset.i); });
  $('#versCarte').addEventListener('click', function () { son.clic(); carte(etat.age); });
  // au clavier : les chiffres, la flèche d'effacement et Entrée ; la souris ne prend pas le curseur, pour qu'Entrée valide toujours
  $('#scene').addEventListener('mousedown', function (e) { if (e.target.closest('.touche')) e.preventDefault(); });
  window.addEventListener('keydown', function (e) {
    if (etat.ecran !== 'jeu' || etat.verrou || !etat.tour || etat.tour.type !== 'calcul' || e.ctrlKey || e.metaKey || e.altKey) return;
    if (/^\d$/.test(e.key)) taper(e.key); else if (e.key === 'Backspace') taper('efface'); else if (e.key === 'Enter' && !(document.activeElement && document.activeElement.closest('button, a'))) taper('ok'); else return;
    e.preventDefault();
  });
  ['pointerdown', 'keydown'].forEach(function (ev) { window.addEventListener(ev, actif, { passive: true }); });
  document.addEventListener('visibilitychange', function () { document.body.classList.toggle('cache', document.hidden); if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', taire);

  // pour les essais automatiques : où en est-on, et quelle est la bonne réponse
  window.Ferme = { etat: function () { var t = etat.tour; return { ecran: etat.ecran, age: etat.age, mission: etat.mission && etat.mission.id, acquis: etat.acquis, but: etat.mission && etat.mission.but, verrou: etat.verrou, attend: !!etat.attend, type: t && t.type, bon: t && t.bon, suite: t && t.suite }; } };
  accueil();
})();
