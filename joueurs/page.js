/* La page des joueurs : choisir qui joue, créer son personnage, l'habiller, voir ses points. */
(function () {
  'use strict';
  var J = window.Joueurs, $ = function (i) { return document.getElementById(i); }, demande = (/[?&]jeu=(jeu-[\w-]+|cartes|partitions|ile-aux-mots|academia|calendriers-avent)\b/.exec(location.search) || [])[1] || '', dit = '', modele = null, enCours = '';
  function voix() { try { return window.speechSynthesis; } catch (e) { return null; } }
  function dire(t) {
    dit = t; var s = voix(); if (!s || !window.SpeechSynthesisUtterance) return;
    try { s.cancel(); var u = new SpeechSynthesisUtterance(t), v = s.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ }
  }
  function pts(n) { return n + (Math.abs(n) > 1 ? ' points' : ' point'); }
  function creer(t, texte, classe) { var e = document.createElement(t); if (texte) e.textContent = texte; if (classe) e.className = classe; return e; }
  $('ecoute').hidden = !voix(); $('ecoute').onclick = function () { dire(dit || 'Touche ton personnage pour jouer.'); };
  window.addEventListener('pagehide', function () { var s = voix(); if (s) s.cancel(); });
  function message(t) { $('message').textContent = t; $('message').hidden = !t; }
  if (!J || !J.possible) { message('Ce navigateur refuse de garder les parties (navigation privée, par exemple). On peut jouer, mais sans joueur ni points.'); return; }

  function liste() {
    var a = J.actif(), l = J.liste(), z = $('liste'); z.textContent = '';
    l.forEach(function (j) {
      var b = creer('button'); b.type = 'button'; portrait(b, j, 'tete'); b.appendChild(creer('span', j.nom)); b.appendChild(creer('small', J.ditAge(j))); b.appendChild(creer('small', pts(J.compte(j.id).solde)));
      b.setAttribute('aria-pressed', String(!!a && a.id === j.id));
      b.onclick = function () { J.choisir(j.id); fermer(); montrer(); var p = J.compte(j.id).solde; dire('Bonjour ' + j.nom + ' ! Tu as ' + pts(p) + '. Touche un bouton jaune pour jouer.'); };
      z.appendChild(b);
    });
    if (l.length < 8) { var n = creer('button', '', 'plus'); n.type = 'button'; n.id = 'nouveau'; n.appendChild(creer('b', '+')); n.appendChild(creer('span', 'Nouveau')); n.onclick = function () { ouvrir(null); }; z.appendChild(n); }
  }
  // la 3D arrive après la page (scene.js) : chaque dessin plat est alors remplacé par son portrait
  function portrait(b, j, cadre) { b.innerHTML = J.dessin(j, cadre === 'corps' ? '' : cadre); if (window.Scene3D) Scene3D.portrait(j, cadre).then(function (u) { var v = b.querySelector('svg,img.portrait'), i; if (!u || !v) return; i = creer('img', '', 'portrait'); i.src = u; i.alt = ''; v.parentNode.replaceChild(i, v); }); }
  function montrer() {
    liste(); var j = J.actif(); $('fiche').hidden = !j || !$('formulaire').hidden; if (!j) return;
    var c = J.compte(j.id), n = J.niveau(c.gagne), s = n.suivant;
    if (window.Scene3D) Scene3D.montrer($('perso'), j); else $('perso').innerHTML = J.dessin(j); $('perso').setAttribute('aria-label', 'Dire bonjour à ' + j.nom);
    $('bonjour').textContent = j.nom + ', niveau ' + n.n; $('sonAge').textContent = J.ditAge(j); $('solde').textContent = c.solde; $('mot').textContent = c.solde > 1 ? 'points' : 'point';
    var part = s ? Math.max(3, Math.min(100, Math.round((c.gagne - n.bas) / (s.points - n.bas) * 100))) : 100;
    $('jauge').firstChild.style.width = part + '%'; $('suite').textContent = s ? 'Encore ' + pts(s.reste) + ' à gagner pour ' + s.nom + '.' : 'Tu as gagné tous les habits !';
    $('jauge').setAttribute('aria-label', $('suite').textContent);
    visages(j); decors(j); var h = $('habits'); h.textContent = '';
    J.HABITS.forEach(function (x) {
      var ouvert = c.gagne >= x[1], porte = j.tenue[x[4]] === x[2], b = creer('button', '', ouvert ? '' : 'ferme'), t = {}; t[x[4]] = x[2]; b.type = 'button';
      portrait(b, { perso: j.perso, couleur: j.couleur, tenue: t }, 'corps'); b.appendChild(creer('span', ouvert ? x[3].replace(/^(la|le|les) |^l’/, '').replace(/^./, function (m) { return m.toUpperCase(); }) : x[1] + ' points'));
      b.setAttribute('aria-label', ouvert ? x[3] : x[3] + ', à ' + x[1] + ' points'); if (ouvert) b.setAttribute('aria-pressed', String(porte));
      b.onclick = function () {
        if (!ouvert) { dire('Tu gagneras ' + x[3] + ' quand tu auras gagné ' + x[1] + ' points en tout.'); return; }
        var te = {}; Object.keys(j.tenue).forEach(function (k) { te[k] = j.tenue[k]; }); if (porte) delete te[x[4]]; else te[x[4]] = x[2];
        J.modifier(j.id, { tenue: te }); montrer(); if (!porte && window.Scene3D && Scene3D.essayer) Scene3D.essayer(x[4]); else saute();
      };
      h.appendChild(b);
    });
    if (window.Citations) $('phrases').hidden = !Citations.montrer($('phrases').lastElementChild, j.id);
    $('maJournee').hidden = !(window.Agenda && Agenda.journee($('maJournee').querySelector('div'), j.id));
    var du = window.Missions ? window.Missions.rendezvous(j.id).ici.filter(function (m) { return !m.attend; }) : []; $('rappel').hidden = !du.length; $('rappel').textContent = ''; if (du.length) { $('rappel').appendChild(document.createElement('b')).textContent = 'C’est le moment'; $('rappel').appendChild(document.createElement('span')).textContent = du.map(function (m) { return m.n + ' (+' + m.p + ')'; }).join(', '); }
    var l = $('journal'); l.textContent = '';
    c.lignes.slice(-8).reverse().forEach(function (x) { var li = creer('li'); li.appendChild(creer('b', (x.p > 0 ? '+' : '−') + Math.abs(x.p), x.p > 0 ? 'gain' : 'perte')); li.appendChild(creer('span', x.q === 'annule' ? 'Une erreur corrigée' : x.m || (x.p > 0 ? 'Des points en plus' : 'Des points en moins'))); l.appendChild(li); });
    if (!l.children.length) l.appendChild(creer('li', 'Pas encore de points. Joue à un jeu pour en gagner !'));
  }
  // le décor des jeux : tout seul il suit le niveau (ton.js) ; un choix passe avant
  function decors(j) {
    var z = $('decors'), c = J.decor(j.id), D = [[null, 'Tout seul', 'Le décor change quand ton niveau monte.'], [0, 'Dessins', 'Des animaux et des paysages, partout.'], [1, 'Simple', 'Un fond uni, pour mieux se concentrer.'], [2, 'Nuit', 'Un fond sombre, et des courbes qui bougent dans les jeux de maths et de sciences.']]; z.textContent = '';
    D.forEach(function (d) { var b = creer('button', d[1]); b.type = 'button'; b.setAttribute('aria-pressed', String(c === d[0])); if (c === d[0]) $('decorDit').textContent = d[2]; b.onclick = function () { J.decor(j.id, d[0]); decors(j); dire(d[1] + '. ' + d[2]); z.children[D.indexOf(d)].focus({ preventScroll: true }); }; z.appendChild(b); });
  }
  // les émotions : on en touche une, le personnage la montre, et la voix dit à quoi on la reconnaît
  var MINES = [['joie', 'La joie', 'Les coins de la bouche remontent, et les joues avec.'], ['surprise', 'La surprise', 'Les yeux s’ouvrent grand et les sourcils montent.'], ['triste', 'La tristesse', 'Les coins de la bouche descendent, et la tête se baisse.'], ['concentre', 'La concentration', 'Les sourcils se rapprochent : il réfléchit.'], ['effort', 'L’effort', 'Les yeux se plissent et la bouche s’ouvre.'], ['calme', 'Le calme', 'Tout le visage se repose.']], minesDe = '';
  function visages(j) {
    var s = window.Scene3D && Scene3D.mine; $('emotions').hidden = !s; if (!s || minesDe === j.perso) return; minesDe = j.perso; var z = $('mines'); z.textContent = ''; $('signe').textContent = 'Touche un visage : ton personnage fait pareil. Et toi, tu sais le faire ?';
    MINES.forEach(function (m) { var b = creer('button'); b.type = 'button'; b.dataset.mine = m[0]; b.innerHTML = J.dessin(j, 'tete'); b.setAttribute('aria-label', m[1]); b.setAttribute('aria-pressed', 'false');
      Scene3D.portrait({ perso: j.perso, couleur: j.couleur, tenue: {} }, 'tete', m[0]).then(function (u) { var v = b.firstChild, i; if (!u) return; i = creer('img', '', 'portrait'); i.src = u; i.alt = ''; i.dataset.mine = m[0]; b.replaceChild(i, v); });
      b.onclick = function () { [].forEach.call(z.children, function (x) { x.setAttribute('aria-pressed', String(x === b)); }); Scene3D.mine(m[0]); dire(m[1] + '. ' + m[2]); $('signe').textContent = ''; $('signe').appendChild(creer('b', m[1] + '. ')); $('signe').appendChild(document.createTextNode(m[2])); if ($('perso').getBoundingClientRect().top < 0) $('perso').scrollIntoView({ block: 'start' }); }; z.appendChild(b); });
  }
  function saute(g) { if (window.Scene3D) { Scene3D.jouer(g || 'saute'); return; } var p = $('perso'); p.classList.remove('saute'); void p.offsetWidth; p.classList.add('saute'); }
  $('perso').onclick = function () { var j = J.actif(), c = J.compte(j.id); saute('salue'); dire('Bonjour ' + j.nom + ' ! Tu as ' + pts(c.solde) + '. ' + $('suite').textContent); };
  $('changer').onclick = function () { ouvrir(J.actif()); };
  function changerAge() { ouvrir(J.actif()); $('annees').scrollIntoView({ block: 'center' }); var b = $('annees').querySelector('[aria-pressed="true"]'); if (b) b.focus({ preventScroll: true }); dire('Touche ton âge, puis le grand bouton jaune.'); }
  $('sonAge').onclick = changerAge;

  /* ---------- créer ou changer ---------- */
  function ouvrir(j) {
    plusGrand = false; enCours = j ? j.id : ''; modele = j ? { perso: j.perso, couleur: j.couleur, age: String(J.vraiAge(j)), pays: j.pays || '', debut: 0 } : { debut: 0, pays: '', perso: J.PERSOS[J.liste().length % 8][0], couleur: J.COULEURS[J.liste().length % 6], age: '' };
    $('nom').value = j ? j.nom : ''; $('formTitre').textContent = j ? 'Changer mon personnage' : 'Nouveau joueur'; $('valider').textContent = j ? 'C’est bon !' : 'C’est moi !';
    $('formulaire').hidden = false; $('fiche').hidden = true; $('renoncer').hidden = !J.liste().length; message(''); peindre(); $('formulaire').scrollIntoView({ block: 'start' });
    dire(j ? 'Choisis ton personnage et sa couleur, puis touche le grand bouton jaune.' : 'Écris ton prénom avec un grand. Choisis ton personnage, sa couleur, et touche ton âge. Puis touche le grand bouton jaune.');
  }
  function fermer() { $('formulaire').hidden = true; }
  function peindre() {
    var z = $('persos'), c = $('couleurs'); z.textContent = c.textContent = '';
    J.PERSOS.forEach(function (p) { var b = creer('button'); b.type = 'button'; portrait(b, { perso: p[0], couleur: J.COULEURS[0], tenue: {} }, 'tete'); b.setAttribute('aria-label', p[1]); b.setAttribute('aria-pressed', String(modele.perso === p[0])); b.onclick = function () { modele.perso = p[0]; peindre(); dire(p[1] + '.'); }; z.appendChild(b); });
    ['rouge', 'jaune', 'vert', 'bleu', 'violet', 'rose'].forEach(function (n, i) { var b = creer('button'); b.type = 'button'; b.style.setProperty('--c', J.COULEURS[i]); b.setAttribute('aria-label', n); b.setAttribute('aria-pressed', String(modele.couleur === J.COULEURS[i])); b.onclick = function () { modele.couleur = J.COULEURS[i]; peindre(); dire(n + '.'); }; c.appendChild(b); });
    peindreAges(); peindrePays(); peindreDebut();
  }
  // de 3 à 12 d'abord ; les plus grands derrière un bouton : un petit n'y tombe pas par hasard
  var plusGrand = false;
  function peindreAges() {
    var z = $('annees'), a, vrai = +modele.age || 0, lot = vrai >= J.ADULTE ? J.ADULTE : Math.min(18, vrai), ouvert = plusGrand || vrai > J.AGE_MAX; z.textContent = '';
    function un(n, mot) { var b = creer('button', mot || String(n)), dit = J.ditAge({ age: n }); b.type = 'button'; b.dataset.age = n; b.setAttribute('aria-label', dit); b.setAttribute('aria-pressed', String(lot === n)); b.onclick = function () { modele.age = lot === n ? modele.age : String(n); peindre(); $(modele.age >= 10 ? 'blocPays' : 'valider').scrollIntoView({ block: 'nearest' }); dire(dit + '.'); }; z.appendChild(b); }
    for (a = J.AGE_MIN; a <= J.AGE_MAX; a++) un(a);
    if (!ouvert) { var p = creer('button', 'Plus de 12 ans'); p.type = 'button'; p.id = 'plusGrand'; p.className = 'mot'; p.onclick = function () { plusGrand = true; peindreAges(); z.querySelector('[data-age="13"]').focus(); }; z.appendChild(p); return; }
    for (a = 13; a < 18; a++) un(a); un(18, '18 +'); un(J.ADULTE, 'Adulte'); z.lastChild.className = 'mot';
  }
  // facultatif, et rien n'est coché d'office ; avant 10 ans il ne changerait rien
  function peindrePays() {
    $('blocPays').hidden = !(+modele.age >= 10); var z = $('pays'); z.textContent = '';
    Object.keys(J.PAYS).concat('').forEach(function (k) { var b = creer('button', J.PAYS[k] || 'Je ne dis pas'); b.type = 'button'; b.dataset.pays = k; b.setAttribute('aria-pressed', String(modele.pays === k)); b.onclick = function () { modele.pays = k; peindrePays(); dire(J.PAYS[k] || 'Je ne dis pas'); }; z.appendChild(b); });
  }
  // le niveau de début : l'âge, ou un peu plus bas, un peu plus haut
  function peindreDebut() {
    $('debut').hidden = !!enCours || !modele.age; var z = $('debuts'); z.textContent = '';
    [[-1.5, 'Plus facile', 1], [0, 'Comme mon âge', 2], [1.5, 'Plus difficile', 3]].forEach(function (d) { var b = creer('button'); b.type = 'button'; b.dataset.debut = d[0]; b.setAttribute('aria-pressed', String(modele.debut === d[0])); var i = creer('i'); i.setAttribute('aria-hidden', 'true'); for (var k = 0; k < 3; k++) i.appendChild(creer('u', '', k < d[2] ? 'plein' : '')); b.appendChild(i); b.appendChild(creer('span', d[1])); b.onclick = function () { modele.debut = d[0]; peindre(); dire(d[1] + '.'); }; z.appendChild(b); });
  }
  $('renoncer').onclick = function () { fermer(); montrer(); };
  $('formulaire').onsubmit = function (e) {
    e.preventDefault(); var nom = $('nom').value.trim(); if (!nom) { $('nom').focus(); dire('Il manque ton prénom. Demande à un grand de l’écrire.'); message('Il manque le prénom ou le surnom.'); return; }
    if (!modele.age) { dire('Quel âge as-tu ? Touche le nombre.'); message('Il manque l’âge.'); return; }
    var o = { nom: nom, perso: modele.perso, couleur: modele.couleur, age: modele.age, pays: modele.pays }, j = enCours ? J.modifier(enCours, o) : J.creer(o);
    if (!j) { message('Impossible de créer ce joueur : la mémoire du navigateur est pleine ou fermée.'); return; }
    if (!enCours) J.debuter(j.id, modele.debut);
    if (demande) { location.href = '../' + demande + '/'; return; }
    message(''); fermer(); montrer(); saute(); window.scrollTo(0, 0); dire('Bonjour ' + j.nom + ' ! À chaque réussite dans un jeu, tu gagnes des points. Touche un bouton jaune pour jouer.');
  };

  document.addEventListener('scene3d', function () { if ($('formulaire').hidden) montrer(); else peindre(); });
  $('sans').hidden = !demande || demande === 'cartes'; $('sans').onclick = function () { try { sessionStorage.setItem('joueurs-sans', '1'); } catch (e) { /* pas de session */ } location.href = '../' + demande + '/'; };
  var n = J.retrouver(); if (n) message(n > 1 ? 'Les joueurs ont été retrouvés avec leurs points.' : 'Le joueur a été retrouvé avec ses points.');
  J.copierTout(); montrer(); dit = 'Touche ton personnage pour jouer.'; if (!J.liste().length || /[?&]nouveau=1/.test(location.search) && J.liste().length < 8) ouvrir(null); else if (/[?&]age=1/.test(location.search) && J.actif()) changerAge();
})();
