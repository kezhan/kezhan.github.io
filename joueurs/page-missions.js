/* La page « Mes points » de l'enfant : gagner (les missions en vrai), dépenser (la boutique), et lire ses comptes. Les règles sont dans missions.js. */
(function () {
  'use strict';
  var J = window.Joueurs, M = window.Missions, $ = function (i) { return document.getElementById(i); }, vue = 'gagner', famille = 'chambre', combien = 30, sorte = 'avoir', symbole = 'cadeau', quand = '';
  function creer(t, texte, classe) { var e = document.createElement(t); if (texte !== undefined && texte !== '') e.textContent = texte; if (classe) e.className = classe; return e; }
  function pts(n) { return n + (Math.abs(n) > 1 ? ' points' : ' point'); }
  function bouton(texte, f, classe) { var b = creer('button', texte, classe); b.type = 'button'; b.onclick = f; return b; }
  function image(d) { var s = creer('span', '', 'dessin'); s.innerHTML = M.dessin(d); return s; }
  function dire(t) { try { var s = window.speechSynthesis, u, v; if (!s || !window.SpeechSynthesisUtterance) return; s.cancel(); u = new SpeechSynthesisUtterance(t); v = s.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ } }
  window.addEventListener('pagehide', function () { try { window.speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } });
  var j = J && J.possible ? J.actif() : null;
  if (!j) { $('message').hidden = false; $('message').textContent = J && J.possible ? 'Choisis d’abord ton personnage. ' : 'Ce navigateur refuse de garder les parties : il n’y a pas de points ici.'; if (J && J.possible) { var l = creer('a', 'Qui joue ?', 'bouton fort'); l.href = './'; $('message').appendChild(l); } return; }
  $('tout').hidden = false;

  function laDate(s) { var d = s.split('-'), x = new Date(+d[0], d[1] - 1, +d[2]), o = { day: 'numeric', month: 'long' }; if (x.getFullYear() !== new Date().getFullYear()) o.year = 'numeric'; return x.toLocaleDateString('fr-FR', o).replace(/^1 /, '1er '); }

  /* ---------- les cartes ---------- */
  function rangEtoiles(n) { var s = creer('span', '', 'rangEtoiles'), k = M.etoiles(n); s.setAttribute('aria-hidden', 'true'); for (var i = 0; i < M.ETOILES.length; i++) s.appendChild(creer('i', '★', i < k ? 'plein' : '')); return s; }
  function carte(m) {
    var achat = m.f === 'boutique', manque = achat && !m.attend ? m.p - M.libre(j.id) : 0, b = bouton('', function () { ouvrir(m.i); }, 'mission' + (m.attend ? ' attend' : '') + (manque > 0 ? ' cher' : ''));
    b.dataset.mission = m.i; b.appendChild(image(m.d)); b.appendChild(creer('span', m.n, 'nom')); b.appendChild(creer('b', (achat ? '' : '+') + m.p, 'prix'));
    if (m.attend) b.appendChild(creer('small', 'À montrer')); else if (m.dans !== undefined) b.appendChild(creer('small', (M.RYTHMES.filter(function (x) { return x[0] === m.tous; })[0] || ['', ''])[1])); else if (achat) b.appendChild(creer('small', manque > 0 ? 'Encore ' + manque : 'Tu peux !')); else b.appendChild(rangEtoiles(m.fois));
    b.setAttribute('aria-label', m.n + ', ' + pts(m.p) + (m.attend ? ', à montrer à un grand' : manque > 0 ? ', il manque ' + pts(manque) : m.fois ? ', fait ' + m.fois + ' fois' : '')); return b;
  }
  function peindre() {
    j = J.un(j.id); var solde = J.compte(j.id).solde, att = M.attente(j.id);
    $('bourse').textContent = ''; $('bourse').appendChild(creer('b', String(solde))); $('bourse').appendChild(creer('span', solde > 1 ? 'points' : 'point'));
    document.querySelectorAll('.voies button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.vue === vue)); }); ['gagner', 'voeux', 'depenser', 'comptes'].forEach(function (v) { $(v).hidden = v !== vue; });
    $('attente').hidden = !att.length; $('attente').textContent = ''; if (att.length) { $('attente').appendChild(creer('span', att.length > 1 ? att.length + ' choses à montrer à un grand' : 'Une chose à montrer à un grand')); var p = creer('a', 'Je suis un grand', 'bouton'); p.href = 'parents.html'; $('attente').appendChild(p); }
    if (vue === 'gagner') {
      var f = $('familles'); f.textContent = '';
      M.FAMILLES.forEach(function (x) { if (!M.liste(j.id, x[0]).length) return; var b = bouton('', function () { famille = x[0]; peindre(); dire(x[1] + '.'); }); b.dataset.famille = x[0]; b.appendChild(image(x[2])); b.appendChild(creer('span', x[1])); b.setAttribute('aria-pressed', String(x[0] === famille)); f.appendChild(b); });
      if (!f.querySelector('[aria-pressed="true"]') && f.firstChild) { famille = f.firstChild.dataset.famille; f.firstChild.setAttribute('aria-pressed', 'true'); }
      peindreRendezvous(); var z = $('cartes'); z.textContent = ''; var deja = M.rendezvous(j.id).ici.map(function (m) { return m.i; }); M.liste(j.id, famille).forEach(function (m) { if (deja.indexOf(m.i) < 0) z.appendChild(carte(m)); }); if (window.NosJouets) NosJouets.enfant($('jouets'), j.id, ouvrirJouet); peindreMur();
    } else if (vue === 'depenser') {
      var q = $('boutique'); q.textContent = ''; M.liste(j.id, 'boutique').sort(function (a, b) { return a.p - b.p; }).forEach(function (m) { q.appendChild(carte(m)); });
    } else if (vue === 'voeux') peindreVoeux();
    else peindreComptes();
  }
  // les tâches qui reviennent : celles dont c'est le tour, ou la prochaine
  function peindreRendezvous() {
    var l = M.rendezvous(j.id), z = $('rendezvous'), g, p = l.apres[0], n; z.textContent = ''; z.hidden = !l.ici.length && !p; if (z.hidden) return; z.className = 'rendezvous carte' + (l.ici.some(function (m) { return !m.attend; }) ? '' : ' fini');
    z.appendChild(creer('h2', l.ici.length ? 'C’est le moment' : 'Tout est fait, bravo !')); if (l.ici.length) { g = creer('div', '', 'cartes'); l.ici.forEach(function (m) { g.appendChild(carte(m)); }); z.appendChild(g); }
    if (p) { n = new Date(); n.setDate(n.getDate() + p.dans); z.appendChild(creer('p', (l.ici.length ? 'Ensuite : ' : 'Prochain rendez-vous : ') + p.n.charAt(0).toLowerCase() + p.n.slice(1) + ', ' + (p.dans === 1 ? 'demain' : p.dans < 7 ? n.toLocaleDateString('fr-FR', { weekday: 'long' }) : 'le ' + n.toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }).replace(/^1 /, '1er ')) + '.', 'note')); }
  }
  // le mur d'escalade : le personnage monte d'une prise à chaque réussite
  function peindreMur() {
    var z = $('mur'); z.hidden = famille !== 'escalade'; if (z.hidden) return; var m = M.mur(j.id), s = '', C = J.COULEURS, i, x, y, ici = [22, 14];
    for (i = 0; i <= m.haut; i++) { x = 24 + i * 30; y = 88 - i * 6.4 + (i % 2 ? 5 : -5); if (i === m.prise) ici = [x, y]; s += i < m.haut ? '<ellipse cx="' + x + '" cy="' + y + '" rx="9" ry="7" fill="' + C[i % 6] + '" stroke="#1d2340" stroke-width="2"' + (i > m.prise ? ' opacity=".55"' : '') + '/>' : '<path d="M' + x + ' ' + (y + 12) + 'V' + (y - 24) + 'h22l-6 7 6 7h-22" fill="#e2543b" stroke="#1d2340" stroke-width="3" stroke-linejoin="round"/>'; }
    z.innerHTML = '<svg viewBox="0 -16 360 132" aria-hidden="true"><path d="M0 116V84L330 4h30v112z" fill="#e3cda8"/><path d="M0 84 330 4h30" fill="none" stroke="#b08d5b" stroke-width="3"/>' + s + '</svg><p></p>';
    var t = creer('div', '', 'grimpe'); t.innerHTML = J.dessin(j, 'tete'); t.style.left = ici[0] / 3.6 + '%'; t.style.top = (ici[1] + 16) / 1.32 + '%'; var c = creer('div', '', 'paroi'); c.appendChild(z.firstChild); c.appendChild(t); z.insertBefore(c, z.firstChild);
    z.lastChild.textContent = (m.sommets ? m.sommets + (m.sommets > 1 ? ' sommets atteints. ' : ' sommet atteint. ') : '') + 'Encore ' + (m.haut - m.prise) + (m.haut - m.prise > 1 ? ' prises' : ' prise') + ' jusqu’au drapeau\u00a0!';
  }
  // les vœux : le personnage avance vers le symbole. On voit ce que chaque vœu demande, ce qu'on a, le jour prévu, et si l'objectif est atteint
  function pourQuand(m) { var n = m.jour ? m.dodos : null; if (n === null) return m.o === 'anniversaire' ? 'Pour ton anniversaire' : 'Dès que tu as assez de points'; return (m.o === 'noel' ? 'Noël, le ' : m.o === 'anniversaire' ? 'Ton anniversaire, le ' : 'Le ') + laDate(m.jour) + (n > 1 ? ' : encore ' + n + ' dodos' : n === 1 ? ' : c’est demain !' : n === 0 ? ' : c’est aujourd’hui !' : ' : le jour est passé'); }
  function etatDuVoeu(m, a) {
    var passe = m.jour && m.dodos < 0; if (m.etat === 'attend') return 'C’est demandé ! Montre-le à un grand.'; if (m.etat === 'prix') return 'Un grand doit dire combien de points il faut.';
    if (m.etat === 'patience') return 'Objectif atteint ! Garde bien tes ' + pts(m.p) + ' jusqu’au jour J.'; if (m.etat === 'pret') return 'Objectif atteint ! Après, il t’en restera ' + (a - m.p) + '.';
    return passe ? 'L’objectif n’est pas encore atteint : il manque ' + pts(m.manque) + '. Un grand peut choisir un autre jour.' : 'Pas encore : il te manque ' + pts(m.manque) + '.';
  }
  function peindreVoeux() {
    var l = M.voeux(j.id), a = M.libre(j.id), z = $('listeVoeux'), ok = l.filter(function (m) { return m.etat === 'pret' || m.etat === 'patience'; }), chiffres = l.filter(function (m) { return m.p && m.etat !== 'attend'; }), total = chiffres.reduce(function (s, m) { return s + m.p; }, 0), fait = M.exauces(j.id); z.textContent = '';
    $('phraseVoeux').textContent = !l.length ? 'Un vœu, c’est quelque chose que tu voudrais avoir ou faire. Un grand dit combien de points il faut, et toi, tu les gagnes.' : 'Tu peux dépenser ' + pts(a) + '. ' + (chiffres.length < 2 ? ok.length ? 'C’est assez !' : 'Continue, ton vœu se rapproche !' : a >= total ? 'C’est assez pour tous tes vœux !' : ok.length > 1 ? 'C’est assez pour certains vœux, mais pas pour tous : à toi de choisir !' : 'Pour tous tes vœux ensemble, il en faudrait ' + total + '.');
    var jours = M.calendrier(j.id); jours.forEach(function (g) {
      var z = creer('div', '', 'listeVoeux'), h = creer('h2', '', 'unJour'), n = g.voeux.length; if (jours.length > 1 || g.jour) { h.appendChild(creer('span', pourQuand(g.voeux[0]))); if (n > 1 && g.total) h.appendChild(creer('small', n + ' vœux, ' + pts(g.total) + ' en tout' + (g.aFixer ? ' pour l’instant' : a >= g.total ? ' : tu les as !' : ' : il en manque ' + (g.total - a)))); $('listeVoeux').appendChild(h); } $('listeVoeux').appendChild(z);
    g.voeux.forEach(function (m) {
      var r = creer('div', '', 'carte voeu ' + m.etat), b = creer('div', '', 'rang'), c = creer('div', '', 'chemin'), v = creer('div', '', 'voie'), i = creer('i'), t = creer('span', '', 'tete'), k = m.etat === 'attend' ? 100 : m.p ? Math.min(100, a / m.p * 100) : 0; r.dataset.voeu = m.i;
      r.appendChild(creer('b', m.n, 'nom')); i.style.width = k + '%'; t.innerHTML = J.dessin(j, 'tete'); t.style.left = k + '%'; v.appendChild(i); v.appendChild(t); c.appendChild(v); c.appendChild(image(m.d)); r.appendChild(c); if (m.p) r.appendChild(creer('span', (m.etat === 'attend' ? m.p : Math.min(a, m.p)) + ' sur ' + m.p, 'compteur'));
      r.appendChild(creer('span', etatDuVoeu(m, a), 'dit'));
      if (m.etat === 'pret') b.appendChild(bouton('Je le veux !', function () { ouvrir(m.i); }, 'fort')); if (m.etat === 'attend' || m.etat === 'prix') b.appendChild(lien('Je suis un grand', 'bouton')); if (m.etat === 'manque') b.appendChild(bouton('Gagner des points', function () { vue = 'gagner'; peindre(); window.scrollTo(0, 0); }));
      if (m.etat !== 'attend') b.appendChild(bouton('Enlever', function () { montrer(m.d, m.n, 'Tu ne veux plus de ce vœu ?', [bouton('Oui, l’enlever', function () { if (m.g) M.oter(j.id, m.i); else M.viser(j.id, m.i); fermer(); peindre(); }), bouton('Non, je le garde', fermer, 'fort')]); })); r.appendChild(b); z.appendChild(r);
    }); });
    var e = $('exauces'), u = e.querySelector('ul'); e.hidden = !fait.length; e.querySelector('summary').textContent = fait.length > 1 ? 'Mes ' + fait.length + ' vœux exaucés' : 'Mon vœu exaucé'; u.textContent = ''; fait.forEach(function (m) { var li = creer('li'); li.appendChild(creer('b', '−' + m.p)); li.appendChild(creer('span', m.n + ', le ' + new Date(m.exauce).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }))); u.appendChild(li); });
    document.querySelectorAll('.sortes button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.g === sorte)); }); document.querySelectorAll('#quand button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.o === quand)); }); $('autreJour').hidden = quand !== 'jour'; $('autreJour').min = M.demain();
    z = $('idees'); z.textContent = ''; M.VOEUX.filter(function (x) { return x[0] === sorte; }).forEach(function (x) { z.appendChild(bouton(x[1], function () { $('texteVoeu').value = x[1]; symbole = x[2]; peindre(); dire(x[1] + '.'); })); });
    z = $('symboles'); z.textContent = ''; M.SYMBOLES.forEach(function (s, n) { var b = bouton('', function () { symbole = s; peindre(); }); b.dataset.symbole = s; b.setAttribute('aria-label', 'Symbole ' + (n + 1)); b.setAttribute('aria-pressed', String(s === symbole)); b.appendChild(image(s)); z.appendChild(b); });
  }
  function ouvert(oui) { $('nouveau').hidden = !oui; $('unVoeu').hidden = oui; }
  $('unVoeu').onclick = function () { ouvert(true); $('nouveau').scrollIntoView({ block: 'start' }); dire('Qu’est-ce que tu voudrais ?'); }; $('pasDeVoeu').onclick = function () { ouvert(false); };
  document.querySelectorAll('.sortes button').forEach(function (b) { b.onclick = function () { sorte = b.dataset.g; peindre(); }; }); document.querySelectorAll('#quand button').forEach(function (b) { b.onclick = function () { quand = b.dataset.o; peindre(); }; });
  $('formVoeu').onsubmit = function (e) {
    e.preventDefault(); if (quand === 'jour' && !$('autreJour').value) { $('autreJour').focus(); dire('Quel jour ?'); return; } var i = M.voeu(j.id, $('texteVoeu').value.trim() || 'Mon vœu', sorte, symbole, quand === 'jour' ? '' : quand, quand === 'jour' ? $('autreJour').value : ''), d = symbole;      // sans texte, un grand l'écrira
    if (!i) { montrer('cadeau', 'Tu as déjà beaucoup de vœux', 'Enlève un vœu auquel tu tiens moins, puis recommence.', [bouton('D’accord', fermer, 'fort')]); return; }
    $('texteVoeu').value = ''; symbole = 'cadeau'; quand = ''; ouvert(false); peindre(); window.scrollTo(0, 0); montrer(d, 'Ton vœu est noté !', 'Montre-le à un grand : il dira combien de points il faut, et pour quand.', [lien('Je suis un grand', 'bouton'), bouton('D’accord', fermer, 'fort')]); dire('Ton vœu est noté ! Montre-le à un grand.');
  };

  /* ---------- les comptes ---------- */
  function jour(t) { var d = new Date(t); return new Date(d.getFullYear(), d.getMonth(), d.getDate()).getTime(); }
  function nomJour(t) { var a = jour(Date.now()), h = new Date(a); h.setDate(h.getDate() - 1); return t === a ? 'Aujourd’hui' : t === h.getTime() ? 'Hier' : new Date(t).toLocaleDateString('fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }).replace(/^./, function (c) { return c.toUpperCase(); }); }
  function peindreComptes() {
    var b = M.bilan(j.id), z = $('compte'), entre = b.jeux + b.vrai + b.parents, sorti = b.achats + b.cautions + b.perdus; z.textContent = '';
    [['Gagnés dans les jeux', b.jeux, 'gain', '+'], ['Gagnés en vrai', b.vrai, 'gain', '+'], ['Donnés par un parent', b.parents, 'gain', '+'], ['Dépensés', b.achats, 'perte', '−'], ['Prêtés en caution : ils reviennent', b.cautions, 'perte', '−'], ['Perdus', b.perdus, 'perte', '−']].forEach(function (x) { if (!x[1] && !/jeux|vrai|Dép/.test(x[0])) return; var r = creer('div'); r.appendChild(creer('span', x[0])); r.appendChild(creer('b', (x[1] ? x[3] : '') + x[1], x[2])); z.appendChild(r); });
    var r = creer('div', '', 'reste'); r.appendChild(creer('span', 'Il me reste')); r.appendChild(creer('b', String(b.solde))); z.appendChild(r);
    $('phrase').textContent = 'J’ai gagné ' + entre + (sorti ? ', il est sorti ' + sorti : ', rien n’est sorti') + ' : ' + entre + ' − ' + sorti + ' = ' + b.solde + '.';
    // sept jours : une barre verte pour ce qui est entré, une rouge pour ce qui est sorti
    var s = $('semaine'), jours = [], vifs = b.lignes.filter(function (x) { return x.q !== 'annule' && !x.annulee; }), haut = 1; s.textContent = '';
    for (var i = 6; i >= 0; i--) { var d = new Date(jour(Date.now())); d.setDate(d.getDate() - i); jours.push({ t: d.getTime(), n: d.toLocaleDateString('fr-FR', { weekday: 'short' }).replace('.', ''), e: 0, s: 0 }); }
    vifs.forEach(function (x) { var t = jour(x.t); jours.forEach(function (d) { if (d.t === t) { if (x.p > 0) d.e += x.p; else d.s -= x.p; } }); }); jours.forEach(function (d) { haut = Math.max(haut, d.e, d.s); });
    jours.forEach(function (d) { var c = creer('div'), v = creer('div', '', 'barres'); [['e', 'gain', '+'], ['s', 'perte', '−']].forEach(function (k) { var o = creer('div', '', k[1]); if (d[k[0]]) { o.appendChild(creer('small', k[2] + d[k[0]])); var i2 = creer('i'); i2.style.height = Math.max(4, d[k[0]] / haut * 74) + 'px'; o.appendChild(i2); } v.appendChild(o); }); c.appendChild(v); c.appendChild(creer('span', d.n)); s.appendChild(c); });
    var g = $('lignes'), dernier = null; g.textContent = ''; var deposees = {}; b.lignes.forEach(function (x) { if (x.u === 'caution') deposees[x.n] = 1; }); var toutes = b.lignes.filter(function (x) { return vifs.indexOf(x) >= 0 || deposees[x.n] || deposees[x.a]; }).reverse();      // une caution rendue se lit dans les deux sens
    toutes.slice(0, combien).forEach(function (x) { var t = jour(x.t), li; if (t !== dernier) { dernier = t; g.appendChild(creer('h3', nomJour(t))); g.appendChild(creer('ul', '', 'journal')); } li = creer('li'); li.appendChild(creer('b', (x.p > 0 ? '+' : '−') + Math.abs(x.p), x.p > 0 ? 'gain' : 'perte')); li.appendChild(creer('span', x.m || (x.p > 0 ? 'Des points en plus' : 'Des points en moins'))); g.lastChild.appendChild(li); });
    if (!toutes.length) g.appendChild(creer('p', 'Rien encore. Joue, ou fais une mission en vrai !', 'note')); $('encore').hidden = toutes.length <= combien;
  }
  $('encore').onclick = function () { combien += 60; peindre(); };

  /* ---------- la fenêtre ---------- */
  var F = $('fenetre'); function fermer() { F.close(); } F.onclick = function (e) { if (e.target === F) fermer(); };
  function montrer(d, nom, texte, boutons, classe) { F.className = classe || ''; $('fImage').innerHTML = typeof d === 'string' ? M.dessin(d) : J.dessin(j); $('fNom').textContent = nom; $('fTexte').textContent = texte; var z = $('fBoutons'); z.textContent = ''; boutons.forEach(function (b) { z.appendChild(b); }); if (!F.open) F.showModal(); }
  function lien(texte, classe) { var a = creer('a', texte, classe); a.href = 'parents.html'; return a; }
  function ouvrir(i) {
    var m = M.une(j.id, i), achat = m.f === 'boutique', ferme = bouton('Fermer', fermer);
    if (m.attend) { montrer(m.d, m.n, 'Montre-le à un grand : c’est lui qui dit oui.', [lien('Je suis un grand', 'bouton fort'), bouton('Finalement, non', function () { M.retirer(j.id, i); fermer(); peindre(); }), ferme]); dire('Montre-le à un grand.'); return; }
    var libre = M.libre(j.id), b = [];
    if (!achat || libre >= m.p) b.push(bouton(achat ? 'Je le veux !' : 'Je l’ai fait !', function () { if (!M.demander(j.id, i)) { montrer(m.d, m.n, 'Il y a déjà trop de choses à montrer. Va d’abord voir un grand.', [lien('Je suis un grand', 'bouton fort'), ferme]); return; } peindre(); montrer(0, achat ? 'C’est demandé !' : 'Bravo !', achat ? 'Un grand doit dire oui. Tes points partiront à ce moment-là.' : 'Montre-le à un grand : il te donnera ' + pts(m.p) + '.', [lien('Je suis un grand', 'bouton'), bouton('D’accord', fermer, 'fort')], 'fete'); dire(achat ? 'C’est demandé !' : 'Bravo ! Montre-le à un grand.'); }, 'fort'));
    if (achat) b.push(bouton(m.voeu ? 'Enlever de mes vœux' : 'Dans mes vœux', function () { M.viser(j.id, i); fermer(); if (!m.voeu) vue = 'voeux'; peindre(); window.scrollTo(0, 0); }, libre < m.p && !m.voeu ? 'fort' : ''));
    if (!achat && (M.GUIDE || []).indexOf(i) >= 0) { var g = creer('a', 'Le faire avec moi', 'bouton'); g.href = '../jeu-maison/vrai.html?tache=' + i; b.push(g); }
    b.push(ferme); var t = (achat ? 'Prix : ' + pts(m.p) + '. ' + (libre < m.p ? 'Il t’en manque ' + (m.p - libre) + '. ' : 'Après, il t’en restera ' + (libre - m.p) + '. ') : 'Pour ' + pts(m.p) + '. ') + (m.c || ''); montrer(m.d, m.n, t.trim(), b); dire(m.n + '. ' + t);
  }
  // un essai avec un jouet de la maison (jouets.js) : on devine, on fait, on dit ce qu'on a vu ; un parent dit oui
  function ouvrirJouet(x) {
    if (x.attend) { ouvrir(x.i); return; } var im = window.Jouets.dessin(x.t), un = x.e[4] ? ' À faire avec un grand.' : '';
    function suite() { montrer('etoile', x.e[1], x.e[3] + un, [bouton('Je l’ai essayé !', constat, 'fort'), bouton('Plus tard', fermer)]); $('fImage').innerHTML = im; dire(x.e[3] + un); }
    function constat() { montrer('etoile', x.e[1], 'Alors, avant d’essayer, tu avais deviné ?', [['Oui, juste !', 1], ['Presque', 2], ['Non, surprise !', 3]].map(function (r) { return bouton(r[0], function () { fini(r[1]); }); })); $('fImage').innerHTML = im; dire('Alors, tu avais deviné ?'); }
    function fini(r) { var ok = M.essayer(j.id, x.i, x.e[1], x.e[3], r), n = x.fois ? 5 : 15; peindre(); montrer(ok ? 0 : 'etoile', ok ? 'Bravo !' : 'Attends un peu', ok ? 'Montre-le à un grand : il te donnera ' + pts(n) + '.' : 'Il y a déjà trop de choses à montrer. Va d’abord voir un grand.', [lien('Je suis un grand', 'bouton'), bouton('D’accord', fermer, 'fort')], ok ? 'fete' : ''); dire(ok ? 'Bravo ! Montre-le à un grand.' : 'Va d’abord voir un grand.'); }
    montrer('etoile', x.e[1], x.e[2] + ' Dis ton idée à voix haute.', [bouton('J’ai mon idée', suite, 'fort'), bouton('Fermer', fermer)]); $('fImage').innerHTML = im; dire(x.e[1] + '. ' + x.e[2]);
  }
  function annoncer() {
    var l = M.nouvelles(j.id), prix = l.filter(function (x) { return x.v === 'prix'; }), fini = l.filter(function (x) { return x.v === 'non'; }); if (!l.length) return; l = l.filter(function (x) { return !x.v; }); var oui = l.filter(function (x) { return x.oui && x.p > 0; }), achats = l.filter(function (x) { return x.oui && x.p < 0; }), non = l.filter(function (x) { return !x.oui; }), t = [];
    if (oui.length) t.push(oui.map(function (x) { return x.n + ' : +' + x.p; }).join('. ') + '.'); if (achats.length) t.push('C’est à toi : ' + achats.map(function (x) { return x.n; }).join(', ') + '.'); if (non.length) t.push('Pas encore : ' + non.map(function (x) { return x.n; }).join(', ') + '. Regarde avec un grand ce qui manque.'); if (prix.length === 1) t.push('Ton vœu « ' + prix[0].n + ' » demande ' + pts(prix[0].p) + (prix[0].jour ? ', et c’est pour le ' + laDate(prix[0].jour) : '') + '.'); else if (prix.length) t.push(prix.length + ' vœux ont leurs points : va voir dans « Mes vœux ».'); if (fini.length) t.push('Ce vœu n’est pas possible : ' + fini.map(function (x) { return x.n; }).join(', ') + '. Parles-en avec un grand.');
    var g = oui.reduce(function (s, x) { return s + x.p; }, 0), nom = g ? 'Tu as gagné ' + pts(g) + ' !' : achats.length ? 'C’est d’accord !' : prix.length ? 'Des nouvelles de tes vœux !' : fini.length && !non.length ? 'À propos de ton vœu' : 'On continue !'; montrer(0, nom, t.join(' '), [bouton('Super !', fermer, 'fort')], g || achats.length ? 'fete' : ''); dire(nom);
  }
  document.querySelectorAll('.voies button').forEach(function (b) { b.onclick = function () { vue = b.dataset.vue; combien = 30; peindre(); }; });
  if (/^#(voeux|depenser|comptes)$/.test(location.hash)) vue = location.hash.slice(1); peindre(); annoncer();
  window.addEventListener('pageshow', function (e) { if (e.persisted) location.reload(); });
})();
