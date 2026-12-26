/* La page « Mes points » de l'enfant : gagner (les missions en vrai), dépenser (la boutique), et lire ses comptes. Les règles sont dans missions.js. */
(function () {
  'use strict';
  var J = window.Joueurs, M = window.Missions, $ = function (i) { return document.getElementById(i); }, vue = 'gagner', famille = 'chambre', combien = 30;
  function creer(t, texte, classe) { var e = document.createElement(t); if (texte !== undefined && texte !== '') e.textContent = texte; if (classe) e.className = classe; return e; }
  function pts(n) { return n + (Math.abs(n) > 1 ? ' points' : ' point'); }
  function bouton(texte, f, classe) { var b = creer('button', texte, classe); b.type = 'button'; b.onclick = f; return b; }
  function image(d) { var s = creer('span', '', 'dessin'); s.innerHTML = M.dessin(d); return s; }
  function dire(t) { try { var s = window.speechSynthesis, u, v; if (!s || !window.SpeechSynthesisUtterance) return; s.cancel(); u = new SpeechSynthesisUtterance(t); v = s.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ } }
  window.addEventListener('pagehide', function () { try { window.speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } });
  var j = J && J.possible ? J.actif() : null;
  if (!j) { $('message').hidden = false; $('message').textContent = J && J.possible ? 'Choisis d’abord ton personnage. ' : 'Ce navigateur refuse de garder les parties : il n’y a pas de points ici.'; if (J && J.possible) { var l = creer('a', 'Qui joue ?', 'bouton fort'); l.href = './'; $('message').appendChild(l); } return; }
  $('tout').hidden = false;

  /* ---------- les cartes ---------- */
  function rangEtoiles(n) { var s = creer('span', '', 'rangEtoiles'), k = M.etoiles(n); s.setAttribute('aria-hidden', 'true'); for (var i = 0; i < M.ETOILES.length; i++) s.appendChild(creer('i', '★', i < k ? 'plein' : '')); return s; }
  function carte(m) {
    var achat = m.f === 'boutique', manque = achat && !m.attend ? m.p - M.libre(j.id) : 0, b = bouton('', function () { ouvrir(m.i); }, 'mission' + (m.attend ? ' attend' : '') + (manque > 0 ? ' cher' : ''));
    b.dataset.mission = m.i; b.appendChild(image(m.d)); b.appendChild(creer('span', m.n, 'nom')); b.appendChild(creer('b', (achat ? '' : '+') + m.p, 'prix'));
    if (m.attend) b.appendChild(creer('small', 'À montrer')); else if (achat) b.appendChild(creer('small', manque > 0 ? 'Encore ' + manque : 'Tu peux !')); else b.appendChild(rangEtoiles(m.fois));
    b.setAttribute('aria-label', m.n + ', ' + pts(m.p) + (m.attend ? ', à montrer à un grand' : manque > 0 ? ', il manque ' + pts(manque) : m.fois ? ', fait ' + m.fois + ' fois' : '')); return b;
  }
  function peindre() {
    j = J.un(j.id); var solde = J.compte(j.id).solde, att = M.attente(j.id);
    $('bourse').textContent = ''; $('bourse').appendChild(creer('b', String(solde))); $('bourse').appendChild(creer('span', solde > 1 ? 'points' : 'point'));
    document.querySelectorAll('.voies button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.vue === vue)); }); ['gagner', 'depenser', 'comptes'].forEach(function (v) { $(v).hidden = v !== vue; });
    $('attente').hidden = !att.length; $('attente').textContent = ''; if (att.length) { $('attente').appendChild(creer('span', att.length > 1 ? att.length + ' choses à montrer à un grand' : 'Une chose à montrer à un grand')); var p = creer('a', 'Je suis un grand', 'bouton'); p.href = 'parents.html'; $('attente').appendChild(p); }
    if (vue === 'gagner') {
      var f = $('familles'); f.textContent = '';
      M.FAMILLES.forEach(function (x) { if (!M.liste(j.id, x[0]).length) return; var b = bouton('', function () { famille = x[0]; peindre(); dire(x[1] + '.'); }); b.dataset.famille = x[0]; b.appendChild(image(x[2])); b.appendChild(creer('span', x[1])); b.setAttribute('aria-pressed', String(x[0] === famille)); f.appendChild(b); });
      if (!f.querySelector('[aria-pressed="true"]') && f.firstChild) { famille = f.firstChild.dataset.famille; f.firstChild.setAttribute('aria-pressed', 'true'); }
      var z = $('cartes'); z.textContent = ''; M.liste(j.id, famille).forEach(function (m) { z.appendChild(carte(m)); }); peindreMur();
    } else if (vue === 'depenser') {
      var q = $('boutique'); q.textContent = ''; M.liste(j.id, 'boutique').sort(function (a, b) { return a.p - b.p; }).forEach(function (m) { q.appendChild(carte(m)); }); peindreBut();
    } else peindreComptes();
  }
  // le mur d'escalade : le personnage monte d'une prise à chaque réussite
  function peindreMur() {
    var z = $('mur'); z.hidden = famille !== 'escalade'; if (z.hidden) return; var m = M.mur(j.id), s = '', C = J.COULEURS, i, x, y, ici = [22, 14];
    for (i = 0; i <= m.haut; i++) { x = 24 + i * 30; y = 88 - i * 6.4 + (i % 2 ? 5 : -5); if (i === m.prise) ici = [x, y]; s += i < m.haut ? '<ellipse cx="' + x + '" cy="' + y + '" rx="9" ry="7" fill="' + C[i % 6] + '" stroke="#1d2340" stroke-width="2"' + (i > m.prise ? ' opacity=".55"' : '') + '/>' : '<path d="M' + x + ' ' + (y + 12) + 'V' + (y - 24) + 'h22l-6 7 6 7h-22" fill="#e2543b" stroke="#1d2340" stroke-width="3" stroke-linejoin="round"/>'; }
    z.innerHTML = '<svg viewBox="0 -16 360 132" aria-hidden="true"><path d="M0 116V84L330 4h30v112z" fill="#e3cda8"/><path d="M0 84 330 4h30" fill="none" stroke="#b08d5b" stroke-width="3"/>' + s + '</svg><p></p>';
    var t = creer('div', '', 'grimpe'); t.innerHTML = J.dessin(j, 'tete'); t.style.left = ici[0] / 3.6 + '%'; t.style.top = (ici[1] + 16) / 1.32 + '%'; var c = creer('div', '', 'paroi'); c.appendChild(z.firstChild); c.appendChild(t); z.insertBefore(c, z.firstChild);
    z.lastChild.textContent = (m.sommets ? m.sommets + (m.sommets > 1 ? ' sommets atteints. ' : ' sommet atteint. ') : '') + 'Encore ' + (m.haut - m.prise) + (m.haut - m.prise > 1 ? ' prises' : ' prise') + ' jusqu’au drapeau\u00a0!';
  }
  function peindreBut() {
    var m = M.liste(j.id, 'boutique').filter(function (x) { return x.but; })[0], z = $('but'); z.hidden = !m; if (!m) return; z.textContent = ''; var a = Math.min(m.p, M.libre(j.id)), d = creer('div'), g = creer('div', '', 'jauge'), i = creer('i');
    z.appendChild(image(m.d)); d.appendChild(creer('b', 'Mon but : ' + m.n)); i.style.width = Math.max(2, a / m.p * 100) + '%'; g.appendChild(i); d.appendChild(g); d.appendChild(creer('span', a >= m.p ? 'Tu as assez de points !' : a + ' sur ' + m.p + ' : encore ' + pts(m.p - a) + ' à gagner.')); z.appendChild(d);
  }

  /* ---------- les comptes ---------- */
  function jour(t) { var d = new Date(t); return new Date(d.getFullYear(), d.getMonth(), d.getDate()).getTime(); }
  function nomJour(t) { var a = jour(Date.now()), h = new Date(a); h.setDate(h.getDate() - 1); return t === a ? 'Aujourd’hui' : t === h.getTime() ? 'Hier' : new Date(t).toLocaleDateString('fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }).replace(/^./, function (c) { return c.toUpperCase(); }); }
  function peindreComptes() {
    var b = M.bilan(j.id), z = $('compte'), entre = b.jeux + b.vrai + b.parents, sorti = b.achats + b.perdus; z.textContent = '';
    [['Gagnés dans les jeux', b.jeux, 'gain', '+'], ['Gagnés en vrai', b.vrai, 'gain', '+'], ['Donnés par un parent', b.parents, 'gain', '+'], ['Dépensés', b.achats, 'perte', '−'], ['Perdus', b.perdus, 'perte', '−']].forEach(function (x) { if (!x[1] && !/jeux|vrai|Dép/.test(x[0])) return; var r = creer('div'); r.appendChild(creer('span', x[0])); r.appendChild(creer('b', (x[1] ? x[3] : '') + x[1], x[2])); z.appendChild(r); });
    var r = creer('div', '', 'reste'); r.appendChild(creer('span', 'Il me reste')); r.appendChild(creer('b', String(b.solde))); z.appendChild(r);
    $('phrase').textContent = 'J’ai gagné ' + entre + (sorti ? ', il est sorti ' + sorti : ', rien n’est sorti') + ' : ' + entre + ' − ' + sorti + ' = ' + b.solde + '.';
    // sept jours : une barre verte pour ce qui est entré, une rouge pour ce qui est sorti
    var s = $('semaine'), jours = [], vifs = b.lignes.filter(function (x) { return x.q !== 'annule' && !x.annulee; }), haut = 1; s.textContent = '';
    for (var i = 6; i >= 0; i--) { var d = new Date(jour(Date.now())); d.setDate(d.getDate() - i); jours.push({ t: d.getTime(), n: d.toLocaleDateString('fr-FR', { weekday: 'short' }).replace('.', ''), e: 0, s: 0 }); }
    vifs.forEach(function (x) { var t = jour(x.t); jours.forEach(function (d) { if (d.t === t) { if (x.p > 0) d.e += x.p; else d.s -= x.p; } }); }); jours.forEach(function (d) { haut = Math.max(haut, d.e, d.s); });
    jours.forEach(function (d) { var c = creer('div'), v = creer('div', '', 'barres'); [['e', 'gain', '+'], ['s', 'perte', '−']].forEach(function (k) { var o = creer('div', '', k[1]); if (d[k[0]]) { o.appendChild(creer('small', k[2] + d[k[0]])); var i2 = creer('i'); i2.style.height = Math.max(4, d[k[0]] / haut * 74) + 'px'; o.appendChild(i2); } v.appendChild(o); }); c.appendChild(v); c.appendChild(creer('span', d.n)); s.appendChild(c); });
    var g = $('lignes'), dernier = null; g.textContent = ''; var toutes = vifs.slice().reverse();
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
    if (achat) b.push(bouton(m.but ? 'Ce n’est plus mon but' : 'C’est mon but', function () { M.viser(j.id, i); fermer(); peindre(); window.scrollTo(0, 0); }, libre < m.p && !m.but ? 'fort' : ''));
    b.push(ferme); var t = (achat ? 'Prix : ' + pts(m.p) + '. ' + (libre < m.p ? 'Il t’en manque ' + (m.p - libre) + '. ' : 'Après, il t’en restera ' + (libre - m.p) + '. ') : 'Pour ' + pts(m.p) + '. ') + (m.c || ''); montrer(m.d, m.n, t.trim(), b); dire(m.n + '. ' + t);
  }
  function annoncer() {
    var l = M.nouvelles(j.id); if (!l.length) return; var oui = l.filter(function (x) { return x.oui && x.p > 0; }), achats = l.filter(function (x) { return x.oui && x.p < 0; }), non = l.filter(function (x) { return !x.oui; }), t = [];
    if (oui.length) t.push(oui.map(function (x) { return x.n + ' : +' + x.p; }).join('. ') + '.'); if (achats.length) t.push('C’est à toi : ' + achats.map(function (x) { return x.n; }).join(', ') + '.'); if (non.length) t.push('Pas encore : ' + non.map(function (x) { return x.n; }).join(', ') + '. Regarde avec un grand ce qui manque.');
    var g = oui.reduce(function (s, x) { return s + x.p; }, 0), nom = g ? 'Tu as gagné ' + pts(g) + ' !' : achats.length ? 'C’est d’accord !' : 'On continue !'; montrer(0, nom, t.join(' '), [bouton('Super !', fermer, 'fort')], g || achats.length ? 'fete' : ''); dire(nom);
  }
  document.querySelectorAll('.voies button').forEach(function (b) { b.onclick = function () { vue = b.dataset.vue; combien = 30; peindre(); }; });
  if (/^#(depenser|comptes)$/.test(location.hash)) vue = location.hash.slice(1); peindre(); annoncer();
  window.addEventListener('pageshow', function (e) { if (e.persisted) location.reload(); });
})();
