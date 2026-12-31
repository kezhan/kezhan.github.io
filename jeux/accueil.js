/* L'accueil : le monde des jeux. L'ensemble d'abord : quatre terres, et leurs îles. Puis ce qui relie : des questions suivies de jeu en jeu. Puis le détail : chaque île, chaque jeu. Le héros propose une suite, la recherche trouve tout.
 * Terres, îles, fils et jeux : monde.js ; titres et phrases : ile-des-jeux/jeux.js. Rien à écrire ici quand un jeu arrive. L'adresse dit où l'on est (#terre-arts, #ile-musique, #fil-note, #tous) : le bouton « retour » de la tablette marche.
 * Sans script, la liste de tous les jeux reste là. */
(function () {
  'use strict';
  var D = window.ILE_DES_JEUX, M = window.MONDE, JR = window.Joueurs, $ = function (s) { return document.querySelector(s); }, jeu = {}, ile = {}, ou = {};
  function lire(k, d) { try { return JSON.parse(localStorage.getItem(k)) || d; } catch (e) { return d; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* tant pis */ } }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = t; return e; }
  function image(src, l, h, tot) { var i = el('img'); i.alt = ''; i.width = l; i.height = h; i.decoding = 'async'; if (!tot) i.loading = 'lazy'; i.src = src; return i; }
  function sansAccent(t) { t = t.toLowerCase().replace(/œ/g, 'oe').replace(/[’']/g, ' '); return t.normalize ? t.normalize('NFD').replace(/[\u0300-\u036f]/g, '') : t; }
  D.jeux.forEach(function (j) { jeu[j.dossier] = j; }); M.ilots.forEach(function (x) { ile[x.id] = x; x.jeux.forEach(function (d) { ou[d] = x.id; }); });
  function derniers() { var v = lire('jeux-derniers', []); return Array.isArray(v) ? v.filter(function (d) { return jeu[d]; }) : []; }
  function maquette(d) { return ou[d] ? 'monde/' + d + '.webp' : d === 'academia' ? 'monde/academia.webp' : 'apercus/' + d + '.jpg'; }
  // ouvrir un jeu : on le retient, et retour.js saura ramener au même endroit
  function suivre(a, d) { a.href = '../' + d + '/'; a.addEventListener('click', function () { garder('jeux-derniers', [d].concat(derniers().filter(function (x) { return x !== d; })).slice(0, 200)); if (window.RETOUR) RETOUR.noter('sommaire', d); }); return a; }

  // avec qui ce jeu se joue, à l'âge du joueur choisi (joueurs/avec.js) ; sans joueur, comme pour un petit
  function avecQui(a, d) { var e = window.AVEC && AVEC.etiquette(d, j ? JR.age(j) : 4); if (e) a.appendChild(e); }

  /* ---------- la voix, pour qui ne lit pas encore ---------- */
  var parle = false, PORTE = '<svg viewBox="0 0 24 24" width="24" height="24" aria-hidden="true"><path d="M3.500 9.500h3.600L12 5.400v13.200l-4.900-4.100H3.500z" fill="currentColor"/><path d="M15.400 9.200a4 4 0 0 1 0 5.600M18 6.600a7.600 7.600 0 0 1 0 10.800"/></svg>'; try { parle = !!window.speechSynthesis && typeof SpeechSynthesisUtterance === 'function'; } catch (e) { /* pas de voix */ }
  function dire(t) { if (!parle) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; u.rate = 0.92; speechSynthesis.speak(u); } catch (e) { /* on lit */ } }
  window.addEventListener('pagehide', function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } });
  function ecoute(li, titre, phrase) { if (!parle) return; var b = el('button', 'ecoute'); b.type = 'button'; b.innerHTML = PORTE; b.tabIndex = -1; b.setAttribute('aria-label', 'Écouter : ' + titre); b.addEventListener('click', function () { dire(titre + '. ' + phrase); }); li.appendChild(b); }

  var venu = window.RETOUR && RETOUR.venu();

  /* ---------- le héros : une suite claire, une surprise, l'aventure ---------- */
  var j = JR && JR.possible ? JR.actif() : null, vus = derniers().filter(function (d) { return ou[d]; });
  if (JR) { JR.pastille($('#qui')); if (JR.boutonLangue) $('#qui').insertAdjacentElement('afterend', JR.boutonLangue()); }
  function propose(d, petit, or, titre) { var a = suivre(el('a', 'carte' + (or ? ' or' : '')), d), t = el('span'); a.appendChild(image(maquette(d), 300, 260, true)); t.appendChild(el('small', '', petit)); t.appendChild(document.createTextNode(titre || jeu[d].titre)); a.appendChild(t); a.dataset.jeu = d; $('#propose').appendChild(a); return a; }
  // une idée nouvelle : un jeu jamais ouvert, d'une île peu visitée ; elle change chaque jour, pas à chaque visite
  function surprise() {
    var p = j ? JR.palier(j) : '4', depart = (D.depart[p] || []).filter(function (d) { return vus.indexOf(d) < 0 && ou[d]; }); if (depart.length) return depart[0];
    var par = {}; vus.forEach(function (d) { par[ou[d]] = (par[ou[d]] || 0) + 1; }); var t = M.ilots.slice().sort(function (a, b) { return (par[a.id] || 0) / a.jeux.length - (par[b.id] || 0) / b.jeux.length; }), jour = Math.floor(Date.now() / 864e5);
    for (var i = 0; i < t.length; i++) { var l = t[(i + jour) % 3 < t.length && i < 3 ? (i + jour) % 3 : i].jeux.filter(function (d) { return vus.indexOf(d) < 0; }); if (l.length) return l[0]; } return vus[vus.length - 1];
  }
  $('#perso').innerHTML = JR ? JR.dessin(j || { perso: 'renard', couleur: JR.COULEURS[0], tenue: {} }) : '';
  var corps = j && JR.lire('joueurs-corps', null); if (corps && corps.id === j.id && corps.s === JR.signature(j) && /^data:image\//.test(corps.u)) { var ph = document.createElement('img'); ph.src = corps.u; ph.alt = ''; $('#perso').textContent = ''; $('#perso').appendChild(ph); }      // la 3D de la dernière visite, tout de suite
  if (!j && JR && JR.possible) {
    $('#bonjour').textContent = 'Bonjour ! Et toi, qui es-tu ?'; var moi = el('a', 'carte or'); moi.id = 'choisirMoi'; moi.href = '../joueurs/'; moi.appendChild(document.createTextNode('Choisir mon personnage')); moi.style.paddingLeft = '24px'; $('#propose').appendChild(moi); propose(surprise(), 'Essayer tout de suite');
  } else {
    var s = surprise(); $('#bonjour').textContent = (j ? 'Bonjour ' + j.nom + ' ! ' : 'Bonjour ! ') + (vus.length ? 'On continue ?' : 'Par quoi commence-t-on ?');
    if (vus.length) propose(vus[0], 'Je continue', true); propose(s, vus.length ? 'À découvrir' : 'Pour commencer', !vus.length); propose('academia', 'La grande aventure');
  }
  $('#versSport').addEventListener('click', function () { aller('#ile-sport'); });
  if ($('#defiJour')) suivre($('#defiJour'), 'jeu-defi');      // le défi du jour : son titre et son image viennent de jeu-defi/jour.js
  $('#perso').addEventListener('click', function () { if (window.Scene3D && Scene3D.pret()) Scene3D.jouer(['saute', 'danse', 'salue'][Math.floor(Math.random() * 3)]); dire($('#bonjour').textContent); });
  // le personnage en 3D vient ensuite, quand la page est prête ; sans 3D, le dessin reste. (Chrome annonce « économiser les données » sur bien des téléphones : on ne s'en sert plus pour refuser la 3D.)
  document.addEventListener('scene3d', function () { Scene3D.montrer($('#perso'), j || { perso: 'renard', couleur: JR.COULEURS[0], tenue: {} }); });
  window.addEventListener('load', function () { if (!JR || !JR.possible) return; setTimeout(function () { var x = document.createElement('script'); x.type = 'module'; x.src = '../joueurs/scene.js'; document.body.appendChild(x); }, 60); });

  /* ---------- les îles ---------- */
  var BALLON = '<svg class="signe" viewBox="0 0 24 24" aria-hidden="true"><circle cx="12" cy="12" r="9.500" fill="#fff"/><path d="M12 7.800l4 2.900-1.500 4.700h-5L8 10.700z" fill="currentColor"/><path d="M12 7.800V2.800M16 10.700l4.900-1.600M14.500 15.400l3 4M9.500 15.400l-3 4M8 10.700L3.100 9.100"/></svg>';
  var terre = {}, fil = {}, surFil = '';      // surFil : la question suivie en ce moment, pour y revenir après le jeu
  function vuDe(l) { var v = derniers(); return l.filter(function (d) { return v.indexOf(d) >= 0; }).length; }
  function ouvre(h, c) { var b = el('button', c); b.type = 'button'; b.addEventListener('click', function () { aller(h); }); return b; }
  M.terres.forEach(function (t) {
    terre[t.id] = t; var li = el('li'), b = ouvre('#terre-' + t.id, 'grande'), u = el('ul', 'ilots'); li.style.setProperty('--fort', t.fort); b.dataset.terre = t.id; b.appendChild(image('monde/terre-' + t.id + '.webp', 1200, 540, true)); b.appendChild(el('b', '', t.nom)); li.appendChild(b);
    t.ilots.forEach(function (i) { var l = el('li'), c = ouvre('#ile-' + i); c.dataset.ile = i; var nom = el('span', '', ile[i].nom); if (ile[i].signe === 'ballon') nom.insertAdjacentHTML('afterbegin', BALLON); c.appendChild(nom); l.appendChild(c); u.appendChild(l); }); li.appendChild(u); $('#terres').appendChild(li);
  });
  function ouvrirTerre(t) {
    $('#terre').style.setProperty('--c', t.fort); $('#terreNom').textContent = t.nom; $('#terreDit').textContent = t.dit; $('#terreVue').src = 'monde/terre-' + t.id + '.webp'; var z = $('#terreIlots'); z.textContent = '';
    t.ilots.forEach(function (i) {
      var x = ile[i], li = el('li'), b = ouvre('#ile-' + i, 'ilotCarte'), m = el('span', 'mots'), r = el('span', 'rang'), n = vuDe(x.jeux); b.dataset.vers = i; b.appendChild(image('monde/ilot-' + i + '.webp', 640, 480, true)); m.appendChild(el('b', '', x.nom)); m.appendChild(el('small', '', x.jeux.length + ' jeux' + (n ? ', ' + n + ' déjà ouvert' + (n > 1 ? 's' : '') : '')));
      x.jeux.slice(0, 5).forEach(function (d) { r.appendChild(image(maquette(d), 300, 260)); }); m.appendChild(r); b.appendChild(m); li.appendChild(b); z.appendChild(li);
    });
  }

  /* ---------- les fils : une question, quatre jeux qui se répondent ---------- */
  function insecable(t) { return t.replace(/-/g, '-\u2060'); }      // « raconte-t-on » ne se coupe pas en deux
  function carteFil(f) {
    var li = el('li'), b = ouvre('#fil-' + f.id, 'carteFil'), r = el('span', 'chaine'), v = derniers(); b.dataset.fil = f.id; b.appendChild(el('b', '', insecable(f.nom)));
    f.pas.forEach(function (p) { var s = el('span', v.indexOf(p[0]) >= 0 ? 'vu' : ''); s.appendChild(image('apercus/' + p[0] + '.jpg', 640, 360)); r.appendChild(s); }); b.appendChild(r); li.appendChild(b); return li;
  }
  M.fils.forEach(function (f) { fil[f.id] = f; });
  // les fils commencés d'abord, puis les autres, qui tournent avec les jours
  (function () { var n = M.fils.length, jour = Math.floor(Date.now() / 864e5) % n, l = M.fils.map(function (f, i) { var c = vuDe(f.pas.map(function (p) { return p[0]; })); return { f: f, r: (c && c < 4 ? 0 : n) + (i - jour + n) % n }; }); l.sort(function (a, b) { return a.r - b.r; }).forEach(function (x, i) { var li = carteFil(x.f); li.hidden = i > 5; $('#fils ul').appendChild(li); }); $('#plusFils').addEventListener('click', function () { var c = [].slice.call(document.querySelectorAll('#fils li[hidden]')); c.forEach(function (li) { li.hidden = false; }); this.hidden = true; c[0].firstChild.focus({ preventScroll: true }); }); })();
  function ouvrirFil(f) {
    var z = $('#filPas'), v = derniers(), ici = f.pas.filter(function (p) { return v.indexOf(p[0]) < 0; })[0]; $('#filNom').textContent = insecable(f.nom); z.textContent = '';
    f.pas.forEach(function (p, i) { var li = el('li', (v.indexOf(p[0]) >= 0 ? 'vu' : '') + (p === ici ? ' ici' : '')), a = suivre(el('a'), p[0]), t = el('span', 'mots'); a.dataset.jeu = p[0]; a.addEventListener('click', function () { noterFil(f.id); }); a.appendChild(el('i', '', i + 1)); a.appendChild(image('apercus/' + p[0] + '.jpg', 640, 360, true)); t.appendChild(el('b', '', p[1])); t.appendChild(el('small', '', jeu[p[0]].titre)); a.appendChild(t); li.appendChild(a); ecoute(li, p[1], jeu[p[0]].titre); z.appendChild(li); });
    var u = $('#autres'); u.textContent = ''; var k = M.fils.indexOf(f); [1, 2, 3].forEach(function (n) { u.appendChild(carteFil(M.fils[(k + n) % M.fils.length])); });
  }
  function noterFil(id) { try { sessionStorage.setItem('jeux-fil', id); } catch (e) { /* on reviendra sur l'île */ } }
  // de retour d'un jeu : ce qui le prolonge, en haut de son île
  function suiteDe(d) {
    var li = el('li', 'suite'), z = el('div'); li.appendChild(el('strong', '', 'Et maintenant ?')); M.suites[d].forEach(function (s) { var a = suivre(el('a', 'carte'), s[0]), t = el('span'); a.dataset.suite = s[0]; a.appendChild(image(maquette(s[0]), 300, 260, true)); t.appendChild(document.createTextNode(s[1])); a.appendChild(t); z.appendChild(a); });
    li.appendChild(z); ecoute(li, 'Et maintenant ?', M.suites[d].map(function (s) { return s[1]; }).join('. Ou bien : ')); return li;
  }
  function ouvrirIle(x) {
    var z = $('#ilotJeux'), v = derniers(), neuf = x.jeux.filter(function (d) { return v.indexOf(d) < 0; })[0]; $('#ilotNom').textContent = x.nom; $('#ilot').style.setProperty('--c', x.couleur); $('#ilotVue').src = 'monde/ilot-' + x.id + '.webp'; z.textContent = '';
    var r = venu && venu.dossier; if (r && ou[r] === x.id && M.suites[r]) z.appendChild(suiteDe(r));
    if (x.portes) { var lp = el('li', 'portes'); x.portes.forEach(function (p) { var c = el('div', 'porte'), a = suivre(el('a'), p[0].split('/')[0]), t = el('span'); a.href = '../' + p[0]; a.dataset.porte = p[0]; a.appendChild(image('monde/' + p[3] + '.webp', 640, 360, true)); t.appendChild(el('b', '', insecable(p[1]))); t.appendChild(el('small', '', p[2])); a.appendChild(t); c.appendChild(a); ecoute(c, p[1], p[2]); lp.appendChild(c); }); z.appendChild(lp); }
    var q = M.fils.filter(function (f) { return f.pas.some(function (p) { return ou[p[0]] === x.id; }); }), u = $('#ilotFils ul'); u.textContent = ''; $('#ilotFils').hidden = !q.length; q.slice(0, 3).forEach(function (f) { u.appendChild(carteFil(f)); });
    x.jeux.forEach(function (d) { var li = el('li'), a = suivre(el('a', d === neuf ? 'ici' : ''), d); a.dataset.jeu = d; a.appendChild(image(maquette(d), 300, 260, true)); if (d === neuf) a.appendChild(el('em', '', v.length ? 'À découvrir' : 'Pour commencer')); a.appendChild(el('b', '', jeu[d].titre)); a.appendChild(el('span', '', jeu[d].texte)); avecQui(a, d); li.appendChild(a); ecoute(li, jeu[d].titre, jeu[d].texte); z.appendChild(li); });
  }

  /* ---------- la recherche ---------- */
  var liste = $('#liste'), champ = $('.cherche input'), tuiles = [], la = {};
  // dans une autre langue, on cherche aussi avec ses mots
  function ranger(li) { var a = li.querySelector('a'), d = a.getAttribute('href').replace(/^\.\.\//, '').replace(/\/$/, ''), t = a.querySelector('b').textContent, p = a.querySelector('span').textContent; suivre(a, d); avecQui(a, d); la[d] = 1; ecoute(li, t, p); tuiles.push({ li: li, mots: ' ' + sansAccent(t + ' ' + p + ' ' + (M.mots && M.mots[d] || '') + ' ' + (ou[d] ? ile[ou[d]].nom : '') + ' ' + (jeu[d] && D.lieux[jeu[d].lieu] || '') + (window.Langues ? ' ' + Langues.t(t) + ' ' + Langues.t(p) + ' ' + Langues.t(M.mots && M.mots[d] || '') : '')) }); }
  [].slice.call(liste.children).forEach(ranger);
  D.jeux.forEach(function (x) { if (la[x.dossier]) return; var li = el('li'), a = el('a', 'jeu'); a.href = '../' + x.dossier + '/'; a.appendChild(image(x.apercu || 'apercus/' + x.dossier + '.jpg', 640, 360)); a.appendChild(el('b', '', x.titre)); a.appendChild(el('span', '', x.texte)); li.appendChild(a); liste.appendChild(li); ranger(li); });
  function filtrer() { var mots = sansAccent(champ.value).split(/\s+/).filter(Boolean), n = 0; tuiles.forEach(function (t) { var oui = mots.every(function (m) { return t.mots.indexOf(' ' + m.replace(/(.{3})[sx]$/, '$1')) >= 0; }); t.li.hidden = !oui; if (oui) n++; }); $('.trouve').textContent = !mots.length ? '' : n ? n + (n > 1 ? ' jeux trouvés.' : ' jeu trouvé.') : 'Aucun jeu trouvé. Essaie un autre mot, ou choisis une terre.'; }
  champ.addEventListener('input', filtrer); champ.addEventListener('keydown', function (e) { if (e.key === 'Enter') champ.blur(); }); $('#chercher').addEventListener('click', function () { aller('#tous'); });

  /* ---------- d'une page à l'autre ---------- */
  var chezNous = false, avant = null;      // chezNous : la page ouverte l'a été ici, donc « retour » suffit pour la fermer
  function aller(h) { if (!document.body.classList.contains('ouvert')) avant = document.activeElement; chezNous = true; location.hash = h; }
  function montrer() {
    var h = location.hash, m = /^#(terre|ile|fil)-(.+)$/.exec(h), quoi = m && ({ terre: terre, ile: ile, fil: fil })[m[1]][m[2]] ? m[1] : h === '#tous' ? 'tous' : '', page = { terre: '#terre', ile: '#ilot', fil: '#fil', tous: '#tous' };
    if (quoi === 'terre') ouvrirTerre(terre[m[2]]); if (quoi === 'ile') ouvrirIle(ile[m[2]]); if (quoi === 'fil') ouvrirFil(fil[m[2]]); if (quoi === 'tous') { champ.value = ''; filtrer(); }
    for (var k in page) $(page[k]).hidden = k !== quoi; $('#monde').inert = !!quoi; document.body.classList.toggle('ouvert', !!quoi);
    if (quoi) { $(page[quoi]).scrollTop = 0; $({ terre: '#terreNom', ile: '#ilotNom', fil: '#filNom', tous: '#tousNom' }[quoi]).focus({ preventScroll: true }); } else if (avant) { avant.focus({ preventScroll: true }); avant = null; }
  }
  function fermer() { dire(''); if (chezNous) { chezNous = false; history.back(); } else { history.replaceState(null, '', location.pathname + location.search); montrer(); } }
  [].forEach.call(document.querySelectorAll('.retour'), function (b) { b.addEventListener('click', fermer); }); document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && document.body.classList.contains('ouvert')) fermer(); });
  window.addEventListener('hashchange', montrer);
  // de retour d'un jeu : la question que l'on suivait se rouvre ; sinon son île, sur sa maquette
  try { surFil = sessionStorage.getItem('jeux-fil') || ''; sessionStorage.removeItem('jeux-fil'); } catch (e) { /* tant pis */ }
  if (venu && venu.de === 'sommaire' && fil[surFil] && !location.hash && fil[surFil].pas.some(function (p) { return p[0] === venu.dossier; })) history.replaceState(null, '', '#fil-' + surFil);
  if (venu && venu.de === 'sommaire' && ou[venu.dossier] && !location.hash) history.replaceState(null, '', '#ile-' + ou[venu.dossier]);
  montrer(); if (venu && ou[venu.dossier]) { var r = $('#ilotJeux [data-jeu="' + venu.dossier + '"]'); if (r) { var u = $('#ilotJeux .suite'); (u || r).scrollIntoView({ block: u ? 'start' : 'center' }); (u ? u.querySelector('a') : r).focus({ preventScroll: true }); } }
})();
