/* L'accueil : le monde des jeux. Le héros propose une suite, onze îles se touchent, et la recherche trouve tout.
 * Îles et jeux : monde.js ; titres et phrases : ile-des-jeux/jeux.js. Rien à écrire ici quand un jeu arrive. L'adresse dit où l'on est (#ile-musique, #tous) : le bouton « retour » de la tablette marche.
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
  function suivre(a, d) { a.href = '../' + d + '/'; a.addEventListener('click', function () { garder('jeux-derniers', [d].concat(derniers().filter(function (x) { return x !== d; })).slice(0, 40)); if (window.RETOUR) RETOUR.noter('sommaire', d); }); return a; }

  /* ---------- la voix, pour qui ne lit pas encore ---------- */
  var parle = false, PORTE = '<svg viewBox="0 0 24 24" width="24" height="24" aria-hidden="true"><path d="M3.500 9.500h3.600L12 5.400v13.200l-4.900-4.100H3.500z" fill="currentColor"/><path d="M15.400 9.200a4 4 0 0 1 0 5.600M18 6.600a7.600 7.600 0 0 1 0 10.800"/></svg>'; try { parle = !!window.speechSynthesis && typeof SpeechSynthesisUtterance === 'function'; } catch (e) { /* pas de voix */ }
  function dire(t) { if (!parle) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; u.rate = 0.92; speechSynthesis.speak(u); } catch (e) { /* on lit */ } }
  window.addEventListener('pagehide', function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } });
  function ecoute(li, titre, phrase) { if (!parle) return; var b = el('button', 'ecoute'); b.type = 'button'; b.innerHTML = PORTE; b.tabIndex = -1; b.setAttribute('aria-label', 'Écouter : ' + titre); b.addEventListener('click', function () { dire(titre + '. ' + phrase); }); li.appendChild(b); }

  var venu = window.RETOUR && RETOUR.venu();

  /* ---------- le héros : une suite claire, une surprise, l'aventure ---------- */
  var j = JR && JR.possible ? JR.actif() : null, vus = derniers().filter(function (d) { return ou[d]; });
  if (JR) JR.pastille($('#qui'));
  function propose(d, petit, or, titre) { var a = suivre(el('a', 'carte' + (or ? ' or' : '')), d), t = el('span'); a.appendChild(image(maquette(d), 300, 260, true)); t.appendChild(el('small', '', petit)); t.appendChild(document.createTextNode(titre || jeu[d].titre)); a.appendChild(t); a.dataset.jeu = d; $('#propose').appendChild(a); return a; }
  // une idée nouvelle : un jeu jamais ouvert, d'une île peu visitée ; elle change chaque jour, pas à chaque visite
  function surprise() {
    var p = j ? JR.palier(j) : '4', depart = (D.depart[p] || []).filter(function (d) { return vus.indexOf(d) < 0 && ou[d]; }); if (depart.length) return depart[0];
    var par = {}; vus.forEach(function (d) { par[ou[d]] = (par[ou[d]] || 0) + 1; }); var t = M.ilots.slice().sort(function (a, b) { return (par[a.id] || 0) / a.jeux.length - (par[b.id] || 0) / b.jeux.length; }), jour = Math.floor(Date.now() / 864e5);
    for (var i = 0; i < t.length; i++) { var l = t[(i + jour) % 3 < t.length && i < 3 ? (i + jour) % 3 : i].jeux.filter(function (d) { return vus.indexOf(d) < 0; }); if (l.length) return l[0]; } return vus[vus.length - 1];
  }
  $('#perso').innerHTML = JR ? JR.dessin(j || { perso: 'renard', couleur: JR.COULEURS[0], tenue: {} }) : '';
  if (!j && JR && JR.possible) {
    $('#bonjour').textContent = 'Bonjour ! Et toi, qui es-tu ?'; var moi = el('a', 'carte or'); moi.id = 'choisirMoi'; moi.href = '../joueurs/'; moi.appendChild(document.createTextNode('Choisir mon personnage')); moi.style.paddingLeft = '24px'; $('#propose').appendChild(moi); propose(surprise(), 'Essayer tout de suite');
  } else {
    var s = surprise(); $('#bonjour').textContent = (j ? 'Bonjour ' + j.nom + ' ! ' : 'Bonjour ! ') + (vus.length ? 'On continue ?' : 'Par quoi commence-t-on ?');
    if (vus.length) propose(vus[0], 'Je continue', true); propose(s, vus.length ? 'À découvrir' : 'Pour commencer', !vus.length); propose('academia', 'La grande aventure');
  }
  if ($('#defiJour')) suivre($('#defiJour'), 'jeu-defi');      // le défi du jour : son titre et son image viennent de jeu-defi/jour.js
  $('#perso').addEventListener('click', function () { if (window.Scene3D && Scene3D.pret()) Scene3D.jouer(['saute', 'danse', 'salue'][Math.floor(Math.random() * 3)]); dire($('#bonjour').textContent); });
  // le personnage en 3D vient ensuite, quand la page est prête ; sans 3D, ou pour économiser les données, le dessin reste
  document.addEventListener('scene3d', function () { Scene3D.montrer($('#perso'), j || { perso: 'renard', couleur: JR.COULEURS[0], tenue: {} }); });
  window.addEventListener('load', function () { if (!JR || !JR.possible || navigator.connection && navigator.connection.saveData) return; setTimeout(function () { var x = document.createElement('script'); x.type = 'module'; x.src = '../joueurs/scene.js'; document.body.appendChild(x); }, 500); });

  /* ---------- les îles ---------- */
  M.ilots.forEach(function (x) { var li = el('li'), b = el('button'); b.type = 'button'; b.dataset.ile = x.id; b.appendChild(image('monde/ilot-' + x.id + '.webp', 640, 480, true)); b.appendChild(el('b', '', x.nom)); b.addEventListener('click', function () { aller('#ile-' + x.id); }); li.appendChild(b); $('#ilots').appendChild(li); });
  // au-dessus des îles, le ciel qui les relie toutes
  (function () { var li = el('li', 'ciel'), a = el('a'); a.href = '../univers/'; a.appendChild(image('monde/ilot-univers.webp', 640, 480, true)); a.appendChild(el('b', '', 'L’univers')); li.appendChild(a); $('#ilots').appendChild(li); })();
  // de retour d'un jeu : ce qui le prolonge, en haut de son île
  function suiteDe(d) {
    var li = el('li', 'suite'), z = el('div'); li.appendChild(el('strong', '', 'Et maintenant ?')); M.suites[d].forEach(function (s) { var a = suivre(el('a', 'carte'), s[0]), t = el('span'); a.dataset.suite = s[0]; a.appendChild(image(maquette(s[0]), 300, 260, true)); t.appendChild(document.createTextNode(s[1])); a.appendChild(t); z.appendChild(a); });
    li.appendChild(z); ecoute(li, 'Et maintenant ?', M.suites[d].map(function (s) { return s[1]; }).join('. Ou bien : ')); return li;
  }
  function ouvrirIle(x) {
    var z = $('#ilotJeux'), v = derniers(), neuf = x.jeux.filter(function (d) { return v.indexOf(d) < 0; })[0]; $('#ilotNom').textContent = x.nom; $('#ilot').style.setProperty('--c', x.couleur); $('#ilotVue').src = 'monde/ilot-' + x.id + '.webp'; z.textContent = '';
    var r = venu && venu.dossier; if (r && ou[r] === x.id && M.suites[r]) z.appendChild(suiteDe(r));
    x.jeux.forEach(function (d) { var li = el('li'), a = suivre(el('a', d === neuf ? 'ici' : ''), d); a.dataset.jeu = d; a.appendChild(image(maquette(d), 300, 260, true)); if (d === neuf) a.appendChild(el('em', '', v.length ? 'À découvrir' : 'Pour commencer')); a.appendChild(el('b', '', jeu[d].titre)); a.appendChild(el('span', '', jeu[d].texte)); li.appendChild(a); ecoute(li, jeu[d].titre, jeu[d].texte); z.appendChild(li); });
  }

  /* ---------- la recherche ---------- */
  var liste = $('#liste'), champ = $('.cherche input'), tuiles = [], la = {};
  function ranger(li) { var a = li.querySelector('a'), d = a.getAttribute('href').replace(/^\.\.\//, '').replace(/\/$/, ''), t = a.querySelector('b').textContent, p = a.querySelector('span').textContent; suivre(a, d); la[d] = 1; ecoute(li, t, p); tuiles.push({ li: li, mots: ' ' + sansAccent(t + ' ' + p + ' ' + (ou[d] ? ile[ou[d]].nom : '') + ' ' + (jeu[d] && D.lieux[jeu[d].lieu] || '')) }); }
  [].slice.call(liste.children).forEach(ranger);
  D.jeux.forEach(function (x) { if (la[x.dossier]) return; var li = el('li'), a = el('a', 'jeu'); a.href = '../' + x.dossier + '/'; a.appendChild(image(x.apercu || 'apercus/' + x.dossier + '.jpg', 640, 360)); a.appendChild(el('b', '', x.titre)); a.appendChild(el('span', '', x.texte)); li.appendChild(a); liste.appendChild(li); ranger(li); });
  function filtrer() { var mots = sansAccent(champ.value).split(/\s+/).filter(Boolean), n = 0; tuiles.forEach(function (t) { var oui = mots.every(function (m) { return t.mots.indexOf(' ' + m.replace(/(.{3})[sx]$/, '$1')) >= 0; }); t.li.hidden = !oui; if (oui) n++; }); $('.trouve').textContent = !mots.length ? '' : n ? n + (n > 1 ? ' jeux trouvés.' : ' jeu trouvé.') : 'Aucun jeu trouvé. Essaie un autre mot, ou choisis une île.'; }
  champ.addEventListener('input', filtrer); champ.addEventListener('keydown', function (e) { if (e.key === 'Enter') champ.blur(); }); $('#chercher').addEventListener('click', function () { aller('#tous'); });

  /* ---------- d'une page à l'autre ---------- */
  var chezNous = false, avant = null;      // chezNous : la page ouverte l'a été ici, donc « retour » suffit pour la fermer
  function aller(h) { avant = document.activeElement; chezNous = true; location.hash = h; }
  function montrer() {
    var h = location.hash, x = /^#ile-/.test(h) && ile[h.slice(5)], t = h === '#tous'; if (x) ouvrirIle(x); if (t) { champ.value = ''; filtrer(); }
    $('#ilot').hidden = !x; $('#tous').hidden = !t; $('#monde').inert = !!(x || t); document.body.classList.toggle('ouvert', !!(x || t)); if (x || t) { var p = x ? $('#ilot') : $('#tous'); p.scrollTop = 0; $(x ? '#ilotNom' : '#tousNom').focus({ preventScroll: true }); } else if (avant) { avant.focus({ preventScroll: true }); avant = null; }
  }
  function fermer() { dire(''); if (chezNous) { chezNous = false; history.back(); } else { history.replaceState(null, '', location.pathname + location.search); montrer(); } }
  [].forEach.call(document.querySelectorAll('.retour'), function (b) { b.addEventListener('click', fermer); }); document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && document.body.classList.contains('ouvert')) fermer(); });
  window.addEventListener('hashchange', montrer);
  // de retour d'un jeu : son île se rouvre, sur sa maquette
  if (venu && venu.de === 'sommaire' && ou[venu.dossier] && !location.hash) history.replaceState(null, '', '#ile-' + ou[venu.dossier]);
  montrer(); if (venu && ou[venu.dossier]) { var r = $('#ilotJeux [data-jeu="' + venu.dossier + '"]'); if (r) { var u = $('#ilotJeux .suite'); (u || r).scrollIntoView({ block: u ? 'start' : 'center' }); (u ? u.querySelector('a') : r).focus({ preventScroll: true }); } }
})();
