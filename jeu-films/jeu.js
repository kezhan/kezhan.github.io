/* Le petit cinéma : l'affiche du jour, les autres films, la salle, et la page de fin (l'œuvre entière et vraie, l'essai à faire à la maison).
 * Gardé sur l'appareil : films-v1 { faits: { film: 1 } } (joueurs.js en fait des points) ; films-v1-journal { muet, sansMusique, st, lent, ou: { film: { s, m, b } } }, pour reprendre là où l'on s'est arrêté. Rien ne part ailleurs.
 * Un film compte quand l'enfant a fait lui-même assez de gestes qui se vérifient : regarder ne suffit pas, et la page de fin le dit. Tout est ouvert. */
(function () {
  'use strict';
  var F = window.Films, S = window.Son, J = window.Joueurs, V = window.Images, ORDRE = ['vague', 'nuit', 'perle', 'chauvet', 'pont', 'echecs', 'joconde'].filter(function (k) { return F[k]; }), CLE = 'films-v1', JOURNAL = 'films-v1-journal', calme = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches), sansGL = /[?&]sansgl/.test(location.search);
  function $(q) { return document.querySelector(q); } function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } } function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire refusée */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits, j = lire(JOURNAL), carnet = { muet: j.muet === true, sansMusique: j.sansMusique === true, st: j.st !== false, lent: j.lent === true, ou: {} }, f = null, ici = null, dernier = '';
  ORDRE.forEach(function (k) { if (lu && lu[k] === 1) memo.faits[k] = 1; var r = j.ou && j.ou[k]; if (r && typeof r === 'object' && r.m && typeof r.m === 'object' && r.b && r.b.faits && r.b.seuls && F[k].scenes.some(function (s) { return s.id === r.s; })) carnet.ou[k] = r; });
  S.muet = carnet.muet; S.sansMusique = carnet.sansMusique; function note() { garder(JOURNAL, carnet); }
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n || 7; }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t) x.textContent = window.Film.insec(t); return x; }
  function bouton(t, cl, g) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = function () { S.bruit('clic'); g(); }; return b; }
  function dire(t) { dernier = t; S.dire(t, { calme: carnet.lent }); }
  $('#redire').onclick = function () { if (f) f.redire(); else S.dire(dernier, { calme: carnet.lent }); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); note(); boutonSon(); if (f) f.muet(); };
  function ecran(n, titre) { if (f) { f.fermer(); f = null; } S.taire(); S.musique(null); document.body.className = 'e-' + n; document.body.dataset.ecran = n; ['accueil', 'film', 'fin'].forEach(function (k) { var z = $('#' + k); z.hidden = k !== n; if (k !== n) z.innerHTML = ''; }); $('#maison').hidden = n === 'accueil'; $('#retour').hidden = n !== 'accueil'; $('#titre').textContent = titre; window.scrollTo(0, 0); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  var JOUER = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M8 5l12 7-12 7z" fill="currentColor"/></svg>', COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7.500"/></svg>';
  function minutes(x) { return Math.max(2, Math.round(window.Film.moments(x, niveau() < 7, {}).duree / 60 + 0.6)) + ' min'; }
  function part(k) { var o = carnet.ou[k], L, i; if (!o) return 0; L = window.Film.moments(F[k], niveau() < 7, o.m); for (i = 0; i < L.length; i++) if (L[i].s.id === o.s) return L[i].t / L.duree; return 0; }
  function affiche(k, grande) { var x = F[k], b = el('button', (grande ? 'une' : 'affiche') + (memo.faits[k] ? ' fait' : '')), i = el('img'), t = el('span', 'mots'), p = part(k); b.type = 'button'; b.dataset.film = k; b.style.setProperty('--ton', x.ton); i.src = 'affiches/' + k + '.webp'; i.alt = ''; i.width = V[x.image].t[0]; i.height = V[x.image].t[1]; if (!grande) i.loading = 'lazy'; i.style.objectPosition = x.cadrage || '50% 50%'; b.appendChild(i); t.appendChild(el('b', '', x.question)); t.appendChild(el('small', '', x.titre + ', ' + minutes(x))); if (grande) t.insertAdjacentHTML('beforeend', '<span class="lancer">' + JOUER + (p > 0.02 ? 'Reprendre' : 'Voir le film') + '</span>'); b.appendChild(t); if (memo.faits[k]) b.insertAdjacentHTML('beforeend', '<i class="ok">' + COCHE + '</i>'); if (p > 0.02) b.insertAdjacentHTML('beforeend', '<i class="ou"><u style="width:' + Math.round(100 * p) + '%"></u></i>'); b.onclick = function () { S.bruit('lever'); ouvrir(k); }; return b; }
  function duJour() { return ORDRE.filter(function (k) { return carnet.ou[k] && !memo.faits[k]; })[0] || ORDRE.filter(function (k) { return !memo.faits[k]; })[0] || ORDRE[new Date().getDate() % ORDRE.length]; }
  function accueil() {
    ecran('accueil', 'Le petit cinéma'); adresse(''); ici = null; var A = $('#accueil'), k = duJour(), g = el('div', 'affiches'); A.appendChild(affiche(k, true)); ORDRE.forEach(function (x) { if (x !== k) g.appendChild(affiche(x)); }); A.appendChild(g);
    dire(carnet.ou[k] ? 'Le film t’attend, là où tu l’as laissé.' : 'Silence, ça commence ! ' + F[k].question + ' Touche l’affiche. Pendant le film, c’est toi qui fais bouger l’image.');
  }
  $('#maison').onclick = function () { accueil(); };
  function ouvrir(k) {
    if (!F[k]) return accueil(); ecran('film', F[k].titre); adresse(k); ici = k; var n = niveau(), images = {}; Object.keys(V).forEach(function (i) { images[i] = { quoi: V[i].quoi, t: V[i].t }; });
    f = window.Film($('#film'), F[k], { images: images, court: n < 7, niveau: n, calme: calme, sansGL: sansGL, soustitres: carnet.st, lent: carnet.lent, reprise: carnet.ou[k], haut: 0, garde: function (r) { carnet.ou[k] = r; note(); }, reglage: function (r) { carnet.st = r.st; carnet.lent = r.lent; carnet.sansMusique = !r.musique; note(); }, note: function (juste) { if (J && J.resultat) try { J.resultat(juste); } catch (e) { /* sans joueur */ } }, fin: function (b, m) { fin(k, b, m); } });
    f.jouer();
  }
  function assez(b) { return b.verifies >= Math.min(4, b.gestes); }
  function fin(k, b, m) {
    var x = F[k], v = V[x.fin || x.image], gagne = assez(b), Z, h, d, i, c, s; delete carnet.ou[k]; note(); ecran('fin', x.titre); adresse(k); ici = k; if (gagne && !memo.faits[k]) { memo.faits[k] = 1; garder(CLE, memo); }
    Z = $('#fin'); d = el('figure', 'oeuvre'); i = el('img'); i.src = V.adresse(x.fin || x.image); i.alt = v.quoi; i.width = v.t[0]; i.height = v.t[1]; d.appendChild(i); c = el('figcaption'); [x.fin || x.image].concat(x.aussi || []).forEach(function (id) { var w = V[id], p = el('p'), a = el('a', '', w.lic); p.appendChild(el('b', '', w.quoi)); p.appendChild(document.createTextNode(window.Film.insec('. ' + w.par + '. ' + w.ou + '. Image : '))); a.href = w.page; a.target = '_blank'; a.rel = 'noopener'; p.appendChild(a); c.appendChild(p); }); d.appendChild(c); Z.appendChild(d);
    h = el('div', 'suite'); if (m[x.signe]) { s = el('canvas', 'signature'); s.width = 520; s.height = 200; s.setAttribute('role', 'img'); s.setAttribute('aria-label', 'Écrit de ta main : ' + m[x.signe].mot); var P = [].concat.apply([], m[x.signe].t), X = P.map(function (p) { return p[0]; }), Y = P.map(function (p) { return p[1]; }), large = Math.max.apply(null, X) - Math.min.apply(null, X), haute = Math.max.apply(null, Y) - Math.min.apply(null, Y); window.Gestes.encre(s.getContext('2d'), m[x.signe], 260, 100, Math.min(460, 176 * Math.max(large, 1) / Math.max(haute, 1)), '#ffe9b8', 9); h.appendChild(s); }
    h.appendChild(el('h2', '', 'À la maison')); h.appendChild(el('p', 'essai', x.maison[1])); if (!gagne) h.appendChild(el('p', 'encore', 'Le film est vu. Pour le gagner, fais au moins quatre gestes toi-même, sans « Montre-moi ».'));
    var r = el('div', 'rang'), suivant = ORDRE[(ORDRE.indexOf(k) + 1) % ORDRE.length], autre = ORDRE.slice(ORDRE.indexOf(k) + 1).concat(ORDRE).filter(function (y) { return y !== k && !memo.faits[y]; })[0] || suivant; r.appendChild(bouton('Un autre film', 'un', function () { ouvrir(autre); })); r.appendChild(bouton('Revoir', '', function () { ouvrir(k); })); var l = el('a', 'gros', x.lien[1]); l.href = '../' + x.lien[0] + (/\.html/.test(x.lien[0]) ? '' : '/'); r.appendChild(l); h.appendChild(r); Z.appendChild(h);
    dire('À toi, à la maison. ' + x.maison[1] + (gagne ? '' : ' Et pour gagner ce film, revois-le, et fais les gestes toi-même.')); if (gagne) S.bruit('juste');
  }
  function route() { var h = location.hash.slice(1); if (F[h] && ORDRE.indexOf(h) >= 0) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h !== (ici || '')) route(); });
  window.Cinema = { ORDRE: ORDRE, ouvrir: ouvrir, accueil: accueil, film: function () { return f; }, etat: function () { return f ? f.etat() : null; }, faits: function () { return Object.keys(memo.faits); }, assez: assez };
  route();
})();
