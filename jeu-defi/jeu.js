/* Un défi chaque jour : la page. On découvre, on devine, on fait pour de vrai, on observe, on comprend, on note dans le carnet.
 * Ce qui est écrit vient de defis.js, le jour de jour.js, les images de dessins.js. Ici : les écrans, dans l'ordre, et ce qu'on garde.
 *
 * Ce qu'on garde (sur l'appareil) :  defis-v1 { faits: { « 2026-12-28 verres »: 1 }, mode, encours }   un défi du jour vérifié dans la page : c'est lui qui donne des points, une fois
 *                                    defis-v1-carnet { pages: [{ d jour du défi, i, a deviné, b vu, v mesure, m mots, t traits }] }   le carnet, qui ne donne rien
 * Rien ne se perd : pas de série, pas de jour manqué. Les six derniers jours restent ouverts, le carnet garde tout.
 * Ce que la page ne peut pas vérifier, un grand le valide : Missions.essayer (joueurs/missions.js). */
(function () {
  'use strict';
  var D = window.DEFIS, J = window.DefiJour, I = window.DessinsDefi, S = window.Son, JR = window.Joueurs, CLE = 'defis-v1', CARNET = 'defis-v1-carnet', PAGES = 500, TRAITS = 3000, PASSES = 6, $ = function (x) { return document.getElementById(x); };
  var C = J.calendrier(D.liste), aujourd = J.numero(new Date()), jour = aujourd, defi = null, autre = false, etapes = [], pas = 0, rep = {}, dernier = '', parlee = 'fr', minuteur = 0, battement = 0, P = J.propre;
  function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); return true; } catch (e) { return false; } }
  function etat() { var e = lire(CLE, {}); if (!e.faits || typeof e.faits !== 'object') e.faits = {}; return e; }
  function pages() { var c = lire(CARNET, {}); return Array.isArray(c.pages) ? c.pages.filter(function (x) { return x && D.un(x.i) && /^\d{4}-\d\d-\d\d$/.test(x.d); }) : []; }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = P(t); return e; }
  function bouton(c, t, f) { var b = el('button', (/^fort/.test(c) ? 'c-bouton ' : /^doux/.test(c) ? 'c-bouton second ' : '') + c, t); b.type = 'button'; b.addEventListener('click', f); return b; }
  function dire(t, lg) { dernier = P(t); parlee = lg || 'fr'; S.dire(dernier, parlee); }
  function vider() { [].forEach.call(arguments, function (x) { x.textContent = ''; }); }
  function arreter() { clearInterval(minuteur); clearInterval(battement); minuteur = battement = 0; if (S.annuler) S.annuler(); S.fermer(); }
  function plusLoin() { var m = etat().mode; if (m === 'simple' || m === 'loin') return m === 'loin'; var j = JR && JR.possible ? JR.actif() : null; return !!j && JR.palier(j, 'jeu-defi') === '7'; }
  function cleDe(n, d) { return J.cle(n) + ' ' + d.i; }
  function fait(n, d) { return !!etat().faits[cleDe(n, d)]; }
  function titre(t) { $('titre').textContent = P(t); }
  function nomJour(n) { return n === aujourd ? 'Aujourd’hui' : n === aujourd - 1 ? 'Hier' : n === aujourd - 2 ? 'Avant-hier' : J.enLettres(n).replace(/^./, function (x) { return x.toUpperCase(); }); }
  function duree(t) { return t + (t > 1 ? ' minutes' : ' minute'); }
  function liste(l) { return l.length < 2 ? l.join('') : l.slice(0, -1).join(', ') + ', et ' + l[l.length - 1]; }
  function mots(t) { return P(String(t).replace(/\bcm\b/g, 'centimètres').replace(/×/g, 'fois').replace(/ = /g, ' égale ')); }

  /* ---------- l'écran : l'image, le texte, les gestes, la suite ---------- */
  // the colour of a challenge is the one of its subject at school (cahier/cahier.css)
  var COULEUR = { musique: 'arts', arts: 'arts', nature: 'sciences', physique: 'sciences', maths: 'maths', mots: 'francais', monde: 'monde', corps: 'vivre', cuisine: 'vivre', famille: 'vivre' };
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and paper follow the age
  function ecran(nom, sans) { arreter(); document.body.dataset.ecran = nom; $('defi').hidden = false; $('carnet').hidden = true; $('autour').hidden = nom !== 'accueil'; $('maison').hidden = nom === 'accueil'; $('retour').hidden = nom !== 'accueil'; vider($('texte'), $('gestes'), $('suite')); $('points').hidden = nom !== 'pas'; if (!sans) { $('image').innerHTML = I.scene(defi.i); } document.body.dataset.matiere = COULEUR[defi.m]; window.scrollTo(0, 0); $('cote').scrollTop = 0; }
  function phrase(b, c, t) { var x = el(b, c, t); $('texte').appendChild(x); return x; }
  function suivre(t, f) { var b = bouton('fort', t, f); $('suite').appendChild(b); return b; }

  /* ---------- l'accueil : le défi du jour ---------- */
  function accueil(n, x, muet) {
    var e = etat().encours, d; jour = n; autre = !!x; d = defi = x && x.i ? x : autre ? C.rechange(n) : C.du(n); ecran('accueil'); titre('Un défi chaque jour');
    var h = phrase('p', 'quand', autre ? 'Un autre défi, pour aujourd’hui' : n === aujourd ? P('Le défi du ' + J.enLettres(n)) : P(nomJour(n) + ' : tu peux le faire aujourd’hui')); h.id = 'quand';
    phrase('h1', '', d.n); phrase('p', 'etonne', d.e);
    var u = el('ul', 'infos'); [['matiere', D.MATIERES[d.m][0]], ['temps', duree(d.t)]].concat(d.g ? [['grand', 'Avec un grand']] : []).forEach(function (z) { u.appendChild(el('li', z[0], z[1])); }); $('texte').appendChild(u);
    var b = el('div', 'besoin'); b.appendChild(el('b', '', 'Il te faut')); var l = el('ul'); d.f.forEach(function (z) { l.appendChild(el('li', '', z)); }); b.appendChild(l); if (d.g) b.appendChild(el('p', 'garde grand', d.g)); if (d.a) b.appendChild(el('p', 'garde', d.a)); $('gestes').appendChild(b);
    var reprise = e && e.d === J.cle(n) && e.i === d.i && e.k > 0;
    if (fait(n, d)) phrase('p', 'bien', 'C’est fait ! Tu peux le refaire quand tu veux.');
    suivre(reprise ? 'Je continue' : fait(n, d) ? 'Je le refais' : 'C’est parti !', function () { S.bruit('choix'); rep = reprise && e.r && typeof e.r === 'object' ? e.r : {}; partir(reprise ? e.k : 0); });
    $('suite').appendChild(bouton('doux', autre ? 'Revenir au premier défi' : 'Pas possible aujourd’hui ?', function () { S.bruit('pas'); accueil(n, !autre); }));
    autour(); dire('' + (autre ? 'Voici un autre défi. ' : n === aujourd ? 'Le défi du jour. ' : 'Le défi de ' + (n === aujourd - 1 ? 'la veille. ' : J.enLettres(n) + '. ')) + d.n + '. ' + d.e + ' Il te faut : ' + liste(d.f) + '. ' + d.g + ' ' + d.a); if (muet) S.taire();
  }
  function autour() {
    var z = $('autour'), n; vider(z); if (jour === aujourd) motDuJour(z); var t = el('div', 'tete'); t.appendChild(el('h2', '', 'Les jours d’avant')); var b = bouton('carnetOuvrir', 'Mon carnet', function () { S.bruit('pas'); location.hash = 'carnet'; }); b.id = 'ouvrirCarnet'; var c = pages().length; if (c) b.appendChild(el('i', '', String(c))); t.appendChild(b); z.appendChild(t);
    var g = el('div', 'jours'); for (n = aujourd; n >= aujourd - PASSES; n--) if (n !== jour) (function (n) { var d = C.du(n), x = bouton('jour' + (fait(n, d) ? ' fait' : ''), null, function () { S.bruit('pas'); accueil(n); }), v = el('span', 'vue'); v.innerHTML = I.scene(d.i); x.appendChild(v); x.appendChild(el('small', '', nomJour(n))); x.appendChild(el('b', '', d.n)); g.appendChild(x); })(n); z.appendChild(g);
  }

  // « Derrière un mot » : chaque jour, une seule question d'une porte de la malle (jeu-origines/portes.js), la même pour tous. On devine, puis on va voir. Aux plus petits, on montre seulement. Rien n'est noté.
  // En anglais, la question porte sur un mot anglais (jeu-origines/english-words.js), avec ses propres textes et la voix anglaise. Dans une autre langue sans question à elle, rien : jamais du français à sa place.
  var MOT = { fr: { lire: ['../jeu-origines/histoires.js', '../jeu-origines/portes.js'], la: function () { return window.Portes; }, questions: function () { return Portes.toutes().map(Portes.carte).filter(function (q) { return q && q.r; }); }, ou: ' ? ', fin: ' ?', montre: 'Montre-moi !', oui: 'Tu avais deviné : ', non: 'La réponse : ', bravo: ' ! ', point: '. ' },
    en: { lire: ['../jeu-origines/histoires.js', '../jeu-origines/english-words.js?v=2'], la: function () { return window.EnglishWords; }, questions: function () { return EnglishWords.L.map(EnglishWords.carte); }, ou: '? ', fin: '?', montre: 'Show me!', oui: 'You had guessed: ', non: 'The answer: ', bravo: '! ', point: '. ' } };
  function motDuJour(z) {
    var lg = window.Langues && Langues.active ? Langues.langue : 'fr', M = MOT[lg]; if (!M) return;
    var s = el('section', 'derriere'); z.appendChild(s); J.charger(M.la() ? [] : M.lire, function () {
      if (!s.isConnected || !M.la() || !window.Petites) return; var l = M.questions(), q = l[(aujourd * 7) % l.length], n = 6; try { n = JR && JR.difficulte ? JR.difficulte() || 6 : 6; } catch (e) { /* sans joueur */ }
      function ici(e, t) { if (lg !== 'fr') e.lang = lg; if (t) e.textContent = t; return e; } function parler(t) { dire(t, lg); }      // ce qui est déjà écrit dans la langue de la page n'est pas à traduire : la marque d'abord, le texte ensuite
      var m = el('span', 'pie'), t = el('div'), c; m.innerHTML = Petites.pie('cherche'); s.appendChild(m); t.appendChild(el('b', 'moment', 'Derrière un mot')); t.appendChild(ici(el('h2'), q.etonne)); s.appendChild(t); c = el('div', 'idees'); s.appendChild(c);
      var e = bouton('clair', 'Écouter la question', function () { parler(q.etonne + (n > 4 ? ' ' + q.r.join(M.ou) + M.fin : '')); }); (n > 4 ? q.r : [M.montre]).forEach(function (r, i) { c.appendChild(ici(bouton('clair pari', '', function () { S.bruit('choix'); repondre(n > 4 ? i : -1); }), r)); }); e.className += ' ecouter'; s.insertBefore(e, c);
      function repondre(i) { var r = (i === q.j ? M.oui : M.non) + q.r[q.j].charAt(0).toLowerCase() + q.r[q.j].slice(1) + (i === q.j ? M.bravo : M.point), a = el('a', 'clair', 'J’ouvre la porte'), p = ici(el('p', 'reponse')); p.appendChild(ici(el('b'), r)); p.appendChild(ici(el('span'), q.c)); a.href = q.vers; vider(c); m.innerHTML = Petites.pie('bravo'); c.appendChild(p); c.appendChild(a); e.remove(); parler(r + q.c); a.focus({ preventScroll: true }); }
    });
  }

  /* ---------- les pas du défi ---------- */
  function partir(k) {
    var d = defi, v = d.v; etapes = [devine].concat(d.s.map(function (s, i) { return function () { geste(s, i); }; }), [vu]);
    if (v.x !== undefined) etapes.push(mesure); else if (v.lune) etapes.push(lune); else if (v.note !== undefined) etapes.push(ecouteNote);
    etapes.push(pourquoi); if (v.x === undefined && !v.lune && v.note === undefined) etapes.push(quiz); etapes.push(carnet, fin);
    pas = Math.max(0, Math.min(k, etapes.length - 1)); if (location.hash !== '#faire') { ignorer = true; location.hash = 'faire'; } montrer();
  }
  function montrer() {
    var e = etat(), i, p; e.encours = pas < etapes.length - 1 ? { d: J.cle(jour), i: defi.i, k: pas, r: rep } : 0; ecrire(CLE, e); ecran('pas'); titre(defi.n); p = $('points'); vider(p); p.setAttribute('aria-label', 'Étape ' + (pas + 1) + ' sur ' + etapes.length);
    for (i = 0; i < etapes.length; i++) p.appendChild(el('i', i < pas ? 'fait' : i === pas ? 'ici' : '')); etapes[pas]();
    if (pas > 0) { var r = bouton('doux arriere', 'Retour', function () { S.bruit('pas'); pas--; montrer(); }); r.setAttribute('aria-label', 'Revenir à l’étape d’avant'); $('suite').insertBefore(r, $('suite').firstChild); }
  }
  function avancer() { S.bruit('pas'); if (pas < etapes.length - 1) { pas++; montrer(); } }
  function choix(noms, f, deja) { var z = el('div', 'choix'); noms.forEach(function (t, i) { var b = bouton('rep' + (deja === i ? ' pris' : ''), t, function () { f(i, b, z); }); b.setAttribute('aria-pressed', deja === i ? 'true' : 'false'); z.appendChild(b); }); $('gestes').appendChild(z); return z; }
  function prendre(b, z) { [].forEach.call(z.children, function (x) { x.classList.remove('pris'); x.setAttribute('aria-pressed', 'false'); }); b.classList.add('pris'); b.setAttribute('aria-pressed', 'true'); }

  function devine() {
    phrase('p', 'moment', 'Devine d’abord'); phrase('h1', '', defi.q); var s; choix(defi.c, function (i, b, z) { S.bruit('choix'); rep.a = i; prendre(b, z); s.disabled = false; dire(defi.c[i] + '. On va voir !'); }, rep.a);
    s = suivre('On essaie !', avancer); s.disabled = rep.a === undefined; dire(defi.q + ' ' + defi.c.join(' ? ') + ' ?');
  }
  function geste(s, i) {
    phrase('p', 'moment', 'Pour de vrai, ' + (i + 1) + ' sur ' + defi.s.length); phrase('p', 'consigne', s[0]);
    if (i === 0 && defi.a) $('gestes').appendChild(el('p', 'garde', defi.a));
    if (s[1]) rebours(s[1]); if (defi.o === 'do') outilDo(); if (defi.o === 'oreille' && i > 0) outilOreille(); if (defi.o === 'pouls' && i > 0) outilPouls();
    var der = i === defi.s.length - 1, t = ''; if (der) { var z = el('div', 'versions'); [['fa', 'Pour commencer', defi.fa], ['lo', 'Pour aller plus loin', defi.lo]].forEach(function (x) { var y = el('div', 'version ' + x[0] + ((x[0] === 'lo') === plusLoin() ? ' moi' : '')); y.appendChild(el('b', '', x[1])); y.appendChild(el('span', '', x[2])); z.appendChild(y); }); $('gestes').appendChild(z); t = ' Pour commencer : ' + defi.fa + ' Pour aller plus loin : ' + defi.lo; }
    suivre(der ? 'C’est fait !' : 'Et après ?', avancer); dire(s[0] + (i === 0 && defi.a ? ' ' + defi.a : '') + t);
  }

  /* ---------- les outils : attendre, écouter, battre ---------- */
  function rebours(n) {
    var z = el('div', 'outil rebours'), t = el('b', 'temps', ''), j = el('i', 'jauge'), fin = 0, b; function ecrit(x) { t.textContent = x >= 60 ? Math.floor(x / 60) + '\u00a0min\u00a0' + (x % 60 < 10 ? '0' : '') + x % 60 : x + '\u00a0s'; j.style.setProperty('--p', 1 - x / n); }
    ecrit(n); b = bouton('clair', 'Démarrer', function () { if (minuteur) { clearInterval(minuteur); minuteur = 0; ecrit(n); b.textContent = 'Démarrer'; return; } S.taire(); S.bruit('pas'); fin = Date.now() + n * 1000; b.textContent = 'Arrêter'; minuteur = setInterval(function () { var x = Math.max(0, Math.ceil((fin - Date.now()) / 1000)); ecrit(x); if (!x) { clearInterval(minuteur); minuteur = 0; b.textContent = 'Encore'; S.bruit('fini'); z.classList.add('fini'); } }, 200); });
    z.appendChild(t); z.appendChild(j); z.appendChild(b); $('gestes').appendChild(z);
  }
  function outilDo() { var z = el('div', 'outil'); z.appendChild(bouton('clair musique', 'Écouter le do', function () { S.taire(); if (!S.bruit('do')) dire('Remets le son, en haut, pour écouter le do.'); })); $('gestes').appendChild(z); }
  function outilPouls() { var z = el('div', 'outil'), b = bouton('clair pouls', 'Battre la mesure', function () { if (battement) { clearInterval(battement); battement = 0; b.textContent = 'Battre la mesure'; z.classList.remove('bat'); return; } S.taire(); function un() { S.bruit('tic'); z.classList.remove('bat'); void z.offsetWidth; z.classList.add('bat'); } un(); battement = setInterval(un, 667); b.textContent = 'Arrêter'; }); z.appendChild(b); $('gestes').appendChild(z); }      // 90 à la minute
  function nomDe(f) { var m = 69 + 12 * Math.log(f / 440) / Math.LN2, n = Math.round(m); return { n: n, nom: window.Physique.nomNote(((n % 12) + 12) % 12), ecart: Math.round((m - n) * 100) }; }
  function oreille(z, quand) {      // un bouton, un cadran qui dit la note entendue
    var c = el('p', 'cadran', 'La page peut écouter et te dire le nom de la note. Rien n’est enregistré.'), b = bouton('clair micro', 'Ouvrir le micro', function () {
      if (S.entend()) { S.fermer(); b.textContent = 'Ouvrir le micro'; return; } b.textContent = 'J’écoute…'; var vide = 0;
      S.ecouter(function (f) { if (!c.isConnected) { S.fermer(); return; } if (!f) { if (++vide > 25) c.textContent = P('Je n’entends pas encore de note claire. Fais-la durer, tout près de l’appareil.'); if (quand) quand(null); return; } vide = 0; var x = nomDe(f); c.textContent = ''; c.appendChild(el('b', '', x.nom)); c.appendChild(document.createTextNode(P(' ' + Math.round(f) + ' tremblements par seconde'))); if (quand) quand(x); },
        function () { b.textContent = 'Ouvrir le micro'; c.textContent = P('Pas de micro ici. Ce n’est pas grave : tes oreilles suffisent.'); dire('Pas de micro ici. Ce n’est pas grave : tes oreilles suffisent.'); if (quand) quand(undefined); });
    }); z.appendChild(b); z.appendChild(c);
  }
  function outilOreille() { var z = el('div', 'outil'); oreille(z); $('gestes').appendChild(z); }

  function vu() {
    phrase('p', 'moment', 'Qu’as-tu vraiment observé ?'); phrase('h1', '', defi.q); var s, r = el('p', 'retour'); choix(defi.c, function (i, b, z) { S.bruit('choix'); rep.b = i; prendre(b, z); s.disabled = false; retour(i, true); }, rep.b); $('gestes').appendChild(r); $('gestes').appendChild(el('p', 'reussi', 'C’est réussi si : ' + defi.w.charAt(0).toLowerCase() + defi.w.slice(1)));
    function retour(i, dit) { var t = defi.ok < 0 ? 'C’est noté. Chacun a sa réponse.' : i === defi.ok ? (rep.a === i ? 'Tu l’avais deviné !' : 'Surprise ! Ce n’est pas ce que tu pensais, et tu l’as vu toi-même.') : 'D’habitude, on observe plutôt : « ' + defi.c[defi.ok] + ' ». Tu peux recommencer, en changeant une seule chose à la fois.'; r.textContent = P(t); if (dit) dire(t); }
    s = suivre('Je continue', avancer); s.disabled = rep.b === undefined; if (rep.b !== undefined) retour(rep.b); dire('Qu’as-tu vraiment observé ? ' + defi.q + ' ' + defi.c.join(' ? ') + ' ? C’est réussi si : ' + defi.w);
  }

  /* ---------- ce que la page vérifie ---------- */
  function gagne() { var e = etat(), k = cleDe(jour, defi); if (!e.faits[k]) { e.faits[k] = 1; ecrire(CLE, e); } rep.bon = 1; S.bruit('juste'); }
  function questionner(v, s) {
    var r = el('p', 'retour'), faux = {}; choix(v.c, function (i, b) { if (rep.bon) return; if (i === v.ok) { prendre(b, b.parentNode); b.classList.add('juste'); gagne(); s.disabled = false; r.textContent = 'Oui, c’est ça\u00a0!'; dire('Oui, c’est ça ! ' + v.c[i] + '.'); } else { faux[i] = 1; b.classList.add('faux'); b.disabled = true; S.bruit('non'); r.textContent = P('Pas tout à fait. Repense à ce que tu as vu, et choisis encore.'); dire('Pas tout à fait. Repense à ce que tu as vu, et choisis encore.'); } }, rep.bon ? v.ok : undefined); $('gestes').appendChild(r);
  }
  function quiz() { var v = defi.v, s; phrase('p', 'moment', 'La devinette'); phrase('h1', '', v.q); s = el('button'); questionner(v, { set disabled(x) { s.disabled = x; } }); s = suivre('Je continue', avancer); s.disabled = !rep.bon; dire(v.q + ' ' + v.c.join(' ? ') + ' ?'); }
  function mesure() {
    var v = defi.v, n = rep.v === undefined ? v.x : rep.v, s, r = el('p', 'retour'), z = el('div', 'compteur'), i = el('input'), tient = 0; phrase('p', 'moment', 'Ta mesure'); phrase('h1', '', v.q);
    i.type = 'number'; i.inputMode = 'numeric'; i.min = v.min; i.max = v.max; i.value = n; i.setAttribute('aria-label', P(v.q));
    function mets(x) { n = Math.max(v.min, Math.min(v.max, Math.round(x))); i.value = n; }
    function touche(t, sens) { var b = bouton('pasde', t, function (e) { if (!e.detail) mets(n + sens); }), k = 0; b.setAttribute('aria-label', sens > 0 ? 'Plus' : 'Moins'); b.addEventListener('pointerdown', function (e) { e.preventDefault(); k = 0; mets(n + sens); clearInterval(tient); tient = setInterval(function () { if (!b.isConnected) return clearInterval(tient); if (++k > 4) mets(n + sens * (k > 60 ? 25 : k > 25 ? 5 : 1)); }, 90); }); ['pointerup', 'pointerleave', 'pointercancel'].forEach(function (q) { b.addEventListener(q, function () { clearInterval(tient); }); }); return b; }
    i.addEventListener('change', function () { var x = parseFloat(String(i.value).replace(',', '.')); mets(isFinite(x) ? x : n); }); z.appendChild(touche('−', -1)); z.appendChild(i); z.appendChild(touche('+', 1)); if (v.u) z.appendChild(el('span', 'unite', v.u)); $('gestes').appendChild(z);
    $('gestes').appendChild(bouton('clair valider', 'C’est ma mesure', function () { i.dispatchEvent(new Event('change')); rep.v = n; gagne(); s.disabled = false; r.textContent = P(v.dire(n)); dire(mots(v.dire(n))); })); $('gestes').appendChild(r); if (rep.v !== undefined) r.textContent = P(v.dire(rep.v));
    s = suivre('Je continue', avancer); s.disabled = !rep.bon; dire(v.q + ' Compte ce que tu as mesuré pour de vrai, puis touche : c’est ma mesure.');
  }
  function petiteLune(f) { return '<svg viewBox="0 0 60 60" aria-hidden="true">' + I.lune(30, 30, 24, [0, 0.25, 0.5, 0.75, 1, 0.75, 0.5, 0.25][f], f < 5) + '</svg>'; }
  function lune() {
    var s, r = el('p', 'retour'), L = J.lune(aujourd), z = el('div', 'lunes'); phrase('p', 'moment', 'Ta Lune'); phrase('h1', '', 'Quelle Lune as-tu vue ?');
    function dit(t) { r.textContent = P(t); dire(t); } function vraie() { return 'Le calcul dit : ce soir, c’est ' + J.PHASES[L.f] + '.'; }
    J.PHASES.forEach(function (t, f) { if (!f) return; var b = bouton('phase' + (rep.v === f ? ' pris' : ''), null, function () { prendre(b, z); rep.v = f; var e = Math.abs(f - L.f); e = Math.min(e, 8 - e); if (e <= 1) { gagne(); s.disabled = false; dit('Bien vu ! ' + vraie()); } else { S.bruit('non'); dit('Regarde encore de quel côté elle brille. ' + vraie() + ' Tu peux aussi revenir après l’avoir vue.'); } }); b.innerHTML = petiteLune(f); b.setAttribute('aria-label', P(t)); z.appendChild(b); });
    $('gestes').appendChild(z); $('gestes').appendChild(bouton('clair', 'Je ne la vois pas', function () { rep.v = -1; gagne(); s.disabled = false; dit(L.f ? 'Un nuage, un toit, ou pas encore levée : cela arrive ! ' + vraie() : 'Normal ! ' + vraie()); })); $('gestes').appendChild(r); s = suivre('Je continue', avancer); s.disabled = !rep.bon; dire('Quelle Lune as-tu vue ? Touche celle qui lui ressemble, ou bien : je ne la vois pas.');
  }
  function ecouteNote() {
    var s, tenu = 0, z = el('div', 'outil'); phrase('p', 'moment', 'La page écoute'); phrase('h1', '', 'Fais sonner ton do, tout près.');
    var devinette = bouton('clair', 'Sans micro : une devinette', function () { arreter(); vider($('gestes')); $('texte').lastChild.textContent = P(defi.v.q); questionner(defi.v, s); dire(defi.v.q + ' ' + defi.v.c.join(' ? ') + ' ?'); });
    oreille(z, function (x) { if (x === undefined) return; if (x && ((x.n % 12) + 12) % 12 === defi.v.note) { if (++tenu === 4 && !rep.bon) { gagne(); s.disabled = false; S.fermer(); z.classList.add('fini'); $('texte').lastChild.textContent = P('Bravo, c’est un do !'); dire('Bravo, c’est un do !'); } } else if (x) tenu = 0; });
    z.insertBefore(bouton('clair musique', 'Écouter le do', function () { if (S.entend()) return; S.taire(); S.bruit('do'); }), z.firstChild); $('gestes').appendChild(z); $('gestes').appendChild(devinette); s = suivre('Je continue', avancer); s.disabled = !rep.bon; dire('Fais sonner ton do, tout près. Ouvre le micro, et la page te dira la note. Sans micro, il y a une devinette.');
  }

  function pourquoi() {
    phrase('p', 'moment', 'Pourquoi ?'); var li = el('div', 'histoire livre'); li.appendChild(el('b', '', 'Dans le livre')); li.appendChild(el('span', '', defi.li[0])); $('texte').appendChild(li); var t = phrase('p', 'consigne', ''), h, z = el('div', 'bascule'), bb = [bouton('', 'En deux mots', function () { mode('simple'); }), bouton('', 'Plus loin', function () { mode('loin'); })]; z.setAttribute('role', 'group'); z.setAttribute('aria-label', 'Longueur de l’explication'); bb.forEach(function (b) { z.appendChild(b); }); $('gestes').appendChild(z);
    if (defi.h) { h = el('div', 'histoire'); h.appendChild(el('b', '', 'La petite histoire')); h.appendChild(el('span', '', defi.h)); $('gestes').appendChild(h); }
    function mode(m) { if (m) { var e = etat(); e.mode = m; ecrire(CLE, e); S.bruit('pas'); } var l = plusLoin(), x = l ? defi.x[0] + ' ' + defi.x[1] : defi.x[0]; t.textContent = P(x); bb[0].setAttribute('aria-pressed', String(!l)); bb[1].setAttribute('aria-pressed', String(l)); dire(mots('Dans le livre, on lit : ' + defi.li[0] + ' Et toi, tu l’as vu en vrai. ' + x + (defi.h ? ' La petite histoire. ' + defi.h : ''))); } mode();
    suivre('Je continue', avancer);
  }

  /* ---------- le carnet : un choix, un mot, un dessin ---------- */
  var COULEURS = ['#2b2540', '#d0402c', '#e08a12', '#2f8f4e', '#2b7fb8', '#9a4fb0'];
  // les traits : « couleur:x,y x,y … » séparés par des points-virgules, dans une feuille de 300 sur 200
  function croquis(t) { return '<svg viewBox="0 0 300 200" aria-hidden="true">' + String(t || '').split(';').map(function (q) { var m = /^([0-5]):((?:\d{1,3},\d{1,3} ?)+)$/.exec(q); if (!m) return ''; var pts = m[2].trim(); if (pts.indexOf(' ') < 0) pts += ' ' + pts; return '<polyline points="' + pts + '" fill="none" stroke="' + COULEURS[+m[1]] + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>'; }).join('') + '</svg>'; }
  function carnet() {
    phrase('p', 'moment', 'Ton carnet'); phrase('h1', '', 'Un mot, un dessin, comme tu veux.'); $('image').innerHTML = ''; var f = el('div', 'feuille'), z = el('div', 'crayons'), traits = typeof rep.t === 'string' && rep.t ? rep.t.split(';') : [], coul = 0, cours = null, mot = el('input', 'mot'); f.id = 'feuille'; f.setAttribute('role', 'img'); f.setAttribute('aria-label', 'La feuille où dessiner avec le doigt');
    function peindre() { f.innerHTML = croquis(traits.concat(cours ? [cours] : []).join(';')); } function garder() { rep.t = traits.join(';'); }
    function point(e) { var b = f.getBoundingClientRect(); return Math.max(0, Math.min(300, Math.round((e.clientX - b.left) / b.width * 300))) + ',' + Math.max(0, Math.min(200, Math.round((e.clientY - b.top) / b.height * 200))); }
    f.addEventListener('pointerdown', function (e) { if (traits.join(';').length > TRAITS) return; e.preventDefault(); try { f.setPointerCapture(e.pointerId); } catch (x) { /* souris rapide */ } cours = coul + ':' + point(e); peindre(); });
    f.addEventListener('pointermove', function (e) { if (!cours) return; var q = point(e), a = cours.split(/[: ]/).pop().split(',').map(Number), b = q.split(',').map(Number); if (Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) < 5 || traits.join(';').length + cours.length > TRAITS) return; cours += ' ' + q; peindre(); });
    ['pointerup', 'pointercancel'].forEach(function (k) { f.addEventListener(k, function () { if (cours) { traits.push(cours); cours = null; garder(); peindre(); } }); });
    COULEURS.forEach(function (c, i) { var b = bouton('encre', null, function () { coul = i; prendre2(b); }); b.style.setProperty('--c', c); b.setAttribute('aria-label', ['Noir', 'Rouge', 'Orange', 'Vert', 'Bleu', 'Violet'][i]); b.setAttribute('aria-pressed', String(!i)); z.appendChild(b); }); function prendre2(b) { [].forEach.call(z.querySelectorAll('.encre'), function (x) { x.setAttribute('aria-pressed', String(x === b)); }); }
    z.appendChild(bouton('clair annule', 'Effacer le dernier trait', function () { traits.pop(); garder(); peindre(); })); peindre(); $('image').appendChild(f); $('gestes').appendChild(z);
    mot.type = 'text'; mot.maxLength = 90; mot.placeholder = 'Ce que j’ai vu, entendu, senti…'; mot.setAttribute('aria-label', 'Ce que j’ai observé'); mot.value = String(rep.m || ''); mot.addEventListener('input', function () { rep.m = mot.value; }); $('gestes').appendChild(mot);
    suivre('Dans mon carnet !', function () { rep.m = mot.value.trim(); garder(); ranger(); avancer(); }); dire('Ton carnet. Dessine avec ton doigt, ou écris un mot. Tu peux aussi ne rien mettre.');
  }
  function ranger() { var l = pages(), d = J.cle(jour), p = { d: d, i: defi.i }; ['a', 'b', 'v', 'm', 't'].forEach(function (k) { if (rep[k] !== undefined && rep[k] !== '') p[k] = rep[k]; }); l = l.filter(function (x) { return !(x.d === d && x.i === defi.i); }).concat([p]).sort(function (x, y) { return x.d < y.d ? -1 : x.d > y.d ? 1 : 0; }).slice(-PAGES); l.slice(0, -120).forEach(function (x) { delete x.t; }); return ecrire(CARNET, { pages: l }); }

  function fin() {
    var d = defi, j = JR && JR.possible ? JR.actif() : null, z = $('gestes'), a; phrase('p', 'moment', nomJour(jour)); phrase('h1', '', 'Bravo, défi relevé !'); phrase('p', 'consigne', 'Tu as deviné, essayé, observé. C’est comme cela que travaillent les savants.');
    var l = el('div', 'versions'); a = el('div', 'version lo moi'); a.appendChild(el('b', '', 'Et encore plus loin')); a.appendChild(el('span', '', d.lo)); l.appendChild(a); z.appendChild(l);
    a = el('a', 'clair creuser', d.cr[1]); a.href = '../' + d.cr[0] + '/' + (d.cr[2] ? '#' + d.cr[2] : ''); z.appendChild(a);
    if (d.li[1]) { a = el('a', 'clair creuser idee', 'L’idée du livre, en dessins'); a.href = '../jeu-notions/#' + d.li[1]; z.appendChild(a); }
    a = el('a', 'clair creuser', 'À quoi ça ressemble ?'); a.href = '../univers/#f:' + d.i; z.appendChild(a);
    if (j) { var m = el('div', 'grandvu'); z.appendChild(m); J.charger(window.Missions ? [] : ['../joueurs/missions.js'], function () { if (m.isConnected) montrerGrand(m, j); }); }
    var b = bouton('doux', 'Mon carnet', function () { S.bruit('pas'); location.hash = 'carnet'; }); $('suite').appendChild(b); suivre('Fini !', function () { S.bruit('choix'); location.hash = ''; }); dire('Bravo, défi relevé ! Et encore plus loin : ' + d.lo + (j ? ' Tu peux aussi montrer ton défi à un grand.' : ''));
  }
  function montrerGrand(m, j) {
    var M = window.Missions, id = 'ecole/defi/' + defi.i; if (!M) return; function attend(t) { vider(m); m.appendChild(el('p', 'bien', t)); }
    if (M.attente(j.id).some(function (x) { return x.i === id; })) return attend('Un grand doit encore dire oui, sur la page des parents.');
    m.appendChild(bouton('clair', 'Je le montre à un grand', function () { var c = defi.ok < 0 || rep.a === undefined || rep.b === undefined ? 0 : rep.a === rep.b ? 1 : 3, ok = M.essayer(j.id, id, P('Défi : ' + defi.n), P(defi.w), c), t = ok ? 'C’est envoyé ! Montre ce que tu as fait : si un grand dit oui, tu gagnes des points.' : 'Il y a déjà trop de choses à montrer. Va d’abord voir un grand.'; S.bruit(ok ? 'choix' : 'non'); attend(t); dire(t); }));
  }

  /* ---------- relire le carnet ---------- */
  function relire() {
    arreter(); document.body.dataset.ecran = 'carnet'; $('defi').hidden = $('autour').hidden = true; $('maison').hidden = false; $('retour').hidden = true; titre('Mon carnet'); var z = $('carnet'), l = pages().reverse(), n = 0, plus; vider(z); z.hidden = false; window.scrollTo(0, 0);
    if (!l.length) { z.appendChild(el('p', 'vide', 'Ton carnet est encore blanc. Après ton premier défi, il gardera ce que tu as vu.')); dire('Ton carnet est encore blanc. Après ton premier défi, il gardera ce que tu as vu.'); return; }
    function suite() {
      l.slice(n, n + 24).forEach(function (p) {
        var d = D.un(p.i), k = J.deCle(p.d), x = el('article', 'page'), v = el('div', 'vue'), t = el('div', 'ecrit'), dit = J.enLettres(k) + '. ' + d.n + '. '; x.dataset.matiere = COULEUR[d.m]; v.innerHTML = p.t ? croquis(p.t) : I.scene(d.i); if (p.t) v.classList.add('dessin'); x.appendChild(v); t.appendChild(el('small', '', J.enLettres(k) + ' ' + J.jour(k).a)); t.appendChild(el('b', '', d.n));
        function ligne(a, b) { var q = el('p', '', a + ' '); q.appendChild(el('strong', '', b)); t.appendChild(q); dit += a + ' ' + b + '. '; }
        if (d.c[p.a] !== undefined) ligne('J’ai deviné :', d.c[p.a]); if (d.c[p.b] !== undefined) ligne('J’ai vu :', d.c[p.b]); if (p.v !== undefined) { if (d.v.lune) ligne('La Lune :', p.v > 0 ? J.PHASES[p.v] || '' : 'cachée'); else if (d.v.x !== undefined) ligne('J’ai mesuré :', p.v + ' ' + d.v.u); } if (p.m) ligne('Mes mots :', p.m);
        var b = bouton('rond ecoute', null, function () { dire(mots(dit)); }); b.innerHTML = $('redire').innerHTML; b.setAttribute('aria-label', 'Écouter cette page'); x.appendChild(t); x.appendChild(b); z.insertBefore(x, plus);
      }); n += 24; if (n >= l.length) plus.hidden = true;
    }
    plus = bouton('clair plus', 'Encore des pages', suite); z.appendChild(plus); suite(); dire('Ton carnet. ' + (l.length > 1 ? l.length + ' pages.' : 'Une page.') + ' Touche une bulle pour l’écouter.');
  }

  /* ---------- aller et venir : le bouton « retour » de la tablette marche ---------- */
  // une adresse #lune ouvre ce défi-là (l'univers y mène) ; en repartant, on retrouve celui du jour
  var ignorer = false, premier = true, vise = null;
  function route() { if (ignorer) { ignorer = false; return; } var n = J.numero(new Date()); if (n !== aujourd) { if (jour === aujourd) jour = n; aujourd = n; if (jour < n - PASSES) jour = n; } if (location.hash === '#carnet') relire(); else { if (location.hash === '#faire') { try { history.replaceState(null, '', location.pathname + location.search); } catch (e) { /* adresse gardée */ } } var d = D.un(location.hash.slice(1)); if (vise && !d) autre = false; vise = d; accueil(jour, d || autre, false); } premier = false; }
  // la réponse de la page vient sous les yeux, au-dessus des boutons du bas
  $('gestes').addEventListener('click', function () { var r = document.querySelector('#gestes .retour'); if (r && r.textContent && r.scrollIntoView) r.scrollIntoView({ block: 'nearest' }); });
  window.addEventListener('hashchange', route); $('maison').addEventListener('click', function () { S.bruit('pas'); if (location.hash) location.hash = ''; else route(); });
  $('redire').addEventListener('click', function () { S.dire(dernier, parlee); });
  $('son').addEventListener('click', function () { S.muet = !S.muet; this.setAttribute('aria-pressed', String(S.muet)); this.setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); if (S.muet) S.taire(); else S.dire(dernier, parlee); });
  document.addEventListener('visibilitychange', function () { if (!document.hidden && J.numero(new Date()) !== aujourd && document.body.dataset.ecran === 'accueil') route(); });      // la page est restée ouverte toute la nuit
  window.addEventListener('pageshow', function (e) { if (e.persisted && document.body.dataset.ecran === 'accueil') route(); });
  route();
})();
