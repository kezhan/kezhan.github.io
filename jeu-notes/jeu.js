/* La note en vrai : l'accueil, la grande échelle, les harmoniques, le jeu d'oreille, les histoires, et le labo qui joue les recettes de recettes.js. Les nombres sont dans notes.js, l'oreille dans ecoute.js, les dessins dans dessins.js ; la voix et le synthétiseur sont ceux de jeu-son.
 * Gardé sur l'appareil : notes-v1 { faits: { nom: 1 } } (joueurs.js en fait des points) ; notes-v1-journal { muet, carnet: { recette: { q: date, l: [[note, hertz]], micro } } }.
 * Une expérience n'est « faite » que si le micro a entendu chaque note. Sans micro, tout se joue pareil, et c'est un parent qui dit oui (Missions.essayer).
 * La voix se tait quand le micro écoute ; pour un conseil, on met l'oreille en pause, on parle, puis on réécoute. Les textes ont deux longueurs, selon le niveau (Joueurs.difficulte), jamais affiché. */
(function () {
  'use strict';
  var N = window.Notes, D = window.Traits, S = window.Son, O = window.Ecoute, P = window.Physique, J = window.Joueurs, M = window.Missions, RC = window.RecettesNotes, CLE = 'notes-v1', JOURNAL = 'notes-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  function insec(t) { return String(t).replace(/ ([?!:;»×])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  var TITRES = { carte: 'La grande échelle', melange: 'Les sons cachés du do', oreille: 'Plus haut, plus bas', ecoute: 'L’oreille du jeu', histoires: 'D’où viennent les notes ?' }, FAITS = ['carte', 'corde', 'bouteille', 'paille', 'regle', 'verre', 'melange', 'oreille1', 'oreille2', 'oreille3', 'oreille4', 'piano', 'histoires'];
  RC.forEach(function (x) { TITRES[x.id] = x.titre; });
  var memo = { faits: {} }, lu = lire(CLE).faits, journal = lire(JOURNAL), carnet = journal.carnet && typeof journal.carnet === 'object' && !Array.isArray(journal.carnet) ? journal.carnet : {}; FAITS.forEach(function (i) { if (lu && lu[i] === 1) memo.faits[i] = 1; }); S.muet = journal.muet === true;
  function noter() { garder(JOURNAL, { muet: S.muet, carnet: carnet }); }
  function reussi(i) { if (!memo.faits[i]) { memo.faits[i] = 1; garder(CLE, memo); } }
  function grand() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n !== null && n >= 7; }
  function texte(v, e) { if (typeof v === 'function') v = v(e); return Array.isArray(v) ? v[grand() && v[1] ? 1 : 0] : v; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());

  /* ---------- Mila parle ---------- */
  var dernier = '', humeur = '', tour = 0;
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.mila(h); } }
  function ecrit(t, h) { $('#bulle').textContent = insec(t); visage(h || 'content'); }
  function voix(t) { if (O.ouvert) { if (S.muet) return; O.pause(600 + t.length * 80); S.dire(t); veille(); } else if (imiter.va) imiter.suite = t; else S.dire(t); }      // jamais les deux à la fois, ni par-dessus une imitation
  function dit(t, h) { t = t.replace(/([?!.]) ([a-zà-ÿ])/g, function (_, a, b) { return a + ' ' + b.toUpperCase(); }); dernier = t; ecrit(t, h); voix(t); }
  // l'oreille reprend dès que la voix a fini
  function veille() { var ici = tour, t0 = performance.now(); setTimeout(function voir() { if (ici !== tour || !O.ouvert || !O.enPause()) return; var parle = false; try { parle = speechSynthesis.speaking || speechSynthesis.pending; } catch (e) { /* sans voix */ } if (!parle && !S.sonne() && performance.now() - t0 > 900) O.reprendre(); else setTimeout(voir, 120); }, 900); }
  $('#redire').onclick = function () { voix(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) { S.taire(); S.silence(); } else S.ouvrir(); noter(); boutonSon(); };

  /* ---------- les sons fabriqués ---------- */
  function corde(f) { return P.sonCorde(f); }
  function jouer(m, d) { S.pincer(corde(N.hz(m)), d || 1.3); }
  function modele(f) { if (O.ouvert) { O.pause(1500); veille(); } S.pincer(corde(f), 1.3); }
  function bravo() { if (!S.muet) S.suite([[corde(N.hz(72)), 0], [corde(N.hz(76)), 0.11], [corde(N.hz(79)), 0.22]], 0.5); }
  var RICHE = { homme: [1, 0.7, 0.5, 0.3, 0.2], femme: [1, 0.6, 0.35, 0.2], enfant: [1, 0.5, 0.3, 0.15], bebe: [1, 0.8, 0.5, 0.35, 0.2], moustique: [1, 0.6, 0.35, 0.2], abeille: [1, 0.8, 0.6, 0.4, 0.3], bateau: [1, 0.8, 0.7, 0.5, 0.4, 0.3], courant: [1, 0.7, 0.4, 0.3, 0.2], vuvuzela: [0.8, 1, 0.9, 0.7, 0.5, 0.3], telephone: [1], diapason: [1], merle: [1, 0.1] };
  function imiter(id) {      // un son de la vraie vie, refait : la bonne hauteur, le bon mouvement, un mélange simple
    imiter.n = (imiter.n || 0) + 1; imiter.va = false; if (id === 'chat') return S.clics([[25, 180]], 1.6); if (id === 'ukulele') return jouer(60, 1.6); if (id === 'coucou') return S.suite([[N.melange(N.COUCOU[0], [1, 0.15]), 0], [N.melange(N.COUCOU[1], [1, 0.15]), 0.42]], 0.4);
    var ici = tour, t0 = performance.now(), l = RICHE[id], moi = imiter.n = (imiter.n || 0) + 1; imiter.va = true; imiter.suite = ''; (function pas() { var u = (performance.now() - t0) / 1500; if (ici !== tour || moi !== imiter.n) return; if (u >= 1 || S.muet) { imiter.va = false; S.silence(); if (imiter.suite) S.dire(imiter.suite); return; } S.tenir(N.melange(N.contour(id, u), l), 0.8, 0.5); setTimeout(pas, 40); })();
  }

  function taireImitation() { imiter.n = (imiter.n || 0) + 1; imiter.va = false; }

  /* ---------- l'écran ---------- */
  var A = null, prise = null;      // A : l'activité ouverte
  function quitter() { tour++; O.fermer(); S.taire(); S.silence(); imiter.n = (imiter.n || 0) + 1; imiter.va = false; A = null; prise = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; $('#jauge').hidden = true; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 25) : ms); }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'c-bouton gros ' + (/\bun\b/.test(cl || '') ? '' : 'second ') + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function vider() { var z = $('#outils'); z.innerHTML = ''; z.className = ''; return z; }
  function rang(l, cl) { var d = document.createElement('div'); d.className = 'rang ' + (cl || ''); l.forEach(function (b) { if (b) d.appendChild(b); }); return d; }
  function peindre(s, vb) { $('#scene').innerHTML = '<svg viewBox="' + (vb || '0 0 360 240') + '" role="group" aria-label="' + (A ? TITRES[A.id] || A.titre : '') + '">' + s + '</svg>'; }
  function points(k, n) { var z = $('#points'), i, s = ''; for (i = 0; i < n; i++) s += '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; z.innerHTML = s; if (n) z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, n) + ' sur ' + n); else z.removeAttribute('aria-label'); }
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'arts');      // the common style: letters, sizes and paper follow the age
  function entrer(id, ton) {
    quitter(); A = { id: id, titre: TITRES[id] || 'L’oreille du jeu' }; document.body.className = 'cahier e-atelier a-' + id; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', ton || D.TONS[id] || '#35b593'); $('#accueil').hidden = true; $('#atelier').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(A.titre); vider(); $('#scene').innerHTML = ''; points(0, 0);
    history.replaceState(null, '', '#' + id); scrollTo(0, 0);
  }
  // des réponses mélangées, la bonne d'abord dans la liste ; fixe : l'ordre écrit
  function reponses(l, fixe, f) { var o = l.map(function (_, i) { return i; }), i, j, w, z = vider(); if (!fixe) for (i = o.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); w = o[i]; o[i] = o[j]; o[j] = w; } z.className = 'question'; o.forEach(function (n) { var b = bouton(l[n], 'reponse', function () { f(n, b); }); b.dataset.n = n; z.appendChild(b); }); return o.map(function (n) { return l[n]; }); }
  function auChoix(l) { return ' ' + l.map(function (o) { return o.length > 3 ? o.charAt(0).toLowerCase() + o.slice(1) : o; }).join(', ').replace(/, ([^,]*)$/, ' ou $1') + ' ?'; }

  /* ---------- l'accueil : un petit piano qui sonne tout de suite, puis les portes ---------- */
  function etoile(i) { return memo.faits[i] ? '<span class="etoile" role="img" aria-label="Réussi"></span>' : carnet[i] ? '<span class="etoile essai" role="img" aria-label="Essayé"></span>' : ''; }
  function carte(id, ici, plus) { return '<button type="button" class="carte' + (ici === id ? ' ici' : '') + '" data-va="' + id + '" style="--ton:' + (D.TONS[id] || '#35b593') + '">' + D.vue(id) + '<b>' + insec(TITRES[id]) + '</b>' + (plus ? '<small>' + insec(plus) + '</small>' : '') + etoile(id === 'oreille' ? 'oreille4' : id === 'ecoute' ? 'piano' : id) + '</button>'; }
  function accueil() {
    quitter(); var f = memo.faits, l = ['carte', 'corde', 'bouteille', 'paille', 'regle'].concat(grand() ? ['verre'] : [], ['melange', 'oreille', 'ecoute', 'histoires']), ici = l.filter(function (i) { return i === 'oreille' ? !f.oreille4 : i === 'ecoute' ? !f.piano : !f[i] && !carnet[i]; })[0];
    document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#atelier').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'La note en vrai'; points(0, 0); if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    $('#accueil').innerHTML = '<div class="essai"><div class="touches">' + D.piano({ de: 60, a: 60 + octave(), bouton: true }) + '</div><p class="lecture"><b>do</b> <span>262 fois par seconde</span></p><button type="button" class="c-bouton gros un porte' + (ici === 'carte' ? ' ici' : '') + '" data-va="carte">' + insec('La grande échelle des notes') + etoile('carte') + '</button></div>'
      + '<div class="partie"><h2>Au labo, pour de vrai</h2><div class="cartes">' + RC.map(function (x) { return carte(x.id, ici, x.duree + ' min' + (x.id === 'verre' ? ', avec un grand' : '')); }).join('') + '</div></div><div class="partie"><h2>À l’oreille</h2><div class="cartes">' + ['melange', 'oreille', 'ecoute', 'histoires'].map(function (i) { return carte(i, ici); }).join('') + '</div></div>';
    qsa('#accueil [data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; });
    clavier($('.touches'), function (m) { jouer(m); $('.lecture').innerHTML = '<b>' + N.nom(m) + '</b> <span>' + N.ecrire(N.hz(m), 0) + ' fois par seconde</span>'; dernier = N.nom(m) + ' : ' + N.ecrire(N.hz(m), 0) + ' fois par seconde.'; S.dire(dernier); });
    scrollTo(0, 0); dit(Object.keys(f).length ? 'Te revoilà ! Joue sur le piano, ou choisis une carte.' : 'Bonjour, je suis Mila ! Touche une note : elle a un secret, un nombre. Et ensuite, on en fabrique une pour de vrai !');
  }
  function octave() { return innerWidth < 440 ? 11 : 12; }      // au téléphone, sept touches larges : le doigt tombe juste
  function clavier(z, f) { function t(ev) { var g = ev.target.closest('[data-note]'); if (g) f(+g.dataset.note, g); } z.onclick = t; z.onkeydown = function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); t(ev); } }; }
  $('#maison').onclick = accueil;

  /* ---------- la fin d'une activité ---------- */
  function feuille(o) {      // titre, idee, loin, carnet, liens, parent (fonction qui remplit), suite
    var F = $('#feuille'), ici = A && A.id, ordre = ['carte'].concat(RC.map(function (x) { return x.id; }), ['melange', 'oreille', 'ecoute', 'histoires']), k = ordre.indexOf(ici), suite = o.suite || ordre[k + 1] || ''; F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.mila('bravo') + '<h2>' + insec(o.titre) + '</h2></div><p class="idee">' + insec(o.idee) + '</p>' + (o.carnet && o.carnet.length ? '<ul class="mesures">' + o.carnet.map(function (q) { return '<li style="--n:' + D.couleur(N.midi(q[1])) + '"><b>' + insec(q[0]) + '</b>' + N.ecrire(q[1], 0) + ' Hz</li>'; }).join('') + '</ul>' : '') + '<p class="parent" hidden></p>' + '<p class="loin" hidden>' + insec(o.loin || '') + '</p><div class="rang" id="fbs"></div><div class="liens">' + (o.liens || []).concat(RC.some(function (x) { return x.id === ici; }) ? [['../univers/#n:' + ici, 'À quoi ça ressemble ?']] : []).map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = bouton(o.suiteNom || (suite ? 'Continuer' : 'Accueil'), 'un', function () { if (o.va) o.va(); else if (suite) ouvrir(suite); else accueil(); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = o.loin; S.dire(o.loin); }), c = bouton('Encore', '', function () { if (o.encore) o.encore(); else ouvrir(ici); }), r = bouton('Réécouter', '', function () { S.dire(dernier); });
    a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; var l = [a, o.loin && b, c, r]; if (o.parent) o.parent($('.parent'), l); l.forEach(function (q) { if (q) z.appendChild(q); }); a.focus({ preventScroll: true });
    dernier = o.titre + ' ' + o.idee + (o.dire ? ' ' + o.dire : ''); bravo(); S.dire(dernier);
  }

  /* ---------- un son en vrai : le micro, ou l'oreille de l'enfant ----------
   * q : une étape « son » (voir recettes.js) ; e : l'état ; fini(f, avecMicro) */
  var secret = false;
  function reel(q, e, fini) {
    var cible = q.but === 'do' ? N.hz(60) : q.but === 'cible' ? q.cible(e) : 0, tol = q.tol || (q.but === 'do' ? 30 : 35), depuis = 0, mieux = null, mauvais = 0, parle = 0, affiche = 0, mot = '', gagne = false, etat = '';
    function repos() {
      O.fermer(); etat = 'repos'; $('#jauge').hidden = true; var z = vider(), m = bouton('Écouter avec le micro', 'un micro', ouvre); m.id = 'micro'; z.appendChild(rang([m])); var s = bouton('Sans micro', '', sans); s.id = 'sans';
      z.appendChild(rang([cible ? bouton('Écouter le modèle', 'cloche', function () { modele(cible); }) : null, s])); var p = document.createElement('p'); p.className = 'secret'; p.textContent = insec('Le micro écoute, c’est tout : rien n’est enregistré, rien n’est envoyé.'); z.appendChild(p);
    }
    function jauge(ecart, nom, hz) { $('#aiguille').innerHTML = D.jauge({ ecart: ecart, tol: tol, seule: !cible }); $('#lu b').textContent = nom; $('#lu span').textContent = insec(hz); }
    function ouvre() {
      S.taire(); S.silence(); etat = 'attente'; var ici = tour, z = vider(); z.appendChild(rang([bouton('J’attends le micro…', '', function () { })])); z.querySelector('button').disabled = true;
      O.ouvrir(entendu, q.pince).then(function () {
        if (ici !== tour) return O.fermer(); etat = 'ouvert'; $('#jauge').hidden = false; jauge(null, '…', 'J’écoute'); var z = vider(), f = bouton('Fermer le micro', '', repos), g = q.but === 'do' ? bouton('Garder ma note', '', function () { if (mieux) finir(mieux); }) : null; f.id = 'fermermicro'; if (g) { g.id = 'garder'; g.hidden = true; }
        z.appendChild(rang([cible ? bouton('Écouter le modèle', 'cloche', function () { modele(cible); }) : null, g, f])); ecrit(consigne(), 'ecoute');
      }).catch(function () { if (ici !== tour || etat !== 'attente') return; sans('Le micro n’est pas ouvert. Ce n’est pas grave : tes oreilles suffisent !'); });
    }
    function consigne() { return texte(q.dit, e); }
    // ce que le jeu pense de cette note : [réussi, écart à montrer, conseil]
    function juger(f) {
      if (q.but === 'libre') return [true, 0, '']; if (q.but === 'plus' || q.but === 'moins') { var c = N.cents(f, e[q.ref]); return [q.but === 'plus' ? c > 70 : c < -45, null, texte(q.pareil)]; }
      var d = N.ecart(f, cible, q.but === 'do' || q.octave), k = f / cible; if (Math.abs(d) <= tol) return [true, d, '']; if (q.sauteSi && k > 2.7 && k < 3.4) return [false, 300, texte(q.sauteSi)]; return [false, d, texte(d < 0 ? q.grave : q.aigu)];
    }
    function entendu(r, t) {
      if (gagne || etat !== 'ouvert') return; if (r.etat === 'perdu') return repos();
      if (r.etat === 'note') {
        var j = juger(r.f); mieux = r.f; affiche = t; jauge(j[1], N.nom(r.m), N.ecrire(r.f, 0) + ' Hz'); if ($('#garder')) $('#garder').hidden = false;
        if (j[0]) { mauvais = 0; mot = ''; if (!depuis) depuis = t; visage('bravo'); if (q.pince || t - depuis >= (q.but === 'libre' ? 450 : 260)) finir(r.f); return; }
        depuis = 0; mot = j[2] || ''; if (!mauvais) mauvais = t; if (mot) ecrit((Math.abs(j[1] || 99) < 90 ? 'Presque ! ' : '') + mot, 'ecoute');
      } else {
        if (r.etat !== 'cherche') depuis = 0; if (t - affiche > 1500 && r.etat !== 'cherche') { affiche = t; jauge(null, '…', r.etat === 'flou' ? 'pas une note claire' : 'J’écoute'); mauvais = r.etat === 'flou' ? mauvais || t : mauvais; if (r.etat === 'flou') { mot = 'Je n’entends pas une note claire. ' + (q.pince ? 'Laisse sonner, sans bruit autour.' : 'Continue doucement, sans bruit autour.'); ecrit(mot, 'ecoute'); } }
      }
      // un conseil dit à voix haute : l'oreille se met en pause, pour ne pas s'écouter elle-même
      if (mot && mauvais && t - mauvais > (r.etat === 'silence' ? 500 : 2500) && t - parle > 6500) { parle = t; mauvais = 0; if (!S.muet) { O.pause(700 + mot.length * 80); S.dire(mot); veille(); } }
    }
    function finir(f) { gagne = true; O.fermer(); $('#jauge').hidden = false; jauge(0, N.nom(N.midi(f)), N.ecrire(f, 0) + ' Hz'); vider(); visage('bravo'); if (!S.muet) S.pincer(corde(f), 0.9); apres(950, function () { fini(f, true); }); }
    // sans micro : on compare à l'oreille, avec le modèle ou un vrai piano
    function sans(intro) {
      O.fermer(); etat = 'sans'; $('#jauge').hidden = true; intro = typeof intro === 'string' ? intro + ' ' : ''; var z = vider();
      if (q.but === 'libre') {
        var bas = q.pince ? 72 : 60, choisie = null; dit(intro + 'Cherche ta note sur ce petit piano. Laquelle lui ressemble ?', 'ecoute'); var b = document.createElement('div'); b.className = 'touches'; z.appendChild(b); var ok = bouton('C’est celle-là', 'un', function () { if (choisie) fini(N.hz(choisie), false); }); ok.id = 'celle'; ok.disabled = true;
        var refaire = function () { var a = {}; if (choisie) a[choisie] = '#ffe28a'; b.innerHTML = D.piano({ de: bas, a: bas + octave(), bouton: true, allume: a }); }; refaire(); clavier(b, function (m) { choisie = m; ok.disabled = false; refaire(); jouer(m); });
        z.appendChild(rang([bouton('Plus grave', '', function () { if (bas > 36) bas -= 12; choisie = null; ok.disabled = true; refaire(); jouer(bas); }), bouton('Plus aigu', '', function () { if (bas < 84) bas += 12; choisie = null; ok.disabled = true; refaire(); jouer(bas); }), ok])); return;
      }
      var rel = q.but === 'plus' || q.but === 'moins'; dit(intro + (rel ? 'Écoute bien ton son. Par rapport à tout à l’heure, il est…' : 'Écoute le modèle, ou le piano, puis ta note. La tienne est…'), 'ecoute');
      var rep = function (d) { return function () { var juste = rel ? (q.but === 'plus' ? d === 1 : d === -1) : d === 0; if (juste) { bravo(); vider(); var f = rel ? e[q.ref] * (q.but === 'plus' ? 1.22 : 0.8) : cible; return apres(600, function () { fini(f, false); }); } dit(rel ? texte(q.pareil) : texte(d < 0 ? q.grave : q.aigu), 'ecoute'); }; };
      if (cible) z.appendChild(rang([bouton('Écouter le modèle', 'cloche', function () { modele(cible); }), bouton('Avec le micro', '', repos)])); z.appendChild(rang([bouton('Plus grave', 'juge', rep(-1)), bouton('Pareille', 'juge', rep(0)), bouton('Plus aiguë', 'juge', rep(1))], 'juges')); if (!cible) z.appendChild(rang([bouton('Avec le micro', '', repos)]));
    }
    A.retour = repos; repos(); if (!secret) { secret = true; return ' Le micro ne garde rien.'; } return '';
  }

  /* ---------- le labo : une recette, une étape par écran ---------- */
  var PIANO = { id: 'piano', titre: 'Au vrai piano', but: 'Joue do, mi et sol sur un vrai piano, et vérifie avec le jeu.', init: function () { return { vue: 'piano' }; }, etapes: [[60, 'Appuie sur cette touche d’un vrai piano, juste à gauche des deux noires. Ou chante-la !', 'do'], [64, 'Maintenant le mi, juste à droite des deux noires.', 'mi'], [67, 'Et le sol. Do, mi, sol : ensemble, ils font un accord.', 'sol']].map(function (q) { return { t: 'son', but: 'cible', octave: true, cible: function () { return N.hz(q[0]); }, note: q[0], garde: q[2], dit: [q[1]], grave: ['Un peu trop grave : regarde bien la touche allumée.'], aigu: ['Un peu trop aigu : regarde bien la touche allumée.'], oui: function () { return 'C’est un ' + q[2] + ' !'; } }; }),
    idee: 'Le piano et le jeu sont d’accord : chaque touche a son nombre. Le do du milieu, 262.', loin: 'Un piano un peu désaccordé donne des nombres un peu différents : l’aiguille se trompe alors du même côté pour toutes les notes. C’est un accordeur qui remet tout en place.', liens: [['../partitions/', 'Jouer un morceau au piano']] };
  function recette(x) {
    entrer(x.id, x.id === 'piano' ? D.TONS.ecoute : 0); A.titre = x.titre; $('#titre').textContent = insec(x.titre); var e = x.init(), k = -1, verrou = false, mic = true, l = [], brins = []; A.e = e; A.k = function () { return k; }; A.n = x.etapes.length;
    function vue(q) {
      var i;
      if (e.vue === 'corde') { var d = q.demi || 0, m = []; if (k > 4) x.etapes.forEach(function (y, n) { if (y.demi && n <= k) m.push({ frac: Math.pow(2, -y.demi / 12), nom: N.nom(N.midi(e.base) + y.demi), c: D.couleur(N.midi(e.base) + y.demi), ici: n === k }); }); if (k > 3) m.unshift({ frac: 1, nom: N.nom(N.midi(e.base)), c: D.couleur(N.midi(e.base)), ici: !d }); return D.corde({ mat: e.mat, frac: Math.pow(2, -d / 12), marques: m, ecrit: k > 3 ? N.cm(N.corde(e.long, d)) + ' cm' : '', pince: q.t === 'son' }); }
      if (e.vue === 'bouteille') { if (q.eau !== undefined) e.eau = q.eau; return D.bouteille({ vibre: k > 4 && !q.taper ? 'l’air' : '', mat: q.taper ? 'verre' : e.mat, eau: e.eau, geste: q.taper ? 'tape' : 'souffle', verse: q.but === 'plus' || q.but === 'cible', air: k > 2 }); }
      if (e.vue === 'paille') { i = q.note ? [72, 74, 76].indexOf(q.note) : undefined; return D.pailles({ l: [72, 74, 76].map(function (m, n) { return [m, N.tuyau(N.hz(m), e.temp, e.large / 10), n < e.faites || e.montre === n]; }), ici: e.montre !== undefined ? e.montre : i, large: e.large, outils: !q.note && e.montre === undefined }); }
      if (e.vue === 'regle') { if (q.long) e.long = q.long; return D.regle({ long: e.long }); } if (e.vue === 'verre') { if (q.eau !== undefined) e.eau = q.eau; return D.verre({ eau: e.eau, verse: q.but === 'moins' || q.but === 'cible' }); }
      var a = {}; a[q.note] = '#ffe28a'; return r0() + '<svg x="20" y="58" width="320" height="122" viewBox="0 0 352 122">' + D.piano({ de: 60, a: 72, allume: a }).replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</svg>' + '<g class="saute" transform="translate(' + (20 + [60, 64, 67].indexOf(q.note) * 2 * 40 + 20) + ' 40)">' + D.p('M-12-14H12V0H20L0 20L-20 0H-12Z', '#ff6b5e', D.S) + '</g>';
    }
    function r0() { return D.r(-600, -600, 1560, 1440, 0, '#d9f0f7'); }
    function montrer(avant) {
      var q = x.etapes[k], z, plus = ''; verrou = false; $('#jauge').hidden = true; peindre(vue(q)); points(k, x.etapes.length); avant = avant ? avant + ' ' : '';
      if (q.t === 'choisir') { z = vider(); z.className = 'question'; q.l.forEach(function (o) { var b = bouton(o[1], 'reponse', function () { if (verrou) return; verrou = true; e[q.k] = o[0]; b.classList.add('bon'); peindre(vue(q)); if (q.apres) q.apres(e); apres(450, function () { suivre(''); }); }); b.dataset.v = o[0]; z.appendChild(b); }); return dit(avant + texte(q.dit, e) + auChoix(q.l.map(function (o) { return o[1]; })), 'content'); }
      if (q.t === 'devine') { var ch = q.choix; z = reponses(ch, true, function (n, b) { if (verrou) return; verrou = true; b.classList.add('mis'); e[q.k] = n; l.push(n === q.bon); apres(400, function () { suivre('C’est noté. On va bien voir !'); }); }); return dit(avant + texte(q.dit, e) + auChoix(['plus aigu', 'pareil', 'plus grave']), 'ecoute'); }
      if (q.t === 'constat') { var o = reponses(q.choix, false, function (n, b) { if (verrou) return; if (n) { b.classList.add('faux'); b.disabled = true; return dit(texte(q.non, e), 'ecoute'); } verrou = true; b.classList.add('bon'); bravo(); apres(800, function () { suivre(texte(q.oui, e)); }); }); return dit(avant + texte(q.q, e) + auChoix(o), 'ecoute'); }
      if (q.t === 'regler') { z = vider(); q.l.forEach(function (c) { var n = document.createElement('label'), r; n.className = 'curseur'; n.innerHTML = '<span></span><small>' + c.bouts[0] + '</small><input type="range" data-k="' + c.k + '" min="' + c.min + '" max="' + c.max + '" step="' + c.pas + '"><small>' + c.bouts[1] + '</small>'; r = n.querySelector('input'); r.value = e[c.k]; r.setAttribute('aria-label', c.nom); var m = function () { n.firstChild.textContent = insec(c.nom + ' : ' + c.ecrit(e)); }; m(); r.oninput = function () { e[c.k] = +r.value; m(); peindre(vue(q)); }; z.appendChild(n); }); z.appendChild(rang([bouton('C’est réglé', 'un', function () { suivre(''); })])); return dit(avant + texte(q.dit, e)); }
      if (q.t === 'voir') { z = vider(); var fait = bouton('C’est fait', 'un', function () { suivre(''); }); fait.id = 'fait'; z.appendChild(rang([q.montre ? bouton(q.montre === 'lune' ? 'Montre-moi' : 'Écouter', 'cloche', function () { if (q.montre === 'lune') lune(q); else S.suite([[P.pur(1180).concat([[2650, 0.25]]), 0], [P.pur(1180).concat([[2650, 0.25]]), 0.45], [P.pur(740).concat([[1660, 0.25]]), 1.1], [P.pur(740).concat([[1660, 0.25]]), 1.55]], 0.5); }) : null, fait])); return dit(avant + texte(q.dit, e)); }
      plus = reel(q, e, function (f, avecMicro) { e[q.garde] = f; if (!avecMicro) mic = false; brins.push([q.but === 'do' || q.but === 'cible' ? N.nom(N.midi(f)) : { f0: 'vide', f1: 'un tiers d’eau', t0: 'tapé, peu d’eau', t1: 'tapé, plein', r0: '10 cm', r1: '7 cm', v0: 'vide', v1: 'à moitié' }[q.garde] || '', f]); if (e.vue === 'paille') e.faites++; bravo(); suivre(avecMicro || q.but === 'cible' || q.but === 'do' ? texte(q.oui, e) : 'Bravo, tu as bien écouté !'); }); dit(avant + texte(q.dit, e) + plus);
    }
    function lune(q) { var air = [72, 72, 72, 74, 76, 74, 72, 76, 74, 74, 72], t = [1, 1, 1, 1, 2, 2, 1, 1, 1, 1, 3], d = 0; if (A.joue) return; A.joue = true; air.forEach(function (m, i) { apres(d * 330, function () { e.montre = [72, 74, 76].indexOf(m); peindre(vue(q)); jouer(m, 0.35 * t[i] + 0.15); }); d += t[i]; }); apres(d * 330, function () { e.montre = undefined; A.joue = false; peindre(vue(q)); }); }
    function suivre(oui) { do k++; while (x.etapes[k] && x.etapes[k].si && !x.etapes[k].si(e)); A.joue = false; if (x.etapes[k]) return montrer(oui); fini(oui); }
    function fini(oui) {
      verrou = true; points(x.etapes.length, x.etapes.length); $('#jauge').hidden = true; vider(); carnet[x.id] = { q: Date.now(), l: brins.slice(0, 12), micro: mic ? 1 : 0 }; noter(); if (mic) reussi(x.id); var sur = !l.length ? '' : l[0] ? 'Et tu avais bien deviné !' : 'Et tu as eu une surprise : c’est comme ça qu’on apprend !';
      feuille({ titre: mic ? 'Tu l’as fait en vrai !' : 'Belle expérience !', idee: x.idee, loin: x.loin, liens: x.liens, carnet: mic ? brins : [], dire: [oui && x.id === 'piano' ? oui : '', sur].join(' ').trim(), suite: x.id === 'piano' ? 'histoires' : '', parent: mic ? null : function (p, b) { valider(p, b, l); } });
    }
    // sans micro, le jeu n'a rien entendu : c'est un parent qui dit oui, dans son espace
    function valider(p, b, l) { var j = null; try { j = J && J.actif && J.actif(); } catch (z) { /* sans joueur */ } p.hidden = false; if (!j || !M) { p.textContent = insec('Montre ta note à un grand : qu’en pense-t-il ?'); return; } p.textContent = insec('Sans micro, je n’ai pas pu entendre. Un parent peut dire oui, et tes points arriveront.'); var c = bouton('Montrer à un parent', 'cloche', function () { var ok = M.essayer(j.id, 'ecole/notes/' + x.id, x.titre, x.but, l[0] === undefined ? 0 : l[0] ? 1 : 3); c.disabled = true; p.textContent = insec(ok ? 'C’est demandé ! Un parent le verra dans son espace.' : 'C’est déjà demandé, ou il y a trop de demandes. Un parent les verra.'); dernier = p.textContent; S.dire(dernier); }); c.id = 'parent'; b.splice(1, 0, c); }
    suivre('');
  }

  /* ---------- la grande échelle des notes ---------- */
  function echelle() {
    entrer('carte'); var m = 57, k = 0, son = null, large = 400, bouge = 0, anime = 0, derniere = 0, verrou = false, zone = $('#scene'); A.n = 5;
    var ET = [
      { but: 60, dit: ['Glisse l’échelle jusqu’à la touche dorée : c’est le do du milieu.', 'Voici toutes les notes, de la plus grave à la plus aiguë. Fais glisser l’échelle jusqu’à la touche dorée : le do du milieu du piano.'], si: function () { return Math.round(m) === 60 && !son; }, oui: ['Le do ! La corde va et vient 262 fois en une seconde.', 'Le do du milieu : la corde va et vient 262 fois en une seconde. Ce nombre s’appelle la fréquence. On l’écrit 261,6 hertz.'] },
      { but: 69, dit: ['Et maintenant, le la : 440.', 'Trouve maintenant le la du diapason, celui qui sert à accorder tous les instruments : 440 hertz.'], si: function () { return Math.round(m) === 69 && !son; }, oui: ['440 fois par seconde ! Plus vite, donc plus aigu.'] },
      { but: 72, dit: ['Va jusqu’au do suivant, plus haut.', 'Monte jusqu’au do suivant, et regarde bien son nombre.'], si: function () { return Math.round(m) === 72 && !son; }, oui: ['523 : deux fois plus que 262. Un autre do, c’est deux fois plus vite !', '523 hertz : deux fois 262, à un cheveu près. D’un do au suivant, la fréquence double toujours. Cela s’appelle une octave.'] },
      { but: 0, dit: ['Touche les images. Trouve un son de la vraie vie qui ressemble au do du milieu !', 'Les images sont des sons de la vraie vie, à leur vraie hauteur. Lequel sonne à peu près comme le do du milieu, 262 ? Je les imite, ce ne sont pas des enregistrements.'], si: function () { return son && N.sonne(son, 60); }, oui: ['Oui, tout près du do !', 'Oui, le do du milieu est dans sa plage. Mais dans la vraie vie, une note n’est presque jamais seule : elle glisse, et elle en cache d’autres.'] },
      { dit: ['Une corde qui va plus vite fait un son…', 'Alors, à ton avis : une corde qui va et vient plus de fois par seconde fait un son…'], choix: ['Plus aigu', 'Plus grave', 'Plus fort'], non: 'Regarde le la : 440. Et il est plus haut que le do.' }];
    function taille() { var b = zone.getBoundingClientRect(); large = Math.max(200, D.H * b.width / Math.max(1, b.height)); }
    function dessiner() { taille(); peindre('<g id="bande">' + D.echelle(ET[k] && ET[k].but) + '</g><g id="repere" pointer-events="none"></g>', '0 0 ' + large.toFixed(1) + ' ' + D.H); var s = zone.firstChild; s.querySelector('#repere').innerHTML = D.t('M' + (large / 2) + ' 0V180', 4, '#ff4d3d', ' class="rouge" opacity=".85"') + D.p('M' + (large / 2 - 10) + ' 172H' + (large / 2 + 10) + 'L' + (large / 2) + ' 188Z', '#ff4d3d', ' stroke="#fff" stroke-width="2"'); placer(); }
    function placer() { var b = $('#bande'); if (!b) return; b.setAttribute('transform', 'translate(' + (large / 2 - D.X(m)).toFixed(1) + ' 0)'); qsa('[data-touche].ici', b).forEach(function (g) { g.classList.remove('ici'); }); var rouge = $('#repere .rouge'); if (rouge) rouge.setAttribute('opacity', son ? 0.18 : 0.85); var g = b.querySelector('[data-touche="' + Math.round(m) + '"]'); if (g) g.classList.add('ici'); qsa('[data-son]', b).forEach(function (g) { g.classList.toggle('ici', !!son && g.dataset.son === son.id); }); qsa('[data-plage]', b).forEach(function (g) { g.classList.toggle('ici', !!son && g.dataset.plage === son.id); }); ecrire(); }
    function onde(f) { var d = '', i, n = 260; for (i = 0; i <= n; i++) d += (i ? 'L' : 'M') + i + ' ' + (22 - 17 * Math.sin(2 * Math.PI * f * i / n / 50)).toFixed(1); return '<svg viewBox="0 0 260 44" preserveAspectRatio="none" aria-hidden="true">' + D.t(d, 3, '#8effd8') + '</svg>'; }
    function ecrire() {
      var z = $('.fiche'); if (!z) return; var f = N.hz(m), q = Math.round(m), pres = Math.abs(m - q) < 0.02;
      z.innerHTML = '<div class="gros-nom" style="--n:' + D.couleur(m) + '"><b>' + (son ? D.svg('-26 -26 52 52', D.image(son.id)) : N.nom(m)) + '</b></div><div class="nombre"><b>' + insec(son ? (son.de === son.a || son.a - son.de < 6 ? 'Environ ' + N.ecrire(son.a, 0) : 'De ' + N.ecrire(son.de, 0) + ' à ' + N.ecrire(son.a, 0)) + ' Hz' : N.ecrire(f) + ' Hz') + '</b><span>' + insec(son ? son.nom + (son.de <= 262 && son.a >= 250 ? '' : '') : pres ? 'va et vient ' + N.ecrire(f, 0) + ' fois par seconde' : 'entre deux touches') + '</span></div>' + '<div class="vague">' + onde(son ? N.hz(N.midi(son.ici)) : f) + '</div>'; var r = $('#outils input'); if (r) r.value = q;
    }
    function sonner(tenu) { var f = N.hz(m); if (tenu) { var t = performance.now(); if (t - derniere < 45) return; derniere = t; S.tenir(P.harmoniques(f, [1, 2, 3, 4]), 0.9, 0.6); } else S.pincer(corde(f), 1.4); }
    function aller(v, apresQuoi) { var a = m, t0 = 0, ici = tour, moi = ++anime; v = Math.max(D.BAS + 1, Math.min(D.HAUT - 1, v)); if (CALME || VITE || Math.abs(a - v) < 0.05) { m = v; placer(); return apresQuoi(); } requestAnimationFrame(function pas(t) { if (ici !== tour || moi !== anime) return; t0 = t0 || t; var u = Math.min(1, (t - t0) / 380); u = u * u * (3 - 2 * u); m = a + (v - a) * u; placer(); if (u < 1) requestAnimationFrame(pas); else { m = v; placer(); apresQuoi(); } }); }
    function toucher(v) { taireImitation(); son = null; aller(Math.round(v), function () { sonner(); verifier(true); }); }
    function vie(id) { son = N.SONS.filter(function (s) { return s.id === id; })[0]; var s = son; aller(N.midi(s.ici), function () { imiter(id); if (!verifier()) { dernier = texte(s.dit); ecrit(dernier); voix(dernier); } }); }
    function verifier(simple) { var q = ET[k]; if (verrou) return true; if (!q || !q.si || !q.si()) { if (simple && !son) { if (q && q.but) ecrit(texte(q.dit)); voix(N.nom(m).replace('♯', ' dièse').replace('  ', ' ') + ' : ' + N.ecrire(N.hz(m), 0) + ' fois par seconde.'); } return false; } verrou = true; var oui = (k === 3 ? texte(son.dit) + ' ' : '') + texte(q.oui); k++; points(k, 5); if (k < 4) { verrou = false; dessiner(); outils(); dit(oui + ' ' + texte(ET[k].dit), 'bravo'); return true; } dit(oui, 'bravo'); outils(); apres(1200 + oui.length * 65, function () { verrou = false; dessiner(); outils(); var o = question(); dit(texte(ET[4].dit) + auChoix(o), 'ecoute'); }); return true; }
    function question() { var q = ET[4], z = vider(), h = [], o = reponses(q.choix, false, function (n, b) { if (verrou) return; if (n) { b.classList.add('faux'); b.disabled = true; return dit(q.non, 'ecoute'); } verrou = true; b.classList.add('bon'); k = 5; points(5, 5); reussi('carte'); apres(700, function () { feuille({ titre: 'Tu sais lire l’échelle !', idee: 'Une note, c’est un nombre : combien de fois ça vibre en une seconde. Plus vite, c’est plus aigu.', loin: 'Le do du milieu fait 261,6 hertz, parce que le la est fixé à 440 et que douze pas égaux doublent la fréquence. Un pas, c’est environ 6 pour cent de plus. Nos oreilles entendent à peu près de 20 à 20 000 hertz ; le piano va de 27,5 à 4 186.', liens: [['../jeu-son/#octave', 'Deux fois plus vite'], ['../jeu-melodies/notes.html', 'Les gammes']], encore: libre }); }); }); return o; }
    function outils() {
      if (k === 4 && !verrou) return; var z = vider(), f = document.createElement('div'); f.className = 'fiche'; z.appendChild(f); var c = document.createElement('div'); c.className = 'glisse'; c.innerHTML = '<input type="range" min="21" max="108" step="1" aria-label="Toute l’échelle, du grave à l’aigu">';
      var r = c.querySelector('input'); r.oninput = function () { taireImitation(); son = null; anime++; m = +r.value; placer(); sonner(true); clearTimeout(bouge); var ici = tour; bouge = setTimeout(function () { if (ici === tour) verifier(true); }, VITE ? 80 : 500); }; c.insertBefore(fleche('Un pas plus grave', '‹', -1), r); c.appendChild(fleche('Un pas plus aigu', '›', 1)); z.appendChild(c); ecrire();
    }
    function fleche(n, s, d) { var b = bouton(s, 'pas', function () { toucher(Math.max(21, Math.min(108, Math.round(m) + d))); }); b.setAttribute('aria-label', n); return b; }
    function libre() { quitter(); echelle(); k = 9; ET[9] = null; dessiner(); outils(); points(0, 0); dit('Promène-toi ! Touche les images et les touches, de la plus grave à la plus aiguë.'); }
    A.presser = function (ev) { var g = ev.target.closest('[data-touche], [data-son]'); prise = { x: ev.clientX, m: m, g: g, va: false }; anime++; };
    A.tirer = function (ev) { var dx = ev.clientX - prise.x; if (!prise.va && Math.abs(dx) < 7) return; prise.va = true; taireImitation(); son = null; var b = zone.getBoundingClientRect(); m = Math.max(D.BAS + 1, Math.min(D.HAUT - 1, prise.m - dx * D.H / b.height / D.PAS)); placer(); sonner(true); };
    A.lacher = function (p) { if (p.va) return aller(Math.max(21, Math.min(108, Math.round(m))), function () { S.silence(); sonner(); verifier(true); }); if (!p.g) return; if (p.g.dataset.son) vie(p.g.dataset.son); else toucher(+p.g.dataset.touche); };
    A.taille = function () { if ($('#bande')) dessiner(); }; A.m = function () { return m; }; A.k = function () { return k; }; A.va = toucher; A.vie = vie;
    outils(); dessiner(); points(0, 5); dit(texte(ET[0].dit)); if (memo.faits.carte) { k = 9; dessiner(); points(0, 0); dit('Promène-toi ! Touche les images et les touches, de la plus grave à la plus aiguë.'); }
  }

  /* ---------- les sons cachés : les harmoniques du do, puis deux instruments ---------- */
  function melange() {
    entrer('melange'); var n = 0, k = 0, verrou = false, l = [], flute = Math.random() < 0.5 ? 0 : 1, ouï = {}; A.n = 3; A.k = function () { return k; }; A.flute = function () { return flute; };
    function voir(q) { peindre(D.tours(q)); }
    function ajoute() { if (n >= 8 || verrou) return; n++; l = Array.from({ length: n }, function (_, i) { return 1 / (1 + i * 0.55); }); voir(l); var h = N.harmonique(60, n); S.tenir(N.melange(N.hz(60), l), 1, 1.5); outils(); if (n === 8) { k = 1; points(1, 3); verrou = true; dit('Et de huit ! C’est toujours le même do, mais il est devenu riche et brillant.', 'bravo'); return apres(5200, deux); } dit(n === 1 ? ['D’abord un do tout seul, tout lisse : 262.'][0] : 'La ' + n + 'e va ' + n + ' fois plus vite : ' + (n === 7 ? 'presque un la dièse' : (n === 2 || n === 4 ? 'encore un do' : 'un ' + h.nom)) + ' ! La note reste un do.'); }
    function outils() { var z = vider(), b = bouton(n ? 'Ajouter la suivante' : 'Écouter le do', 'un', ajoute); b.id = 'ajoute'; z.appendChild(rang([b, n ? bouton('Encore', '', function () { S.tenir(N.melange(N.hz(60), l), 1, 1.6); }) : null])); }
    function instrument(i) { var T = N.TIMBRES[i === flute ? 'flute' : 'piano'], p = N.melange(N.hz(60), T.l); ouï[i] = 1; voir(T.l); if (T.pince) S.pincer(p, 1.7); else { S.silence(); S.tenir(p, 0.25, 1.5); apres(90, function () { S.tenir(p, 0.9, 1.4); }); } }
    function deux() {
      verrou = false; voir([]); points(1, 3); var z = vider(); z.appendChild(rang([0, 1].map(function (i) { var b = bouton('Son ' + (i + 1), 'cloche', function () { if (!verrou) instrument(i); }); b.dataset.son = i; return b; }))); z.appendChild(rang([0, 1].map(function (i) { var b = bouton('La flûte, c’est le ' + (i + 1), 'reponse', function () { if (verrou) return; if (!ouï[0] || !ouï[1]) return dit('Écoute d’abord les deux sons.', 'ecoute'); if (i !== flute) { b.classList.add('faux'); b.disabled = true; return dit('Celui-ci frappe d’un coup, puis s’éteint : c’est le piano. La flûte, c’est un souffle qui dure.', 'ecoute'); } verrou = true; b.classList.add('bon'); k = 2; points(2, 3); bravo(); apres(700, quoi); }); b.dataset.n = i === flute ? 0 : 1; return b; })));
      dit('Une flûte et un piano jouent le même do. Je les imite, avec deux recettes simples. Écoute les deux : lequel est la flûte ?', 'ecoute');
    }
    function quoi() { verrou = false; var o = reponses(['Les sons cachés dedans', 'La note', 'La fréquence du do'], false, function (n, b) { if (verrou) return; if (n) { b.classList.add('faux'); b.disabled = true; return dit('C’est le même do, 262, pour les deux. Regarde les tours !', 'ecoute'); } verrou = true; b.classList.add('bon'); reussi('melange'); k = 3; points(3, 3); apres(700, function () { feuille({ titre: 'Tu as l’oreille fine !', idee: 'Une vraie note est un mélange : une note de base, et d’autres plus aiguës, cachées dedans. Ce mélange fait reconnaître un piano ou une flûte.', loin: 'La note de base s’appelle la fondamentale. Les autres sont les harmoniques : deux fois, trois fois, quatre fois sa fréquence. La façon dont le son commence et s’éteint compte beaucoup aussi. Les recettes du jeu sont simplifiées : une vraie flûte change de mélange quand on souffle plus fort.', liens: [['../jeu-son/#harmoniques', 'Fabriquer son timbre'], ['../jeu-orchestre/', 'Les instruments']] }); }); }); dit('Oui ! Même do, mais pas le même son. Qu’est-ce qui change ?' + auChoix(o), 'ecoute'); }
    voir([]); outils(); points(0, 3); dit(texte(['Une vraie note en cache d’autres ! Écoute-les arriver, une par une.', 'Dans la vraie vie, une note n’est presque jamais seule : c’est un mélange. Écoute les sons cachés arriver un par un, sur le do du milieu.']));
  }

  /* ---------- le jeu d'oreille ---------- */
  var SERIES = [{ nom: 'Loin', ecarts: [12, 9, 7, 5] }, { nom: 'Près', ecarts: [4, 3, 2, 1] }, { nom: 'Trois notes', notes: [60, 64, 67] }, { nom: 'Toutes', notes: [60, 62, 64, 65, 67, 69, 71, 72] }], BUT = 8;
  function oreille(i) {
    entrer('oreille'); if (i === undefined) { i = [0, 1, 2, 3].filter(function (n) { return !memo.faits['oreille' + (n + 1)]; })[0]; if (i === undefined) i = 3; } var s = SERIES[i], bon = 0, a = 0, b = 0, essai = 0, verrou = true, avant = null; A.n = BUT; A.k = function () { return bon; }; A.reponse = function () { return s.notes ? b : b > a ? 1 : -1; }; A.verrou = function () { return verrou; }; A.serie = i;
    function hasard(l) { return l[Math.floor(Math.random() * l.length)]; }
    function vue(allume) { if (s.notes) return peindre(D.r(-600, -600, 1560, 1440, 0, 'url(#nCiel)') + '<svg x="4" y="64" width="352" height="122" viewBox="0 0 352 122">' + D.piano({ de: 60, a: 72, allume: allume }).replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</svg>' + D.x(180, 44, 21, allume && allume.fini ? N.nom(b) : 'do, puis ?')); var h = allume ? (b > a ? -34 : 34) : 0; peindre(D.r(-600, -600, 1560, 1440, 0, 'url(#nCiel)') + D.g('translate(0 0)', D.nichoir(110, 136 - h, '#ff8a5b') + D.nichoir(250, 136 + h, '#8a72e0')) + D.x(110, 112 - h, 0, '') + D.g('translate(110 ' + (74 - h) + ')', D.g('scale(.9)', D.image('merle'))) + D.g('translate(250 ' + (74 + h) + ')', D.g('scale(.9)', D.image('merle'))) + (allume ? D.t('M140 ' + (100 - h) + 'Q180 100 220 ' + (100 + h), 5, '#ff6b5e', ' stroke-dasharray="2 11"') : D.x(250, 40, 28, '?'))); }
    function sons() { S.suite([[corde(N.hz(a)), 0], [corde(N.hz(b)), 0.75]], 0.85); }
    function poser() {
      essai = 0; verrou = false; if (s.notes) { a = 60; do b = hasard(s.notes); while (b === avant); avant = b; } else { a = 57 + Math.floor(Math.random() * 12); b = a + hasard(s.ecarts.slice(0, 2 + Math.floor(bon / 3))) * (Math.random() < 0.5 ? 1 : -1); } vue(); points(bon, BUT); var z = vider();
      z.appendChild(rang([bouton('Réentendre', 'cloche', function () { if (!verrou) sons(); })])); if (s.notes) { var q = document.createElement('div'); q.className = 'rang notes'; s.notes.forEach(function (m) { var c = bouton(m === 72 ? 'do' : N.nom(m), 'reponse note', function () { repondre(m, c); }); c.dataset.m = m; if (m === 72) c.setAttribute('aria-label', 'do du dessus'); c.style.setProperty('--n', D.couleur(m)); q.appendChild(c); }); z.appendChild(q); } else z.appendChild(rang([[1, 'Plus haut'], [-1, 'Plus bas']].map(function (q) { var c = bouton(q[1], 'reponse', function () { repondre(q[0], c); }); c.dataset.m = q[0]; return c; })));
      apres(200, sons);
    }
    function repondre(v, c) {
      if (verrou) return; var juste = s.notes ? v === b : v === (b > a ? 1 : -1); if (!essai++ && J && J.resultat) try { J.resultat(juste); } catch (z) { /* sans joueur */ }
      if (!juste) { c.classList.add('faux'); c.disabled = true; ecrit(s.notes ? 'Presque ! La note mystère est ' + (b > v ? 'plus haute.' : 'plus basse.') + ' Écoute encore.' : 'Écoute encore : la deuxième monte, ou descend ?', 'ecoute'); dernier = $('#bulle').textContent; S.dire(dernier); if (bon && essai === 1) bon--; points(bon, BUT); return; }
      verrou = true; c.classList.add('bon'); bon++; points(bon, BUT); var al = { fini: 1 }; al[b] = '#ffe28a'; vue(al); jouer(b, 0.7); ecrit(s.notes ? 'Oui, ' + N.nom(b) + ' !' : b > a ? 'Oui, plus haut !' : 'Oui, plus bas !', 'bravo'); dernier = $('#bulle').textContent; S.dire(dernier); if (bon >= BUT) { reussi('oreille' + (i + 1)); return apres(1500, fin); } apres(1700, poser);
    }
    function fin() { feuille({ titre: 'Quelle oreille !', idee: s.notes ? 'Tu reconnais une note grâce au do joué juste avant. Presque tout le monde a besoin d’une note de repère, même les musiciens.' : i ? 'Un seul petit pas d’écart, et tu l’entends. L’oreille se muscle, un peu chaque jour.' : 'Haut, c’est aigu : ça vibre vite. Bas, c’est grave : ça vibre lentement.', loin: 'Reconnaître une note sans repère s’appelle l’oreille absolue : c’est rare, moins d’une personne sur cent. Comparer deux notes s’appelle l’oreille relative : elle s’apprend, et c’est la plus utile pour jouer ensemble.', liens: [['../jeu-melodies/', 'Les oiseaux sur le fil'], ['../jeu-solfege/', 'Écrire les notes']], suiteNom: i < 3 ? 'Plus difficile' : 'Continuer', va: i < 3 ? function () { oreille(i + 1); } : null, encore: function () { oreille(i); } }); }
    vue(); points(0, BUT); vider(); var z = $('#outils'), g = bouton('C’est parti', 'un', poser); g.id = 'partir'; z.appendChild(rang([g])); z.appendChild(rang(SERIES.map(function (q, n) { var c = bouton((n + 1) + '. ' + q.nom, n === i ? 'mis' : '', function () { oreille(n); }); c.dataset.serie = n; return c; }), 'series'));
    dit(s.notes ? texte(['Je joue un do, puis une note mystère. Laquelle ? Touche C’est parti !', 'Je joue toujours un do d’abord : c’est ta note de repère. Presque tout le monde en a besoin. Puis une note mystère : laquelle ? Touche C’est parti !']) : 'Deux oiseaux chantent. Le deuxième chante plus haut, ou plus bas ? Touche C’est parti !');
  }

  /* ---------- l'oreille du jeu, en liberté ---------- */
  function ecoute() {
    entrer('ecoute'); var m = null, sure = 0; A.k = function () { return m; };
    function vue() { var a = {}; if (m !== null) a[60 + ((Math.round(m) % 12) + 12) % 12] = D.couleur(m); peindre(D.r(-600, -600, 1560, 1440, 0, '#d9f0f7') + '<svg x="4" y="64" width="352" height="122" viewBox="0 0 352 122">' + D.piano({ de: 60, a: 72, allume: a }).replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</svg>' + D.x(180, 42, 20, m === null ? 'Quelle note fais-tu ?' : N.nom(m) + (N.ou(m) ? ' : ' + N.ou(m) : ''))); }
    function repos(t) { O.fermer(); $('#jauge').hidden = true; m = null; vue(); var z = vider(), b = bouton('Écouter avec le micro', 'un micro', ouvre), v = bouton('Vérifier mon piano', 'cloche', function () { recette(PIANO); }); b.id = 'micro'; v.id = 'verifie'; z.appendChild(rang([b, v])); var p = document.createElement('p'); p.className = 'secret'; p.textContent = insec('Le micro écoute, c’est tout : rien n’est enregistré, rien n’est envoyé.'); z.appendChild(p); if (t) dit(t); }
    function lire(e, n, h) { $('#aiguille').innerHTML = D.jauge({ ecart: e, tol: 15, seule: true }); $('#lu b').textContent = n; $('#lu span').textContent = insec(h); }
    function ouvre() {
      S.taire(); S.silence(); var ici = tour, z = vider(); z.appendChild(rang([bouton('J’attends le micro…', '', function () { })])); z.querySelector('button').disabled = true;
      O.ouvrir(function (r, t) { if (r.etat === 'perdu') return repos(); if (r.etat === 'note') { sure = t; if (m === null || Math.round(r.m) !== Math.round(m)) { m = r.m; vue(); } m = r.m; lire((r.m - Math.round(r.m)) * 100, N.nom(r.m), N.ecrire(r.f, 0) + ' Hz'); ecrit('J’entends un ' + N.nom(r.m) + ' : ça vibre ' + N.ecrire(r.f, 0) + ' fois par seconde.', 'bravo'); } else if (r.etat !== 'cherche' && t - sure > 1800) { sure = t; m = null; vue(); lire(null, '…', r.etat === 'flou' ? 'pas une note claire' : 'J’écoute'); ecrit(r.etat === 'flou' ? 'Je n’entends pas une note claire. Tiens une seule note, sans bruit autour.' : 'Chante, siffle ou joue une note, et tiens-la.', 'ecoute'); } }).then(function () {
        if (ici !== tour) return O.fermer(); $('#jauge').hidden = false; lire(null, '…', 'J’écoute'); ecrit('Chante, siffle ou joue une note, et tiens-la.', 'ecoute'); var f = bouton('Fermer le micro', '', function () { repos('Micro fermé.'); }); f.id = 'fermermicro'; vider().appendChild(rang([f]));
      }).catch(function () { if (ici === tour) repos('Le micro n’est pas ouvert. Tu peux quand même vérifier ton piano, à l’oreille.'); });
    }
    A.retour = function () { repos(); }; repos(texte(['Joue ou chante une note : mon oreille te dit laquelle. Le micro ne garde rien.', 'Mon oreille cherche la hauteur de ta note : combien de fois ça vibre en une seconde. Ce n’est pas facile, alors tiens une seule note, sans bruit autour. Le micro ne garde rien.']));
  }

  /* ---------- quatre petites histoires ---------- */
  function histoires(i) {
    entrer('histoires'); var H = N.HISTOIRES, vus = A.vus = {}; A.n = 4; A.k = function () { return Object.keys(vus).length; };
    (function montrer(i) {
      var h = H[i], verrou = false; A.i = i; $('#titre').textContent = insec(h.titre); peindre(D.histoire(h.id)); points(i, 4); clavier($('#scene'), function (m) { if (h.id === 'ut') jouer(m); }); var z = vider(), s = bouton('Et alors ?', 'un', question); s.id = 'alors'; z.appendChild(rang([s, h.id === 'ut' ? bouton('Écouter les six notes', 'cloche', function () { S.suite([60, 62, 64, 65, 67, 69].map(function (m, n) { return [corde(N.hz(m)), n * 0.34]; }), 0.6); }) : null, h.lien ? lien(h.lien) : null])); dit(texte(h.dit));
      function question() { var o = reponses(h.choix, false, function (n, b) { if (verrou) return; if (n) { b.classList.add('faux'); b.disabled = true; return dit(h.non, 'ecoute'); } verrou = true; b.classList.add('bon'); vus[h.id] = 1; bravo(); apres(900, function () { if (i < 3) return montrer(i + 1); points(4, 4); reussi('histoires'); feuille({ titre: 'Tu connais leurs secrets !', idee: 'Les noms des notes et le la à 440 sont des idées de gens. Les vibrations, elles, sont dans la nature.', loin: H[0].dit[1], liens: [['../jeu-son/#diapason', 'Le la a voyagé'], ['../jeu-musee/', 'D’autres vieilles choses']], suiteNom: 'Accueil', va: accueil }); }); }); dit(h.q + auChoix(o), 'ecoute'); }
    })(i || 0);
    function lien(l) { var a = document.createElement('a'); a.className = 'c-bouton second gros'; a.href = l[0]; a.textContent = l[1]; return a; }
  }

  /* ---------- les gestes, les départs ---------- */
  var zone = $('#scene'); zone.addEventListener('pointerdown', function (ev) { if (A && A.presser) { ev.preventDefault(); A.presser(ev); } });
  window.addEventListener('pointermove', function (ev) { if (prise && A && A.tirer) A.tirer(ev); }); window.addEventListener('pointerup', function () { var p = prise; prise = null; if (p && A && A.lacher) A.lacher(p); }); window.addEventListener('pointercancel', function () { prise = null; });
  window.addEventListener('resize', function () { if (A && A.taille) A.taille(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden && O.ouvert) { O.fermer(); if (A && A.retour) A.retour(); } });
  function ouvrir(id) { var x = RC.filter(function (q) { return q.id === id; })[0]; if (x) return recette(x); ({ carte: echelle, melange: melange, oreille: function () { oreille(); }, ecoute: ecoute, piano: function () { recette(PIANO); }, histoires: function () { histoires(); } }[id] || accueil)(); }
  function connue(i) { return RC.some(function (q) { return q.id === i; }) || ['carte', 'melange', 'oreille', 'ecoute', 'piano', 'histoires'].indexOf(i) >= 0; }
  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (connue(i) && (!A || A.id !== i)) ouvrir(i); });
  window.LaNote = { ouvrir: ouvrir, accueil: accueil, serie: oreille, PIANO: PIANO, faits: function () { return Object.keys(memo.faits); }, carnet: function () { return carnet; }, activite: function () { return A; }, S: S, O: O };
  if (connue(location.hash.slice(1))) ouvrir(location.hash.slice(1)); else accueil();
})();
