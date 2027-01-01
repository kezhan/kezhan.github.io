/* Le carnet de musique : les écrans. La théorie et les textes sont dans musique.js, les dessins dans dessins.js, les sons et le micro dans son.js.
 * Gardé sur l'appareil :
 *   carnet-musique          { faits } : ce qui s'est mérité, et rien d'autre (joueurs.js en fait des points ; voir merites dans musique.js)
 *   carnet-musique-journal  les réglages et la semaine : instrument, clé, notes, morceau, point, tempo, jours, question, accord du micro. Aucun son.
 * Ce que dit Tempo est toujours écrit dans sa bulle : la bulle et la voix sont le même texte. */
(function () {
  'use strict';
  var M = window.Musique, D = window.Dessins, S = window.Son, JR = window.Joueurs, CLE = 'carnet-musique', JOURNAL = 'carnet-musique-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, F = $('#feuille'), esc = function (t) { return String(t == null ? '' : t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }

  // une question choisie devient le texte de l'enfant : elle s'écrit dans sa langue
  function saLangue(t) { return window.Langues && Langues.active ? Langues.t(t) : t; }

  /* ---------- la mémoire ---------- */
  var memo = { faits: objet(lire(CLE).faits) }, J = (function (l) {
    var i = M.INSTRUMENTS.filter(function (x) { return x.id === l.instrument; })[0], n = Array.isArray(l.notes) ? l.notes.map(String).filter(function (x, k, t) { return M.note(x) && t.indexOf(x) === k; }).slice(0, 8) : [];
    return { muet: !!l.muet, instrument: i ? i.id : '', cle: M.CLES[l.cle] ? l.cle : i ? i.cle : 'sol', notes: n.length > 1 ? n : (i || M.INSTRUMENTS[0]).notes.split(' '), morceau: typeof l.morceau === 'string' ? l.morceau.slice(0, 60) : '', point: M.POINTS.some(function (p) { return p.id === l.point; }) ? l.point : 'lent',
      but: M.borne(+l.but || 80), tempo: +l.tempo ? M.borne(l.tempo) : 0, bpm: M.borne(+l.bpm || 80), temps: [2, 3, 4].indexOf(l.temps) >= 0 ? l.temps : 4, lecture: [0, 1, 2].indexOf(l.lecture) >= 0 ? l.lecture : null, endroit: M.ENDROITS.some(function (x) { return x[0] === l.endroit; }) ? l.endroit : '',
      jours: objet(l.jours), sues: objet(l.sues), revoir: Array.isArray(l.revoir) ? l.revoir.map(String).filter(M.note).slice(0, 8) : [], question: typeof l.question === 'string' ? l.question.slice(0, 200) : '', seances: Math.max(0, Math.round(+l.seances) || 0), valide: typeof l.valide === 'string' ? l.valide : '', micro: !!l.micro };
  })(lire(JOURNAL));
  function garder() { var l = Object.keys(J.jours).sort(); while (l.length > 120) delete J.jours[l.shift()]; try { localStorage.setItem(JOURNAL, JSON.stringify(J)); } catch (e) { /* on joue sans mémoire */ } }
  function meriter() { var f = M.merites(J.seances, Object.keys(J.sues).filter(function (k) { return objet(J.sues[k]).n >= 3; }).length), neuf = false; Object.keys(f).forEach(function (k) { if (!memo.faits[k]) { memo.faits[k] = 1; neuf = true; } }); if (neuf) try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }
  S.muet = J.muet; document.body.insertAdjacentHTML('afterbegin', D.defs()); $('#chambre').innerHTML = D.chambre();
  function niveau() { return JR && JR.difficulte && JR.difficulte() || 7; } function petit() { return niveau() < 6; } function lecture() { return J.lecture === null ? (niveau() < 6 ? 0 : niveau() < 9 ? 1 : 2) : J.lecture; }
  function moi() { return M.instrument(J.instrument); } function point() { return M.POINTS.filter(function (p) { return p.id === J.point; })[0]; } function auj() { return M.jour(); }
  function h(n) { return Math.floor(Math.random() * n); } function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var k = h(i + 1), x = l[i]; l[i] = l[k]; l[k] = x; } return l; }

  /* ---------- une page : Tempo parle, la feuille montre ---------- */
  var ecran = '', dernier = '', tour = 0, retourVers = null, menage = null, Q = null, seance = null, metro = S.metronome(battre), prises = [];
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function dit(t, humeur, fin) { dernier = t; $('#bulle').textContent = insec(t); if (humeur) visage(humeur); S.dire(t, fin); }
  function visage(x) { if (visage.x === x) return; visage.x = x; $('#ami').innerHTML = D.tempo(x); }
  function quitter() { tour++; metro.arreter(); battre.aussi = null; S.silence(); S.fermerMicro(); if (menage) { var f = menage; menage = null; f(); } }
  // o : dit (ce que dit Tempo), humeur, retour (où mène le bouton du haut)
  function page(nom, html, o) {
    quitter(); ecran = nom; Q = null; F.innerHTML = (seance && seance.actif ? fil() : '') + insec(html); document.body.className = 'cahier e-' + nom; window.scrollTo(0, 0); retourVers = o.retour || accueil; $('#maison').hidden = nom === 'accueil' || !J.instrument; $('#retour').hidden = !$('#maison').hidden;
    $('#maison span').textContent = retourVers === accueil ? 'Le carnet' : 'Retour'; F.focus({ preventScroll: true }); visage(o.humeur || 'content'); dit(o.dit); return tour;
  }
  function clic(s, f) { F.querySelectorAll(s).forEach(function (b) { b.addEventListener('click', function () { f(b); }); }); }
  function vers(s, f) { var b = $(s); if (b) b.onclick = f; }
  function apres(ms, f) { var moi = tour; setTimeout(function () { if (moi === tour) f(); }, VITE ? Math.min(ms, 30) : ms); }
  function gros(id, texte, cl) { return '<button type="button" class="c-bouton gros ' + (cl || 'second') + '" id="' + id + '">' + texte + '</button>'; }
  function voir(s) { var b = $(s); if (b) b.scrollIntoView({ block: 'nearest', behavior: VITE || CALME ? 'auto' : 'smooth' }); }
  $('#maison').onclick = function () { if (seance && retourVers === accueil) seance.actif = false; retourVers(); };
  $('#redire').onclick = function () { S.dire(dernier); };
  function sonBouton() { $('#son').setAttribute('aria-pressed', J.muet); $('#son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } sonBouton();
  $('#son').onclick = function () { J.muet = S.muet = !J.muet; if (J.muet) { S.taire(); S.silence(); } else S.ouvrir(); garder(); sonBouton(); };

  /* ---------- le métronome à l'écran : la tige de Tempo, la main du chef, les temps ---------- */
  // l'image de la vitesse se dit quand elle change, métronome arrêté : en marche, on l'entend battre
  function direAllure(avant, bpm) { var m = M.allure(bpm); if (m !== M.allure(avant) && !metro.marche()) dit(m.charAt(0).toUpperCase() + m.slice(1) + '.'); }
  function battre(k) { F.querySelectorAll('.temps, .coup').forEach(function (x) { x.classList.toggle('bat', +(x.dataset.k || x.dataset.i) === k % J.temps); }); if (battre.aussi) battre.aussi(k); }
  (function image() {
    requestAnimationFrame(image); var t = $('#ami .tige'), m; if (!t) return; if (metro.marche()) { if (!CALME) t.setAttribute('transform', 'rotate(' + 27 * Math.cos(Math.PI * metro.temps()) + ' 0 -118)'); m = $('#main'); if (m) { var q = CALME ? D.main(J.temps, Math.floor(metro.temps())) : D.main(J.temps, metro.temps()); m.setAttribute('transform', 'translate(' + q.join(' ') + ')'); } }
    else if (!CALME) t.setAttribute('transform', 'rotate(' + 5 * Math.sin(performance.now() / 900) + ' 0 -118)');
  })();

  /* ---------- l'accueil ---------- */
  function tuile(id, signe, titre, sous) { return '<button type="button" class="tuile" data-va="' + id + '">' + D.signe(signe) + '<span><b>' + titre + '</b><small>' + sous + '</small></span></button>'; }
  function semaine() { var l = M.semaine(), a = l.indexOf(auj()); return { faits: l.map(function (d) { return !!J.jours[d]; }), n: l.filter(function (d) { return J.jours[d]; }).length, a: a }; }
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'arts');      // the common style: letters, sizes and paper follow the age
  function accueil() {
    if (!J.instrument) { choisirInstrument(true); return; }
    var w = semaine(), fait = w.faits[w.a], enCours = seance && !seance.fini;
    page('accueil', '<button type="button" id="cinq"><span class="ins">' + D.instrument(J.instrument) + '</span><span><b>' + (enCours ? 'Je reprends' : 'Mes cinq minutes') + '</b><small>' + (enCours ? 'Il reste ' + (seance.l.length - seance.k) + (seance.l.length - seance.k > 1 ? ' étapes' : ' étape') : fait ? 'Déjà fait aujourd’hui. Encore, pour le plaisir ?' : 'Tempo t’accompagne, pas à pas') + '</small></span><i>' + D.signe('soleil') + '</i></button>'
      + '<div class="duo"><button type="button" class="carte" data-va="prof"><b>Ma semaine</b>' + D.semaine(w.faits, w.a) + '</button><button type="button" class="carte" data-va="point"><b>Mon point de la semaine</b><span class="lepoint">' + D.signe(J.point) + '<span>' + point().nom + '</span></span></button></div>'
      + '<div class="tuiles">' + tuile('mesure', 'metronome', 'Battre la mesure', 'Le métronome et le geste du chef') + tuile('accorder', 'diapason', 'M’accorder', 'Écouter la bonne note') + tuile('lire', 'notes', 'Mes notes', 'Lire celles de la semaine') + tuile('chanter', 'oreille', 'Écouter et chanter', 'Je joue, tu répètes') + tuile('passage', 'lent', 'L’endroit difficile', 'Lentement, puis un peu plus vite') + tuile('enregistrer', 'micro', 'M’écouter', 'Avec un grand et le micro') + tuile('question', 'question', 'Une question', 'Comme au cours') + tuile('cours', 'cours', 'Mon cours', 'Instrument, notes, morceau') + '</div>',
      { dit: (fait ? 'Bravo, c’est fait pour aujourd’hui ! ' : 'Bonjour ! Cinq minutes de musique ? ') + 'Touche le grand bouton orange.', humeur: fait ? 'bravo' : 'content' });
    vers('#cinq', function () { if (!enCours) seance = { l: ['pret', 'mesure', J.instrument === 'batterie' ? 'rythme' : 'lire', 'passage', 'plaisir'], k: 0, t: 0, debut: J.tempo }; seance.actif = true; etape(); });
    clic('[data-va]', function (b) { ouvrir(b.dataset.va); });
  }
  function ouvrir(va) { ({ mesure: mesure, accorder: accorder, lire: lireNotes, chanter: chanter, passage: passage, enregistrer: enregistrer, question: question, cours: cours, prof: prof, point: choisirPoint })[va](); }

  /* ---------- les cinq minutes ---------- */
  setInterval(function () { if (seance && seance.actif && !seance.fini && !document.hidden) { seance.t++; soleil(); } }, 1000);
  function soleil() { var s = $('.fil .soleil'); if (s) s.style.setProperty('--p', Math.min(1, seance.t / 300)); var r = $('#reste'); if (r) r.textContent = reste(); }
  function reste() { var m = Math.ceil((300 - seance.t) / 60); return seance.t >= 300 ? 'Cinq minutes, c’est fait !' : m > 1 ? 'Encore ' + m + ' minutes environ' : 'Encore une minute environ'; }
  function fil() { return '<div class="fil" role="img" aria-label="Étape ' + (seance.k + 1) + ' sur ' + seance.l.length + '">' + seance.l.map(function (x, i) { return '<i class="' + (i < seance.k ? 'fait' : i === seance.k ? 'ici' : '') + '"></i>'; }).join('') + '<b class="soleil" style="--p:' + Math.min(1, seance.t / 300) + '"></b></div>'; }
  function etape() { ({ pret: pret, mesure: function () { mesure(suivante); }, lire: function () { lireNotes(suivante); }, rythme: function () { chanter(suivante, true); }, passage: function () { passage(suivante); }, plaisir: plaisir })[seance.l[seance.k]](); }
  function suivante() { seance.k++; if (seance.k >= seance.l.length) finSeance(); else etape(); }
  function pret() {
    var corde = moi().cordes; page('pret', '<h1>Je me prépare</h1><div class="souffle" aria-hidden="true"><i></i>' + D.instrument(J.instrument) + '</div><div class="rang">' + (moi().cordes || moi().reperes ? gros('acc', 'M’accorder') : '') + gros('suite', 'Je suis prêt', 'un') + '</div>',
      { dit: 'Pose tes pieds, laisse tomber tes épaules. Souffle doucement, trois fois. ' + (corde ? 'Accorde-toi avec un grand, puis touche : je suis prêt.' : 'Puis touche : je suis prêt.'), humeur: 'ecoute' });
    vers('#acc', function () { accorder(etape); }); vers('#suite', suivante);
  }
  function plaisir() {
    var q = M.questions(niveau(), J.point)[h(6)]; page('plaisir', '<h1>Pour le plaisir</h1><p class="grande">' + q[0] + '</p><p id="reste">' + reste() + '</p><p>Joue tout ce que tu aimes. Quand tu as fini, comment c’était ?</p><div class="visages">' + HUMEURS.map(function (x) { return '<button type="button" data-h="' + x[0] + '">' + smiley(x[0]) + '<span>' + x[1] + '</span></button>'; }).join('') + '</div>',
      { dit: 'Joue ce que tu préfères, pour le plaisir. Et pense à ma question. ' + q[0] + ' Quand tu as fini, touche un visage : comment c’était ?', humeur: 'chante' }); clic('[data-h]', function (b) { seance.h = b.dataset.h; suivante(); });
  }
  var HUMEURS = [['bien', 'Bien !'], ['moyen', 'Moyen'], ['dur', 'Difficile']];
  function smiley(x) { return '<svg viewBox="0 0 60 60" aria-hidden="true"><circle cx="30" cy="30" r="25" fill="' + { bien: '#f0b440', moyen: '#8cc0b6', dur: '#c6a5d8' }[x] + '" stroke="#2d2433" stroke-width="3"/><circle cx="21" cy="25" r="3.500" fill="#2d2433"/><circle cx="39" cy="25" r="3.500" fill="#2d2433"/><path d="' + { bien: 'M18 36Q30 49 42 36', moyen: 'M20 40H40', dur: 'M19 43Q30 32 41 43' }[x] + '" fill="none" stroke="#2d2433" stroke-width="4" stroke-linecap="round"/></svg>'; }
  function finSeance() {
    var s = seance, vraie = s.t >= M.SEANCE_MIN; s.fini = true; s.actif = false; J.jours[auj()] = { h: s.h || 'bien', t: s.t }; if (vraie && J.valide !== auj()) { J.valide = auj(); J.seances++; } garder(); var w = semaine(), t = s.h === 'dur' ? 'C’était difficile, et tu l’as fait quand même.' : 'Bien travaillé !';
    page('fin', '<h1>À demain !</h1><div class="carte large">' + D.semaine(w.faits, w.a) + '<p>' + (w.n > 1 ? w.n + ' jours de musique cette semaine' : 'Premier jour de musique cette semaine') + '</p></div><p class="grande">' + (J.tempo && s.debut && J.tempo > s.debut ? 'L’endroit difficile : de ' + s.debut + ' à ' + J.tempo + ' battements par minute.' : 'Un petit pas chaque jour.') + '</p><div class="rang">' + gros('prof', 'Ma question pour le cours') + gros('suite', 'J’ai fini', 'un') + '</div>',
      { dit: t + ' Tu poses une note de plus sur ta semaine. As-tu une question pour ton professeur ? Sinon, touche : j’ai fini.', humeur: 'bravo' }); S.fete(); meriter(); vers('#prof', prof); vers('#suite', accueil);
  }

  /* ---------- battre la mesure ---------- */
  function mesure(suite) {
    var dite = J.bpm; function regle() { $('#bpm').textContent = J.bpm; $('#curseur').value = J.bpm; $('#allure').textContent = insec(M.allure(J.bpm)); metro.regler(J.bpm); garder(); direAllure(dite, J.bpm); dite = J.bpm; }
    function marche() { $('#va').textContent = metro.marche() ? 'Arrêter' : 'Commencer'; $('#va').classList.toggle('un', !metro.marche()); $('#va').classList.toggle('second', metro.marche()); }
    page('mesure', '<h1>Battre la mesure</h1><div class="chef"><div id="dessin">' + D.geste(J.temps) + '</div><div class="reglages"><div class="choix3" role="group" aria-label="Combien de temps">' + [2, 3, 4].map(function (n) { return '<button type="button" data-t="' + n + '" aria-pressed="' + (n === J.temps) + '">' + n + ' temps</button>'; }).join('') + '</div>'
      + '<div class="vitesse"><button type="button" id="moins" aria-label="Moins vite">−</button><span><b id="bpm"></b><small id="allure"></small></span><button type="button" id="plus" aria-label="Plus vite">+</button></div><input type="range" id="curseur" min="' + M.BPM_MIN + '" max="' + M.BPM_MAX + '" aria-label="Vitesse, en battements par minute">'
      + '<div class="rang">' + gros('va', 'Commencer', 'un') + gros('tape', 'Je tape la vitesse') + '</div></div></div>' + (suite ? '<div class="rang fin">' + gros('suite', 'Continuer') + '</div>' : '<p class="lien"><a class="c-bouton second gros" href="../jeu-rythmes/">Jouer avec les rythmes : le carnaval</a></p>'),
      { dit: 'Touche Commencer, lève la main droite et suis l’étoile. ' + M.GESTES_DITS[J.temps] + (suite ? ' Quand ta main sait le faire, touche Continuer.' : ''), humeur: 'chante' });
    metro.regler(J.bpm); regle(); marche();
    clic('[data-t]', function (b) { J.temps = +b.dataset.t; garder(); F.querySelectorAll('[data-t]').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); $('#dessin').innerHTML = D.geste(J.temps); if (metro.marche()) metro.partir(J.bpm, J.temps); dit((J.temps === 3 ? 'Trois' : J.temps === 2 ? 'Deux' : 'Quatre') + ' temps. ' + M.GESTES_DITS[J.temps]); });
    vers('#moins', function () { J.bpm = M.borne(J.bpm - 4); regle(); }); vers('#plus', function () { J.bpm = M.borne(J.bpm + 4); regle(); }); $('#curseur').oninput = function () { J.bpm = M.borne(+this.value); regle(); };
    vers('#va', function () { if (metro.marche()) metro.arreter(); else { S.taire(); metro.partir(J.bpm, J.temps); } marche(); });
    var t = []; $('#tape').addEventListener('pointerdown', function (e) { var n = performance.now(); if (metro.marche()) { metro.arreter(); marche(); } S.taire(); S.peau(0, 0.6); if (t.length && n - t[t.length - 1] > 2200) t = []; t.push(n); var b = M.tapes(t); if (b) { J.bpm = b; regle(); } $('#tape').textContent = b ? 'Encore, ou Commencer' : 'Encore ' + Math.max(1, 4 - t.length) + ' fois'; e.preventDefault(); });
    $('#tape').addEventListener('click', function (e) { if (e.detail === 0) this.dispatchEvent(new Event('pointerdown')); }); vers('#suite', suite);
  }

  /* ---------- s'accorder ---------- */
  function nomCorde(m, i, l) { var n = { 0: 'do', 2: 'ré', 4: 'mi', 5: 'fa', 7: 'sol', 9: 'la', 11: 'si' }[m % 12], double = l.filter(function (x) { return x % 12 === m % 12; }).length > 1; return n + (double ? m === Math.min.apply(null, l.filter(function (x) { return x % 12 === m % 12; })) ? ' grave' : ' aigu' : ''); }
  function accorder(suite) {
    var X = moi(), L = X.cordes ? X.cordes.map(function (m, i) { return { nom: nomCorde(m, i, X.cordes), midi: m }; }) : X.reperes || [{ nom: 'la', midi: 69 }], k = -1, doux = X.son === 'pince' && X.cordes ? 'pince' : 'vent', texte;
    texte = X.cordes ? 'Touche une corde pour entendre sa note. Écoute, chante-la, puis joue la tienne : est-ce pareil ? Pour tourner les chevilles, demande à un grand.' : X.id === 'piano' ? 'Un piano, c’est un accordeur qui l’accorde. Touche le la, puis joue le tien, au milieu du clavier : est-ce pareil ?' : X.id === 'batterie' ? 'Au tambour, on écoute surtout les autres. Touche le la : c’est la note qui sert à accorder tout le monde.' : X.id === 'voix' ? 'Touche le la, écoute bien, puis chante-le tout doucement.' : 'Touche la note, écoute, puis joue la tienne : est-ce pareil ?';
    page('accorder', '<h1>Je m’accorde</h1><div class="cordes ' + (X.cordes ? 'vraies' : '') + '">' + L.map(function (c, i) { return '<button type="button" data-c="' + i + '" style="--e:' + (X.cordes ? 9 - i * 1.1 : 6) + 'px"><i></i><b>' + c.nom + '</b></button>'; }).join('') + '</div><div id="oreille" hidden><div class="cadran"><i class="zone"></i><i class="aiguille"></i></div><p id="verdict"></p></div><div class="rang">' + gros('mic', 'Écoute-moi avec le micro') + (suite ? gros('suite', 'J’ai fini', 'un') : '') + '</div>', { dit: texte, humeur: 'ecoute', retour: suite || accueil });
    function choisir(i) { k = i; F.querySelectorAll('[data-c]').forEach(function (b) { b.setAttribute('aria-pressed', +b.dataset.c === i); }); }
    clic('[data-c]', function (b) { choisir(+b.dataset.c); S.taire(); S.silence(); S.note(L[k].midi, 0, 2.6, doux, 1.3); b.classList.remove('vibre'); void b.offsetWidth; b.classList.add('vibre'); sourd = performance.now() + 2900; }); vers('#suite', suite);
    var sourd = 0, stable = '', depuis = 0, parole = 0, ouvert = false;
    function fermer() { S.fermerMicro(); ouvert = false; $('#oreille').hidden = true; $('#mic').textContent = 'Écoute-moi avec le micro'; }
    vers('#mic', function () {
      if (ouvert) { fermer(); return; }
      avecMicro(function () { accorder(suite); }, function () {
        if (k < 0) choisir(0); var ici = tour; S.taire(); S.accorder(entendu).then(function () { if (ici !== tour) { S.fermerMicro(); return; } ouvert = true; $('#oreille').hidden = false; $('#mic').textContent = 'Fermer le micro'; $('#verdict').textContent = insec('Joue : ' + L[k].nom); dit('Je t’écoute. Joue ta note : ' + L[k].nom + '.', 'ecoute'); voir('#oreille'); }, function () { if (ici === tour) sansMicro(); });
      });
    });
    function entendu(f) {
      var n = performance.now(); if (!ouvert || n < sourd || k < 0) return; if (!f) { if (n - depuis > 900) { stable = ''; $('.cadran').className = 'cadran'; } return; }
      var c = M.ecartCents(f, L[k].midi), v = M.verdict(c, petit() ? 15 : 8), a = $('.aiguille'); a.style.left = 50 + Math.max(-46, Math.min(46, c * 0.9)) + '%'; $('.cadran').className = 'cadran vu ' + v; if (v !== stable) { stable = v; depuis = n; return; }
      var mot = { juste: 'Juste !', bas: 'Trop bas : monte un peu', haut: 'Trop haut : descends un peu', loin: 'C’est une autre note' }[v]; $('#verdict').textContent = insec(mot);
      if (n - depuis > (v === 'juste' ? 700 : 2200) && n - parole > 4500) { parole = n; if (v === 'juste') { S.oui(); sourd = n + 900; } dit(v === 'juste' ? 'C’est juste ! À la suivante ?' : mot + '.', v === 'juste' ? 'bravo' : 'ecoute'); }
    }
  }

  /* ---------- le micro : un grand dit oui, l'enfant touche, et rien ne sort de la page ---------- */
  function avecMicro(retour, faire) {
    if (!S.microPossible()) { sansMicro(); return; } if (J.micro) { faire(); return; }
    var a = 13 + h(6), b = 6 + h(4); page('accord', '<h1>Demande à un grand</h1><div class="parent"><p>Le micro sert à dire si la note est juste, et à se réécouter.</p><ul><li>Il s’ouvre seulement quand l’enfant touche le bouton, et se ferme quand il quitte l’écran.</li><li>Le son reste dans cette page. Il n’est ni envoyé, ni gardé : il disparaît quand on part.</li><li>Vous pouvez retirer cet accord dans « Mon cours ».</li></ul><label for="calcul">Pour un adulte : combien font ' + a + ' × ' + b + ' ?</label><div class="rang"><input id="calcul" inputmode="numeric" autocomplete="off" maxlength="4">' + gros('oui', 'J’accepte le micro', 'un') + '</div><p id="aide"></p></div><div class="rang">' + gros('non', 'Sans micro') + '</div>', { dit: 'Pour le micro, il faut l’accord d’un grand. Va le chercher, il lira cette page. Ou touche : sans micro.', humeur: 'pense', retour: retour });
    vers('#oui', function () { if (+$('#calcul').value === a * b) { J.micro = true; garder(); retour(); dit('Merci ! Maintenant, touche le bouton du micro.', 'content'); } else { $('#calcul').value = ''; $('#aide').textContent = 'Ce n’est pas le bon résultat.'; dit('Ce n’est pas le bon résultat. Demande à un grand.', 'pense'); } }); vers('#non', retour);
  }
  function sansMicro() { dit('Pas de micro ici, et ce n’est pas grave. Joue, et écoute-toi avec tes oreilles. Ou joue pour quelqu’un.', 'pense'); }

  /* ---------- lire les notes de la semaine ---------- */
  function sonNote(id, d) { S.note(M.note(id).midi + moi().ecart, 0, d || 0.9, moi().son); }
  function lireNotes(suite) {
    var L = J.notes.map(M.note), mode = lecture(), n = mode ? 5 : 3, k = 0, bonnes = 0, rates = [], file = melange(J.revoir.filter(function (x) { return J.notes.indexOf(x) >= 0; })).slice(0, 2); melange(J.notes).forEach(function (x) { if (file.indexOf(x) < 0) file.push(x); }); while (file.length < n) file = file.concat(melange(J.notes)); file = file.slice(0, n); for (var i = 1; i < n; i++) if (file[i] === file[i - 1] && i + 1 < n) { var y = file[i]; file[i] = file[i + 1]; file[i + 1] = y; }
    function points() { return '<div class="points">' + file.map(function (x, i) { return '<i class="' + (i < k ? 'la' : '') + '"></i>'; }).join('') + '</div>'; }
    function question1() {
      if (k >= n) { fin(); return; } var x = M.note(file[k]), autres = L.filter(function (y) { return y.nom !== x.nom; }), choix, fautes = 0, fini = false;
      if (!mode) { choix = melange([x].concat(melange(autres).slice(0, 1))); page('lire', '<h1>Mes notes</h1>' + points() + '<div class="portees">' + choix.map(function (y, i) { return '<button type="button" data-k="' + i + '" aria-label="Portée ' + (i + 1) + '">' + D.portee({ cle: J.cle, notes: [{ id: y.id }], L: 190, g: 17, haut: 2.6, bas: 2.6 }) + '</button>'; }).join('') + '</div><p id="aide" role="status"></p><div class="rang">' + gros('suite', 'Continuer', 'un') + '</div>', { dit: 'Où est le ' + x.nom + ' ? Touche la bonne portée.', humeur: 'content' }); }
      else {
        var noms = autres.map(function (y) { return y.nom; }); if (x.alt) noms.unshift(x.court); [x.n - 1, x.n + 1, x.n + 2, x.n - 2, x.n + 3, x.n - 3].forEach(function (z) { noms.push(M.NOMS[z % 7]); }); noms = noms.filter(function (y, i) { return y !== x.nom && noms.indexOf(y) === i; }); choix = [x.nom].concat(noms.slice(0, mode === 1 ? 3 : 6)); choix = mode === 1 ? melange(choix) : choix.sort(function (a, b) { return M.NOMS.indexOf(a.split(' ')[0]) - M.NOMS.indexOf(b.split(' ')[0]) || a.length - b.length; }); choix = choix.map(function (y) { return { nom: y }; });
        page('lire', '<h1>Mes notes</h1>' + points() + '<div class="seule">' + D.portee({ cle: J.cle, notes: [{ id: x.id }], L: 300, g: 22, haut: 2.8, bas: 2.8 }) + '</div><div class="noms n' + choix.length + '">' + choix.map(function (y, i) { return '<button type="button" data-k="' + i + '">' + y.nom + '</button>'; }).join('') + '</div><p id="aide" role="status"></p><div class="rang">' + gros('suite', 'Continuer', 'un') + '</div>', { dit: k ? 'Et celle-ci ?' : 'Comment s’appelle cette note ? Dis son nom tout haut, puis touche-le.', humeur: 'content' });
      }
      $('#suite').hidden = true; Q = { b: choix.map(function (y) { return y.nom; }).indexOf(x.nom), n: choix.length, id: x.id };
      clic('[data-k]', function (b) {
        if (fini || b.classList.contains('non')) return; if (+b.dataset.k === Q.b) { fini = true; b.classList.add('oui'); if (!fautes) { bonnes++; su(x.id); } else { rates.push(x.id); } sonNote(x.id); if (JR && JR.resultat && JR.actif() && !(objet(J.sues[x.id]).v === auj())) { JR.resultat(!fautes); } marquerVu(x.id); k++; $('#suite').hidden = false; $('#suite').onclick = question1; voir('#suite'); apres(900, function () { dire1('Oui, c’est ' + x.nom + '. ' + (J.instrument === 'batterie' ? 'Chante-le' : J.instrument === 'voix' ? 'Chante-le' : 'Joue-le sur ton instrument') + ', puis touche Continuer.', 'bravo'); }); }
        else { fautes++; b.classList.add('non'); S.presque(); if (J.revoir.indexOf(x.id) < 0) { J.revoir.push(x.id); garder(); } apres(400, function () { dire1((mode ? 'Pas tout à fait. ' : 'Celle-ci, c’est un autre nom. ') + (mode ? M.chemin(x, J.cle) : 'Le ' + x.nom + ' est ' + M.lieu(M.place(x.n, J.cle)) + '.'), 'pense'); }); }
      });
    }
    function dire1(t, m) { var a = $('#aide'); if (a) a.textContent = insec(t); dit(t, m); voir('#suite'); }
    function marquerVu(id) { var s = J.sues[id] = objet(J.sues[id]); s.n = +s.n || 0; s.v = auj(); garder(); }
    function su(id) { var s = J.sues[id] = objet(J.sues[id]); s.n = +s.n || 0; if (s.j !== auj()) { s.j = auj(); s.n++; } J.revoir = J.revoir.filter(function (x) { return x !== id; }); garder(); }
    function fin() {
      page('lufin', '<h1>' + bonnes + ' sur ' + n + ' du premier coup</h1><div class="seule">' + D.portee({ cle: J.cle, L: 420, g: 17, haut: 2.8, bas: 4, t: 17, notes: J.notes.map(function (x) { return { id: x, sous: M.note(x).court + ({ '#': '♯', b: '♭' }[M.note(x).alt] || ''), cl: rates.indexOf(x) >= 0 ? 'revoir' : '' }; }) }) + '</div><div class="rang">' + (suite ? gros('suite', 'Continuer', 'un') : gros('encore', 'Encore', 'un') + '<a class="c-bouton second gros" href="../jeu-solfege/">Aller plus loin : les oiseaux sur le fil</a>') + '</div>',
        { dit: (rates.length ? 'La note en orange est à revoir : elle reviendra demain. ' : bonnes === n ? 'Tu connais bien tes notes ! ' : 'C’est bien. ') + 'Joue-les une fois toutes, dans l’ordre. Puis touche ' + (suite ? 'Continuer.' : 'Encore.'), humeur: bonnes === n ? 'bravo' : 'content' }); meriter(); vers('#suite', suite); vers('#encore', function () { lireNotes(); });
    }
    question1();
  }

  /* ---------- écouter et répéter, avec la voix ou avec les mains ---------- */
  function chanter(suite, mains) {
    var k = 0, total = 3; if (mains === undefined) mains = J.instrument === 'batterie';
    function une() {
      var P = mains ? M.rythme(null, !petit()) : M.phrase(J.notes, petit() ? 3 : niveau() < 9 ? 4 : 5), pas = petit() ? 0.75 : 0.62, bas = Math.min.apply(null, P), haut = Math.max.apply(null, P), pret = false;
      page('chanter', '<h1>' + (mains ? 'Écouter et frapper' : 'Écouter et chanter') + '</h1><div class="choix3" role="group" aria-label="Avec la voix ou les mains"><button type="button" data-m="" aria-pressed="' + !mains + '">Ma voix</button><button type="button" data-m="1" aria-pressed="' + !!mains + '">Mes mains</button></div><div class="echo" id="echo">' + (mains ? D.rythme(P) : P.map(function (m) { return '<i class="son1" style="--y:' + (haut === bas ? 0.5 : (m - bas) / (haut - bas)) + '"></i>'; }).join('')) + '</div><div class="rang" id="bas">' + gros('joue', 'Écouter', 'un') + '</div>',
        { dit: k ? 'Une autre. Touche Écouter.' : mains ? 'Je frappe, puis tu frappes pareil. Touche Écouter.' : 'Je joue une petite musique, puis tu la chantes. Touche Écouter.', humeur: 'chante' }); Q = { P: P, mains: !!mains };
      clic('[data-m]', function (b) { mains = !!b.dataset.m; k = 0; une(); }); vers('#joue', jouer);
      function allumer(quand, i) { apres(quand * 1000, function () { F.querySelectorAll('.son1, .coup').forEach(function (x, j) { x.classList.toggle('bat', j === i); }); }); }
      function jouer() {
        S.taire(); S.ouvrir(); $('#joue').disabled = true; P.forEach(function (x, i) { if (mains) { if (x) S.peau(i * pas, 0.8); if (x === 2) S.peau((i + 0.5) * pas, 0.6); } else S.note(x, i * pas, pas * 0.9, 'vent', 1.2); allumer(i * pas, i); });
        apres(P.length * pas * 1000 + 250, function () { S.dire(mains ? 'À toi, frappe !' : 'À toi, chante !', function () { if (!$('#echo')) return; P.forEach(function (x, i) { allumer(i * pas, i); }); apres(P.length * pas * 1000 + 300, juger); }); $('#bulle').textContent = insec(mains ? 'À toi, frappe !' : 'À toi, chante !'); visage('ecoute'); });
      }
      function juger() {
        if (pret) return; pret = true; F.querySelectorAll('.bat').forEach(function (x) { x.classList.remove('bat'); }); $('#bas').innerHTML = gros('encore', 'Réécouter la musique') + gros('pareil', 'C’était pareil', 'un') + gros('presque', 'Presque'); voir('#bas'); dit('C’était pareil, ou presque ? Tu es seul juge. Tu peux aussi réécouter.', 'content');
        vers('#encore', function () { pret = false; $('#bas').innerHTML = gros('joue', 'Écouter', 'un'); vers('#joue', jouer); jouer(); }); vers('#pareil', function () { passer(); }); vers('#presque', function () { passer(); });
      }
    }
    function passer() { k++; if (k < total) une(); else fin(); }
    function fin() {
      page('chantefin', '<h1>Belles oreilles !</h1><div class="liens">' + [['jeu-melodies', 'chanson', 'La boîte à mélodies'], ['jeu-rythmes', 'rythme', 'Le carnaval des rythmes'], ['jeu-orchestre', 'oreille', 'L’orchestre des lutins'], ['partitions', 'notes', 'Des chansons à jouer au piano']].map(function (x) { return '<a class="tuile" href="../' + x[0] + '/">' + D.signe(x[1]) + '<span><b>' + x[2] + '</b></span></a>'; }).join('') + '</div><div class="rang">' + (suite ? gros('suite', 'Continuer', 'un') : gros('encore', 'Encore', 'un')) + '</div>',
        { dit: (petit() ? 'Tu écoutes très bien. ' : 'Écouter d’abord, jouer ensuite : c’est le secret. ') + 'Touche ' + (suite ? 'Continuer.' : 'Encore, ou choisis un autre jeu.'), humeur: 'bravo' }); vers('#suite', suite); vers('#encore', function () { k = 0; une(); });
    }
    une();
  }

  /* ---------- l'endroit difficile : le petit escargot ---------- */
  function passage(suite) {
    var bpm = J.tempo || M.borne(J.but * 0.6), depart = bpm, bonnes = 0, tourne = 0, P = point();
    function ou(sans) {
      page('ou', '<h1>Où est-ce difficile ?</h1>' + (J.morceau ? '<p class="morceau" translate="no">' + esc(J.morceau) + '</p>' : '') + '<div class="endroits">' + M.ENDROITS.filter(function (x) { return !sans || x[0] !== 'sais'; }).map(function (x) { return '<button type="button" data-o="' + x[0] + '">' + dessinEndroit(x[0]) + '<span>' + x[1] + '</span></button>'; }).join('') + '</div>', { dit: sans ? 'Joue ton morceau une fois, doucement, et écoute. Où t’arrêtes-tu ? Touche l’endroit.' : 'Où est-ce difficile, dans ton morceau ? Au début, au milieu, à la fin ? Touche l’endroit.', humeur: 'pense' });
      clic('[data-o]', function (b) { if (b.dataset.o === 'sais') { ou(true); return; } J.endroit = b.dataset.o; garder(); jouer(); });
    }
    function jouer() {
      var essai = P.essais[tourne % 3]; page('escargot', '<h1>' + ['Une première fois', 'Une deuxième fois', 'Une troisième fois'][tourne] + '</h1><div class="piste" style="--p:' + Math.min(1, bpm / J.but) + '"><i class="chemin"></i><i class="esc">' + D.signe('lent') + '</i></div><p class="tempo2"><b>' + bpm + '</b> battements par minute <small>(le but : ' + J.but + ')</small></p><p class="grande">' + essai + '</p><div class="rang" id="bas">' + gros('va', 'Je joue', 'un') + '</div>',
        { dit: (tourne ? '' : 'Prends seulement deux ou trois mesures. ') + essai + ' Touche : je joue. Je compte une mesure, et tu pars.', humeur: 'content' });
      vers('#va', function () {
        S.taire(); metro.partir(bpm, J.temps); visage('ecoute'); $('#bas').innerHTML = gros('fini', 'C’est joué', 'un'); $('#bulle').textContent = '1'; battre.aussi = function (k) { if (ecran !== 'escargot') return; $('#bulle').textContent = k < J.temps ? String(k + 1) : k < J.temps + 4 ? 'À toi !' : 'Je bats la mesure. Quand tu as fini, touche : c’est joué.'; }; vers('#fini', avis);
      });
    }
    function avis() {
      metro.arreter(); visage('content'); $('#bas').innerHTML = [['2', 'Sans faute'], ['1', 'Une petite faute'], ['0', 'Difficile']].map(function (x, i) { return '<button type="button" class="c-bouton second gros avis" data-a="' + x[0] + '">' + smiley(['bien', 'moyen', 'dur'][i]) + x[1] + '</button>'; }).join(''); voir('#bas'); dit('Comment c’était ? Sans faute, une petite faute, ou difficile ?');
      clic('[data-a]', function (b) { var r = M.suiteTempo(bpm, +b.dataset.a, bonnes, J.but); bonnes = r.bonnes; var avant = bpm; bpm = r.bpm; J.tempo = bpm; garder(); tourne++; if (tourne >= 3) fin(); else { jouer(); dit((bpm > avant ? 'Deux fois sans faute : on avance un tout petit peu. ' : bpm < avant ? 'Alors on ralentit. C’est comme ça qu’on apprend. ' : +b.dataset.a === 2 ? 'Encore une fois sans faute, et on avance. ' : 'La même vitesse, encore une fois. ') + P.essais[tourne % 3] + ' Touche : je joue.'); } });
    }
    function fin() {
      page('escfin', '<h1>Le petit escargot avance</h1><div class="piste" style="--p:' + Math.min(1, bpm / J.but) + '"><i class="chemin"></i><i class="esc">' + D.signe('lent') + '</i></div><p class="grande">' + (bpm > depart ? 'De ' + depart + ' à ' + bpm + ' : c’est gagné, tout doucement.' : bpm < depart ? 'Aujourd’hui, ' + bpm + ' : plus lent et plus juste.' : 'Toujours ' + bpm + ' : c’est du solide.') + '</p><div class="rang">' + (suite ? gros('suite', 'Continuer', 'un') : gros('encore', 'Encore trois fois', 'un') + (J.tempo >= J.but ? gros('but', 'Un but plus rapide') : '')) + '</div>',
        { dit: (bpm >= J.but ? 'Tu as atteint ton but ! Montre-le à ton professeur.' : 'Demain, on repart d’ici. Lent et juste, c’est mieux que vite et faux.') + ' Touche ' + (suite ? 'Continuer.' : 'Encore, si tu veux.'), humeur: 'bravo' }); vers('#suite', suite); vers('#encore', function () { passage(); }); vers('#but', morceau);
    }
    if (suite && J.endroit && J.jours[auj()]) jouer(); else ou();
  }
  function dessinEndroit(x) { var l = { debut: [1, 0, 0], milieu: [0, 1, 0], fin: [0, 0, 1], partout: [1, 1, 1], sais: [0, 0, 0] }[x], s = '', i; for (i = 0; i < 3; i++) s += '<rect x="' + (4 + i * 32) + '" y="6" width="28" height="36" rx="6" fill="' + (l[i] ? '#f07b4a' : '#f3e4c8') + '"/>'; return '<svg viewBox="0 0 100 48" aria-hidden="true">' + s + (x === 'sais' ? '<text x="50" y="35" text-anchor="middle" font-size="30" font-weight="800" fill="#7c5aa6">?</text>' : '<path d="M6 16H94M6 24H94M6 32H94" stroke="#2d2433" stroke-width="1.500" opacity=".55"/>') + '</svg>'; }

  /* ---------- s'écouter ---------- */
  function vider() { prises.forEach(function (u) { URL.revokeObjectURL(u); }); prises = []; }
  function enregistrer(reste) {
    if (reste !== true) vider(); var n = prises.length, max = petit() ? 30 : 60, demandes = ['Qu’est-ce qui était beau ? Et que veux-tu changer ?', 'Laquelle préfères-tu ? Qu’est-ce qui a changé ?'];
    page('enregistrer', '<h1>Je m’écoute</h1><div class="bandes">' + prises.map(function (u, i) { return '<div class="bande"><b>' + (i ? 'La deuxième fois' : 'La première fois') + '</b><button type="button" class="c-bouton second gros" data-e="' + i + '">Écouter</button></div>'; }).join('') + '</div>' + (n ? '<p class="grande">' + demandes[n - 1] + '</p>' : '<p class="grande">Joue un petit morceau, puis écoute-toi.</p>') + '<div class="rang">' + (n < 2 ? gros('rec', n ? 'Une deuxième fois' : 'Enregistrer', 'un rouge') : gros('neuf', 'Tout recommencer')) + '</div><p class="petit">Le son reste dans cette page et disparaît quand tu pars.</p>',
      { dit: n === 2 ? 'Écoute les deux. ' + demandes[1] : n ? 'Écoute-toi. ' + demandes[0] + ' Puis joue encore, en pensant à ton point : ' + point().dit + '.' : 'Touche le bouton rouge, joue un petit morceau, puis touche Arrêter. Après, tu pourras t’écouter.', humeur: 'ecoute' });
    var a = null; menage = function () { if (a) a.pause(); if (enregistrer.garde) enregistrer.garde = false; else vider(); };
    clic('[data-e]', function (b) { S.taire(); if (a) a.pause(); a = new Audio(prises[+b.dataset.e]); a.play().catch(function () { sansMicro(); }); F.querySelectorAll('.bande').forEach(function (x, i) { x.classList.toggle('joue', i === +b.dataset.e); }); a.onended = function () { F.querySelectorAll('.bande').forEach(function (x) { x.classList.remove('joue'); }); }; });
    vers('#neuf', function () { enregistrer(); });
    vers('#rec', function () {
      if ($('#rec').dataset.tourne) { S.arreter(); return; } if (S.microPossible() && !S.bandePossible()) { sansMicro(); return; } if (a) a.pause();
      avecMicro(function () { enregistrer(); }, function () {
        var ici = tour, b = $('#rec'); S.taire(); S.silence(); b.disabled = true; S.enregistrer(max, function (u, d) { if (ici !== tour) { if (u) URL.revokeObjectURL(u); return; } if (!u || d < 0.8) { if (u) URL.revokeObjectURL(u); b.textContent = 'Enregistrer'; delete b.dataset.tourne; dit('C’était trop court. Touche le bouton rouge, joue, puis touche Arrêter.', 'pense'); return; } prises.push(u); enregistrer.garde = true; enregistrer(true); })
          .then(function () { if (ici !== tour) { S.fermerMicro(); return; } b.disabled = false; b.dataset.tourne = 1; b.textContent = 'Arrêter'; b.classList.add('tourne'); $('#bulle').textContent = 'Je t’écoute…'; dernier = 'Je t’écoute. Quand tu as fini, touche Arrêter.'; visage('ecoute'); }, function () { if (ici !== tour) return; b.disabled = false; sansMicro(); });
      });
    });
  }

  /* ---------- une question, comme au cours ---------- */
  function question() {
    var L = M.questions(niveau(), J.point), a = L.filter(function (q) { return q[2] === J.point; }), l = melange(a).concat(melange(L.filter(function (q) { return a.indexOf(q) < 0; }))), k = 0;
    (function une() { page('question', '<h1>Une question</h1><p class="grande geante">' + l[k % l.length][0] + '</p><div class="rang">' + gros('autre', 'Une autre question', 'un') + gros('note', 'J’en parle au cours') + '</div>', { dit: l[k % l.length][0], humeur: 'pense' }); vers('#autre', function () { k++; une(); }); vers('#note', function () { J.question = saLangue(l[k % l.length][0]); garder(); prof(); }); })();
  }

  /* ---------- mon cours : ce qui change d'une semaine à l'autre ---------- */
  function cours() {
    page('cours', '<h1>Mon cours</h1><div class="tuiles">' + '<button type="button" class="tuile" data-r="instrument">' + D.instrument(J.instrument) + '<span><b>Mon instrument</b><small>' + moi().nom + '</small></span></button>' + '<button type="button" class="tuile" data-r="notes">' + D.signe('notes') + '<span><b>Les notes de la semaine</b><small>' + J.notes.map(function (x) { return M.note(x).nom; }).join(', ') + '</small></span></button>' + '<button type="button" class="tuile" data-r="point">' + D.signe(J.point) + '<span><b>Mon point</b><small>' + point().nom + '</small></span></button>'
      + '<button type="button" class="tuile" data-r="morceau">' + D.signe('chanson') + '<span><b>Mon morceau</b><small>' + (J.morceau ? esc(J.morceau) + ', ' : '') + 'but : ' + J.but + '</small></span></button></div><h2>Je lis les notes</h2><div class="choix3" role="group" aria-label="Je lis les notes">' + ['Je débute', 'Un peu', 'Bien'].map(function (x, i) { return '<button type="button" data-l="' + i + '" aria-pressed="' + (lecture() === i) + '">' + x + '</button>'; }).join('') + '</div>' + (J.micro ? '<h2>Le micro</h2><div class="rang">' + gros('retire', 'Retirer l’accord du micro') + '</div>' : ''),
      { dit: 'Après chaque cours, change ce qui est nouveau : les notes, ton point, ton morceau. Un grand peut t’aider.', humeur: 'content' });
    clic('[data-r]', function (b) { ({ instrument: function () { choisirInstrument(); }, notes: choisirNotes, point: function () { choisirPoint(cours); }, morceau: morceau })[b.dataset.r](); }); clic('[data-l]', function (b) { J.lecture = +b.dataset.l; garder(); F.querySelectorAll('[data-l]').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); dit('D’accord : ' + b.textContent.toLowerCase() + '.'); }); vers('#retire', function () { J.micro = false; garder(); cours(); dit('Le micro ne s’ouvrira plus sans un grand.'); });
  }
  function choisirInstrument(premier) {
    page('instrument', '<h1>' + (premier ? 'Mon carnet de musique' : 'Mon instrument') + '</h1><div class="instruments">' + M.INSTRUMENTS.map(function (i) { return '<button type="button" data-i="' + i.id + '" aria-pressed="' + (i.id === J.instrument) + '">' + D.instrument(i.id) + '<span>' + i.nom + '</span></button>'; }).join('') + '</div>', { dit: premier ? 'Bonjour, je suis Tempo ! Je t’aide à préparer ton cours de musique. De quoi joues-tu ? Touche ton instrument.' : 'De quoi joues-tu ? Touche ton instrument.', humeur: 'content', retour: premier ? accueil : cours });
    clic('[data-i]', function (b) { var i = M.instrument(b.dataset.i), change = i.id !== J.instrument; if (change) { J.instrument = i.id; J.cle = i.cle; J.notes = i.notes.split(' '); J.revoir = []; J.tempo = 0; garder(); } accueil(); dit(i.nom + (i.id === 'autre' ? ' instrument' : '') + ' ! ' + (premier ? 'Tes notes et ton point se changent dans : mon cours. Pour commencer, touche le grand bouton orange.' : 'C’est noté. Touche le grand bouton orange.'), 'bravo'); });
  }
  function choisirPoint(retour) {
    page('point', '<h1>Un seul point à la fois</h1><div class="lespoints">' + M.POINTS.map(function (p) { return '<button type="button" data-p="' + p.id + '" aria-pressed="' + (p.id === J.point) + '">' + D.signe(p.id) + '<span>' + p.nom + '</span></button>'; }).join('') + '</div><p class="grande" id="conseil">' + point().conseil + '</p>', { dit: 'Qu’est-ce que ton professeur t’a demandé d’améliorer ? Choisis un seul point pour la semaine.', humeur: 'pense', retour: typeof retour === 'function' ? retour : accueil });
    clic('[data-p]', function (b) { J.point = b.dataset.p; garder(); F.querySelectorAll('[data-p]').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); $('#conseil').textContent = insec(point().conseil); voir('#conseil'); dit(point().dit + '. ' + point().conseil, 'content'); });
  }
  function morceau() {
    page('morceau', '<h1>Mon morceau</h1><label for="titre">Son nom</label><input id="titre" maxlength="60" autocomplete="off" value="' + esc(J.morceau) + '"><h2>Sa vitesse, quand il sera prêt</h2><div class="vitesse"><button type="button" id="moins" aria-label="Moins vite">−</button><span><b id="bpm">' + J.but + '</b><small id="allure">' + M.allure(J.but) + '</small></span><button type="button" id="plus" aria-label="Plus vite">+</button></div><div class="rang">' + gros('ecoute', 'Écouter cette vitesse') + gros('ok', 'C’est noté', 'un') + '</div>', { dit: 'Quel morceau apprends-tu ? Et à quelle vitesse faut-il le jouer ? Un grand peut écrire pour toi.', humeur: 'content', retour: cours });
    function regle(d) { var avant = J.but; J.but = M.borne(J.but + d); $('#bpm').textContent = J.but; $('#allure').textContent = insec(M.allure(J.but)); metro.regler(J.but); garder(); direAllure(avant, J.but); } vers('#moins', function () { regle(-4); }); vers('#plus', function () { regle(4); }); $('#titre').onchange = function () { J.morceau = this.value.trim().slice(0, 60); garder(); };
    vers('#ecoute', function () { if (metro.marche()) metro.arreter(); else { S.taire(); metro.partir(J.but, J.temps); } $('#ecoute').textContent = metro.marche() ? 'Arrêter' : 'Écouter cette vitesse'; }); vers('#ok', function () { $('#titre').onchange(); cours(); });
  }
  function choisirNotes() {
    var cur = J.notes[J.notes.length - 1], n = M.note(cur).n, alt = M.note(cur).alt, B = M.CLES[J.cle].bas;
    page('notes', '<h1>Les notes de la semaine</h1><div class="choix3" role="group" aria-label="La clé">' + Object.keys(M.CLES).map(function (c) { return '<button type="button" data-c="' + c + '" aria-pressed="' + (c === J.cle) + '">' + M.CLES[c].nom.replace(/^c/, 'C') + '</button>'; }).join('') + '</div><div class="editeur"><div id="plume"></div><div class="fleches"><button type="button" id="haut" aria-label="Plus haut">▲</button><b id="nom"></b><button type="button" id="basn" aria-label="Plus bas">▼</button></div><div class="alts"><button type="button" data-a="#">Dièse</button><button type="button" data-a="b">Bémol</button></div></div><div class="rang">' + gros('ajoute', 'Ajouter cette note', 'un') + '</div><h2>Mes notes <small>(touche une note pour l’enlever)</small></h2><div class="mesnotes" id="mesnotes"></div><div class="rang">' + gros('ok', 'C’est noté') + '</div>',
      { dit: 'Quelles notes as-tu apprises ? Monte ou descends la note avec les flèches, puis touche Ajouter.', humeur: 'content', retour: cours });
    function id() { return n + alt; }
    function montrer() { var x = M.note(id()); $('#plume').innerHTML = D.portee({ cle: J.cle, notes: [{ id: id(), cl: 'plume' }], L: 230, g: 16, haut: 3.4, bas: 3.4 }); $('#nom').textContent = x.nom; F.querySelectorAll('[data-a]').forEach(function (b) { b.setAttribute('aria-pressed', b.dataset.a === alt); }); $('#ajoute').disabled = J.notes.indexOf(id()) >= 0 || J.notes.length >= 8; $('#haut').disabled = n >= B + 12; $('#basn').disabled = n <= B - 4; $('#mesnotes').innerHTML = J.notes.map(function (y) { return '<button type="button" data-n="' + y + '" aria-label="Enlever ' + M.note(y).nom + '">' + M.note(y).nom + '</button>'; }).join(''); clic('[data-n]', function (b) { if (J.notes.length <= 2) { dit('Garde au moins deux notes.', 'pense'); return; } J.notes = J.notes.filter(function (y) { return y !== b.dataset.n; }); garder(); montrer(); }); }
    function bouge(d) { n += d; montrer(); sonNote(id(), 0.5); } vers('#haut', function () { bouge(1); }); vers('#basn', function () { bouge(-1); });
    clic('[data-a]', function (b) { alt = alt === b.dataset.a ? '' : b.dataset.a; montrer(); sonNote(id(), 0.5); }); vers('#ajoute', function () { J.notes.push(id()); J.notes.sort(function (a, b) { return M.note(a).midi - M.note(b).midi; }); garder(); montrer(); dit(M.note(id()).nom + ', ' + M.lieu(M.place(n, J.cle)) + '.', 'content'); });
    clic('.choix3 [data-c]', function (b) { var d = M.CLES[b.dataset.c].bas - B; if (!d) return; J.cle = b.dataset.c; var l = J.notes.map(M.note).filter(function (x) { var q = M.place(x.n, J.cle); return q >= -4 && q <= 12; }); J.notes = l.length > 1 ? l.map(function (x) { return x.id; }) : [2, 3, 4, 5].map(function (q) { return String(M.CLES[J.cle].bas + q); }); garder(); choisirNotes(); dit('La ' + M.CLES[J.cle].nom + '. Choisis tes notes.'); }); vers('#ok', cours); montrer();
  }

  /* ---------- la page à montrer au cours ---------- */
  function prof() {
    var w = semaine(), sept = M.semaine(), dur = sept.filter(function (d) { return objet(J.jours[d]).h === 'dur'; }).length, ou = M.ENDROITS.filter(function (x) { return x[0] === J.endroit; })[0];
    page('prof', '<h1>Pour mon professeur</h1><div class="fiche">' + D.semaine(w.faits, w.a) + '<ul><li><b>' + w.n + (w.n > 1 ? ' jours' : ' jour') + '</b> de musique cette semaine' + (dur ? ', dont ' + dur + (dur > 1 ? ' difficiles' : ' difficile') : '') + '</li>' + (J.morceau ? '<li>Mon morceau : <b>' + esc(J.morceau) + '</b></li>' : '') + '<li>Mon point : <b>' + point().nom + '</b></li>' + (ou && ou[0] !== 'sais' ? '<li>L’endroit difficile : <b>' + ou[1].toLowerCase() + '</b></li>' : '') + (J.tempo ? '<li>Je le joue à <b>' + J.tempo + '</b> battements par minute. Le but : ' + J.but + '</li>' : '') + (J.revoir.length ? '<li>Notes à revoir : <b>' + J.revoir.map(function (x) { return M.note(x).nom; }).join(', ') + '</b></li>' : '') + '</ul></div><label for="maq">Ma question</label><textarea id="maq" translate="no" maxlength="200" rows="2">' + esc(J.question) + '</textarea><div class="demandes">' + M.DEMANDES.map(function (x, i) { return '<button type="button" data-d="' + i + '">' + x + '</button>'; }).join('') + '</div><div class="rang">' + gros('neuf', 'Nouveau cours, nouveau point') + gros('ok', 'C’est noté', 'un') + '</div>',
      { dit: 'Montre cette page à ton professeur. As-tu une question pour lui ou pour elle ? Touche une phrase, ou écris la tienne.', humeur: 'content' });
    function ecrire(t) { J.question = t.trim().slice(0, 200); garder(); } $('#maq').onchange = function () { ecrire(this.value); }; clic('[data-d]', function (b) { $('#maq').value = saLangue(M.DEMANDES[+b.dataset.d]); ecrire($('#maq').value); dit('C’est noté : ' + M.DEMANDES[+b.dataset.d]); }); vers('#ok', function () { ecrire($('#maq').value); accueil(); }); vers('#neuf', function () { J.question = ''; garder(); choisirPoint(cours); });
  }
  S.auDepart = function () { if (metro.marche()) { metro.arreter(); var b = $('#va') || $('#ecoute'); if (b && ecran === 'mesure') b.textContent = 'Commencer'; } if (ecran === 'enregistrer' && $('#rec') && $('#rec').dataset.tourne) enregistrer(); };

  accueil();
  window.Carnet = { etat: function () { return { ecran: ecran, q: Q, J: J, memo: memo, seance: seance, marche: metro.marche(), prises: prises.length }; }, ouvrir: ouvrir, avancer: function (s) { if (seance) seance.t += s; } };
})();
