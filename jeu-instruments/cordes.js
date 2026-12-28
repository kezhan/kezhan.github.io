/* Les cordes du monde : les écrans, les étoiles, l'atelier de la corde. La toile est dans cordes-scene.js, le son dans cordes-son.js, les faits dans cordes-donnees.js.
 * Gardé sur l'appareil, avec le kiosque :
 *   instruments-v1          { etoiles: { 'cordes-kora': 2, 'cordes-atelier-doigt': 1, 'cordes-oreille': 3 } } : de 1 à 3, jamais moins que la fois d'avant (joueurs.js en fait des points)
 *   instruments-v1-journal  { muet, cordes: { kora: { air: 1, histoire: 1, tenir: 1 } } } : ce qui a donné chaque étoile
 * L'adresse : #kora, #atelier, #atelier-doigt, #oreille. */
(function () {
  'use strict';
  var C = window.Cordes, S = window.CordesSon, D = window.CordesDessins, F = window.Fabrique, CH = window.Chansons, JR = window.Joueurs, CLE = 'instruments-v1', JOURNAL = 'instruments-v1-journal', CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, PRESSE = /[?&]presse/.test(location.search) ? 4 : 1;
  var $ = function (s) { return document.querySelector(s); }, tous = function (s) { return [].slice.call(document.querySelectorAll(s)); }, TAU = Math.PI * 2;
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  function lire(k) { try { return objet(JSON.parse(localStorage.getItem(k))); } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function esc(t) { return insec(String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;')); }
  var grand = (function () { try { return JR && JR.difficulte ? JR.difficulte() >= 7 : true; } catch (e) { return true; } })();
  function sel(t) { return typeof t === 'string' ? t : t[grand ? 1 : 0]; }

  /* ---------- la mémoire ---------- */
  var etoiles = objet(lire(CLE).etoiles), journal = lire(JOURNAL), carnet = objet(journal.cordes); S.muet = !!journal.muet;
  function noter() { var j = lire(JOURNAL); j.muet = S.muet; j.cordes = carnet; ecrire(JOURNAL, j); }
  function gagner(cle, n) { var tout = lire(CLE), e = objet(tout.etoiles); if ((e[cle] || 0) < n) { e[cle] = n; tout.etoiles = e; ecrire(CLE, tout); } etoiles = e; }
  function part(id, quoi) { var c = carnet[id] = objet(carnet[id]), neuf = !c[quoi]; c[quoi] = 1; noter(); gagner('cordes-' + id, ['air', 'histoire', 'tenir'].filter(function (k) { return c[k]; }).length); return neuf; }
  function et(n, sur) { var h = '', i; for (i = 0; i < sur; i++) h += '<svg class="et' + (i < n ? ' ok' : '') + '" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6.200 6.800.8-5 4.700 1.300 6.700-6-3.400-6 3.400 1.300-6.700-5-4.700 6.800-.8z"/></svg>'; return '<span class="ets" role="img" aria-label="' + n + (n > 1 ? ' étoiles' : ' étoile') + ' sur ' + sur + '">' + h + '</span>'; }

  /* ---------- la parole, le son, les minuteries ---------- */
  var phrase = '', minutes = [], Z = window.CordesScene($('#toile'), CALME), ou = 'accueil', onglet = '', ins = null, jeu = null;
  function dit(t, muette) { phrase = t; var b = ou === 'accueil' ? $('#mot') : $('#bulle'); if (b) b.textContent = insec(t); if (!muette && !grand) S.dire(t); }
  function apres(ms, f) { var k = setTimeout(function () { minutes.splice(minutes.indexOf(k), 1); f(); }, ms / PRESSE); minutes.push(k); return k; }
  function calme() { minutes.splice(0).forEach(clearTimeout); Z.arreter(); S.silence(); }
  S.auDepart = function () { calme(); if (jeu && jeu.stop) jeu.stop(); };
  $('#redire').onclick = function () { S.ouvrir(); S.dire(phrase); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.couper(!S.muet); if (S.muet && jeu && jeu.stop) jeu.stop(); noter(); boutonSon(); };
  function lecture(t) { var l = $('#lecture'); l.hidden = !t; if (t) l.textContent = insec(t); }
  function hertz(m, i, demi) { if (m === 'tch') return lecture('tch !'); var h = F.hz(m), f = Math.abs(m - Math.round(m)) > 0.15; lecture((f ? 'entre ' + C.nom(Math.floor(m)) + ' et ' + C.nom(Math.ceil(m)) : C.nom(m)) + ' : ' + Math.round(h) + ' Hz'); }
  function outils(l) { var o = $('#outils'); o.innerHTML = ''; l.forEach(function (b) { if (!b) return; var e; if (b.regle) { e = document.createElement('label'); e.className = 'regle'; e.innerHTML = '<span>' + esc(b.regle) + '</span><input type="range" min="' + b.min + '" max="' + b.max + '" step="' + b.pas + '" value="' + b.v + '" id="' + b.id + '">'; e.querySelector('input').oninput = function () { b.f(+this.value); }; } else { e = document.createElement('button'); e.type = 'button'; e.className = 'gros' + (b.un ? ' un' : ''); e.id = b.id || ''; e.textContent = insec(b.t); if (b.p !== undefined) e.setAttribute('aria-pressed', !!b.p); e.onclick = function () { S.ouvrir(); b.f(e); }; } o.appendChild(e); }); }
  function choisi(id) { tous('#outils [aria-pressed]').forEach(function (b) { b.setAttribute('aria-pressed', b.id === id); }); }
  function mini(id) { $('#mini').innerHTML = id ? D.instrument(id) : ''; }

  /* ---------- l'accueil ---------- */
  function carte(id, im, nom, sous, n, sur) { return '<button type="button" class="carte" data-id="' + id + '"><span class="im">' + im + '</span><b>' + esc(nom) + '</b>' + (sous ? '<small>' + esc(sous) + '</small>' : '') + et(n, sur) + '</button>'; }
  var IM = {
    atelier: '<svg viewBox="0 0 150 86" aria-hidden="true"><rect x="8" y="60" width="134" height="16" rx="8" fill="#9a5b2a"/><path d="M22 60l7-19 7 19zM114 60l7-19 7 19z" fill="#5d3015"/><path d="M29 41Q75 4 121 41Q75 78 29 41z" fill="#fff6d6"/><path d="M10 52L29 41Q75 12 121 41L140 52" fill="none" stroke="#7a2d1c" stroke-width="3.500" stroke-linecap="round"/><circle cx="75" cy="27" r="9" fill="#f7c59b" stroke="#7a4227" stroke-width="2.500"/></svg>',
    oreille: '<svg viewBox="0 0 150 86" aria-hidden="true"><path d="M60 66c-3 14 15 15 18 3 2-9 14-13 14-31a25 25 0 0 0-50 0" fill="#f7c59b" stroke="#7a4227" stroke-width="4" stroke-linecap="round"/><path d="M54 40a13 13 0 0 1 26 0c0 9-10 9-10 18" fill="none" stroke="#7a4227" stroke-width="4" stroke-linecap="round"/><path d="M106 26q9 12 0 26M118 18q15 20 0 42" fill="none" stroke="#a8431f" stroke-width="4.500" stroke-linecap="round"/></svg>'
  };
  function fait(id) { return objet(carnet[id]); }
  function compteAtelier() { return C.ACTES.filter(function (a) { return etoiles['cordes-atelier-' + a.id]; }).length; }
  function accueil() {
    calme(); ou = 'accueil'; ins = null; jeu = null; document.body.classList.remove('e-jeu'); Z.vider(); S.taire(); $('#jeu').hidden = true; $('#maison').hidden = true; $('#retour').hidden = false; $('#accueil').hidden = false; $('#titre').textContent = 'Les cordes du monde'; document.title = 'Les cordes du monde';
    var na = compteAtelier(), h = '<p id="mot" aria-live="polite"></p><div class="tetes">' + carte('atelier', IM.atelier, 'L’atelier de la corde', '', na, C.ACTES.length) + carte('oreille', IM.oreille, 'Qui joue ?', '', etoiles['cordes-oreille'] || 0, 3) + '</div><div class="grille">' + C.L.map(function (x) { return carte(x.id, D.instrument(x.id), x.nom, grand ? x.ou + ' · ' + C.nombre(x).replace(/ (?=corde)/, '\u00a0') : '', Math.min(3, etoiles['cordes-' + x.id] || 0), 3); }).join('') + '</div><p class="note">' + esc('Tous ces sons sont fabriqués par l’ordinateur, avec le calcul d’une corde qui vibre. Un vrai instrument, joué par quelqu’un, est bien plus riche.') + '</p>';
    $('#accueil').innerHTML = h; tous('#accueil .carte').forEach(function (b) { b.onclick = function () { S.ouvrir(); location.hash = b.dataset.id; }; });
    var suite = !na ? 'atelier' : (C.L.filter(function (x) { return !etoiles['cordes-' + x.id]; })[0] || {}).id; if (suite) $('[data-id="' + suite + '"]').classList.add('ici');
    dit(!na ? sel(['Touche l’atelier : on va faire chanter une corde !', 'Une corde qui tremble, et c’est toute une famille d’instruments. Commence par l’atelier, ou choisis celui qui te plaît.']) : sel(['Choisis un instrument, et joue !', 'Chaque instrument a trois étoiles : son air, son histoire, et la façon de le tenir.']), true); window.scrollTo(0, 0);
  }
  function ouvrir(titre) { calme(); S.taire(); document.body.classList.add('e-jeu'); $('#accueil').hidden = true; $('#jeu').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = titre; document.title = titre + ' · Les cordes du monde'; lecture(''); outils([]); window.scrollTo(0, 0); }
  function montre(livre) { $('#livre').hidden = !livre; $('#scene').hidden = !!livre; if (livre) $('#livre').scrollTop = 0; }
  $('#maison').onclick = function () { location.hash = ''; };

  /* ---------- un instrument ---------- */
  var IC = { jouer: '<path d="M4 7h16M4 12c5-5 11 5 16 0M4 17h16"/>', air: '<path d="M9 18V6l10-2v12"/><circle cx="6.500" cy="18" r="2.500"/><circle cx="16.500" cy="16" r="2.500"/>', histoire: '<path d="M12 6c-2-2-5-2-8-2v14c3 0 6 0 8 2 2-2 5-2 8-2V4c-3 0-6 0-8 2zM12 6v14"/>', tenir: '<circle cx="12" cy="6" r="3"/><path d="M5 20c0-6 3-9 7-9s7 3 7 9M8 17h8"/>' };
  var ONGLETS = [['jouer', 'Jouer'], ['air', 'L’air'], ['histoire', 'L’histoire'], ['tenir', 'En vrai']];
  function barre(l, la, vu, f, six) { var n = $('#onglets'); n.className = six ? 'six' : ''; n.innerHTML = l.map(function (o) { return '<button type="button" data-o="' + o[0] + '" class="' + (o[0] === la ? 'la ' : '') + (vu(o[0]) ? 'vu' : '') + '"' + (o[0] === la ? ' aria-current="true"' : '') + ' aria-label="' + esc(o[1]) + '"><svg viewBox="0 0 24 24" aria-hidden="true">' + (o[2] || IC[o[0]]) + '</svg><span>' + esc(o[1]) + '</span></button>'; }).join(''); tous('#onglets button').forEach(function (b) { b.onclick = function () { S.ouvrir(); f(b.dataset.o); }; }); }
  function instrument(id) { ins = C.un(id); ou = 'instrument'; $('#scene').classList.remove('bas'); ouvrir(ins.nom); mini(id); aller('jouer'); }
  function aller(o) {
    calme(); jeu = null; onglet = o; lecture(''); barre(ONGLETS, o, function (k) { return fait(ins.id)[k]; }, aller); outils([]); montre(o === 'histoire' || o === 'tenir');
    ({ jouer: libre, air: air, histoire: histoire, tenir: tenir })[o]();
  }
  var GESTE = {
    violon: ['Frotte en bas avec l’archet. En haut, pose le doigt !', 'Glisse l’archet en travers des cordes : plus vite, c’est plus fort. Sur le manche, le doigt raccourcit la corde.'], guitare: ['Pince une corde, ou traverse-les toutes !', 'Pose un doigt dans une case, puis pince la corde : chaque case monte d’un demi-ton. Traverse les cordes d’un geste pour un accord.'], harpe: ['Pince les cordes. Glisse le doigt : quelle pluie !', 'Pince, ou glisse le doigt à travers les cordes. Les do sont rouges, les fa sont bleus.'], piano: ['Touche en haut : c’est doux. Touche en bas : c’est fort !', 'Regarde le marteau sauter. En haut de la touche, c’est doux ; en bas, c’est fort : « piano e forte ».'], kora: ['Joue avec les deux mains, une de chaque côté !', 'La main gauche à gauche, la droite à droite. Joue une corde de chaque côté, tour à tour : la gamme se partage entre les deux mains.'],
    oud: ['Pince une corde. Glisse le doigt en haut : la note glisse aussi !', 'Pas de frettes : pose le doigt sur le manche et glisse. La note passe par toutes les hauteurs, même entre les notes du piano.'], sitar: ['Pose le doigt entre les arcs dorés, et écoute les cordes cachées.', 'Trois cordes à jouer, et dessous, celles qui répondent toutes seules. Pose le doigt juste avant une frette.'], guzheng: ['Pince en bas. Puis appuie en haut : la note se plie !', 'Pince sous le chevalet, puis appuie sur la même corde de l’autre côté : elle se tend, et la note monte, comme une voix.'], berimbau: ['Trois sons, une seule corde. Invente un rythme !', 'La corde libre, la pierre qui appuie, la pierre qui frôle. Invente un rythme, et répète-le.']
  };
  function libre() { Z.essai = null; Z.duree = 0; Z.note = hertz; Z.monter(ins); dit(sel(GESTE[ins.id] || GESTE.violon)); outils([ins.manche ? { t: 'Lever le doigt', f: function () { Z.lever(); }, id: 'lever' } : null, { t: 'Jouer son air', un: true, f: function () { aller('air'); }, id: 'verslair' }]); }

  /* l'air : la note qui brille attend l'enfant, une fausse note ne coûte rien */
  function air() {
    var l = C.air(ins, CH), temps = 60 / ins.air.tempo, i = 0, faux = 0, demo = false, fini = false; Z.monter(ins); Z.note = hertz;
    function viser() { var q = l[i]; Z.duree = Math.max(0.3, q.d * temps * 0.95); Z.viser(q, l, i); }
    function boutons() { outils([{ t: demo ? 'Arrêter' : 'Écouter', id: 'ecouter', f: function () { if (demo) { stop(); dit(sel(['À toi ! Touche ce qui brille.', 'À toi : touche ce qui brille.'])); } else ecouter(); } }, fini ? { t: 'Encore', id: 'encore', un: true, f: function () { calme(); fini = false; i = 0; debut(); } } : null, fini ? { t: 'Son histoire', id: 'suite', f: function () { aller('histoire'); } } : null]); }
    function stop() { if (!demo) return; demo = false; calme(); Z.poserTout = null; Z.lever(); if (fini) Z.viser(null, l, l.length); else viser(); boutons(); }
    function ecouter() { calme(); S.taire(); demo = true; boutons(); var t0 = 0.15; l.forEach(function (q, k) { apres((t0 + q.t * temps) * 1000, function () { Z.lever(); if (q.demi) Z.poser(q.voie, q.demi); Z.viser(null, l, k); Z.frapper(q.voie, 0.8, { d: Math.max(0.25, q.d * temps * 0.95) }); }); }); var z = l[l.length - 1]; apres((t0 + (z.t + z.d) * temps) * 1000 + 300, stop); }
    function debut() { boutons(); viser(); dit(ins.air.nom + (ins.air.autre ? ' (' + ins.air.autre + ')' : '') + '. ' + (grand ? ins.air.dit + (ins.air.nous ? ' Cet air est fait pour ce jeu.' : '') + ' ' : '') + 'Touche ce qui brille !'); if (!grand) phrase = ins.air.nom + '. ' + ins.air.dit + ' Touche ce qui brille !'; }
    jeu = { stop: stop, etat: function () { return { i: i, n: l.length, demo: demo, fini: fini }; } };
    Z.touche = function () { if (demo) stop(); };
    Z.essai = function (ok) {
      if (fini || demo) return; if (!ok) { if (++faux === 3) { faux = 0; dit('Touche le rond qui brille.', grand); } return; } faux = 0; i++;
      if (i < l.length) return viser(); fini = true; Z.viser(null, l, l.length); var neuf = part(ins.id, 'air'); apres(650, function () { S.bruit('fete'); dit(neuf ? sel(['Bravo ! Tu as joué tout l’air. Une étoile !', 'Bravo, l’air est à toi : une étoile ! Écoute-le maintenant à sa vraie vitesse.']) : 'Bravo ! Encore plus joli.'); boutons(); barre(ONGLETS, 'air', function (k) { return fait(ins.id)[k]; }, aller); });
    };
    debut();
  }
  function histoire() {
    var h = ins.histoire, r = h.r.map(function (t, i) { return { t: t, ok: !i }; }), k = C.L.indexOf(ins) % 3; r.push.apply(r, r.splice(0, k)); dit(sel(h.d), false); if (grand) dit(sel(['', 'Lis, puis réponds : une étoile t’attend.']), true); phrase = h.t + '. ' + sel(h.d) + ' ' + h.q;
    $('#livre').innerHTML = '<div class="dessin">' + D.instrument(ins.id) + '</div><h2>' + esc(h.t) + '</h2><p class="fait">' + esc(ins.ou + ' · ' + C.nombre(ins)) + '</p><p>' + esc(sel(h.d)) + '</p><h3>' + esc(h.q) + '</h3><div class="suite">' + r.map(function (q) { return '<button type="button" class="gros rep" data-ok="' + (q.ok ? 1 : 0) + '">' + esc(q.t) + '</button>'; }).join('') + '</div>';
    if (!grand) $('#bulle').textContent = insec(h.q);
    tous('.rep').forEach(function (b) { b.onclick = function () { S.ouvrir(); if (b.dataset.ok !== '1') { b.classList.add('non'); S.bruit('non'); dit('Pas celle-là. Écoute encore l’histoire !', grand); return; } b.classList.add('un'); tous('.rep').forEach(function (z) { z.disabled = true; }); var neuf = part(ins.id, 'histoire'); S.bruit('oui'); dit(neuf ? 'Oui ! Une étoile.' : 'Oui, c’est ça !'); barre(ONGLETS, 'histoire', function (k) { return fait(ins.id)[k]; }, aller); outils([{ t: 'Comment on en joue ?', un: true, id: 'suite', f: function () { aller('tenir'); } }]); }; });
  }
  function tenir() {
    var x = ins; $('#livre').innerHTML = '<div class="dessin tenue">' + D.tenue(x.id, x.nom.toLowerCase()) + '</div><h2>En vrai</h2><p>' + esc(sel(x.tenir)) + '</p><p>' + esc(sel(x.secret)) + '</p>' + (x.montre ? '<p class="fait">' + esc('Ici, on joue ' + x.montre + ' cordes ; le vrai en a ' + C.nombre(x).replace(/ cordes?/, '') + '.') + '</p>' : '') + (x.air.lien ? '<p><a href="' + x.air.lien + '">' + esc('Écouter son air dans les grandes musiques') + '</a></p>' : '');
    dit(sel(x.tenir) + (grand ? '' : ' ' + sel(x.secret))); if (grand) { $('#bulle').textContent = insec('Regarde bien ses mains : que fait chacune ?'); phrase = sel(x.tenir) + ' ' + sel(x.secret); } else $('#bulle').textContent = 'Fais semblant d’en jouer, comme sur le dessin !';
    outils([{ t: 'Je sais comment on le tient !', un: true, id: 'jesais', f: function () { var neuf = part(x.id, 'tenir'); S.bruit('oui'); barre(ONGLETS, 'tenir', function (k) { return fait(x.id)[k]; }, aller); dit(neuf ? 'Une étoile ! Montre-le à quelqu’un.' : 'Montre-le à quelqu’un !'); outils([fait(x.id).air ? { t: 'Un autre instrument', id: 'suite', un: true, f: function () { location.hash = ''; } } : { t: 'Jouer son air', id: 'suite', un: true, f: function () { aller('air'); } }]); } }]);
  }

  /* ---------- Qui joue ? ---------- */
  function oreille() {
    ou = 'oreille'; ins = null; ouvrir('Qui joue ?'); mini(''); montre(true); $('#onglets').innerHTML = ''; var tour = 0, bons = 0, premier = true, qui = null, choix = [], sac = C.L.slice().sort(function () { return Math.random() - 0.5; }), marche = false;
    jeu = { stop: function () { marche = false; }, etat: function () { return { tour: tour, qui: qui && qui.id, bons: bons }; } };
    function jouer() { calme(); S.taire(); marche = true; var l = C.air(qui, CH).slice(0, 7), t = 60 / qui.air.tempo; l.forEach(function (q, k) { apres((0.1 + q.t * t) * 1000, function () { if (marche) S.jouer(qui.id, q.m, { d: q.d * t * 0.95, v: 0.8, voie: qui.id === 'berimbau' ? 0 : q.voie }); }); }); }
    function manche() {
      premier = true; qui = sac[tour]; var autres = C.L.filter(function (x) { return x !== qui && (grand || x.geste !== qui.geste); }).sort(function () { return Math.random() - 0.5; }).slice(0, 2); choix = [qui].concat(autres).sort(function () { return Math.random() - 0.5; });
      $('#livre').innerHTML = '<div class="devine">' + choix.map(function (x) { return '<button type="button" class="carte" data-id="' + x.id + '"><span class="im">' + D.instrument(x.id) + '</span><b>' + esc(x.nom) + '</b></button>'; }).join('') + '</div>';
      outils([{ t: 'Réécouter', id: 'ecouter', f: jouer }]); dit('Écoute. Qui joue ? (' + (tour + 1) + ' sur 5)', true); jouer();
      tous('.devine .carte').forEach(function (b) { b.onclick = function () { S.ouvrir(); if (b.dataset.id !== qui.id) { premier = false; b.classList.add('faux'); b.disabled = true; dit('Ça, c’est ' + C.un(b.dataset.id).nom.replace(/^L/, 'l') + '. Écoute la différence !', true); calme(); marche = true; C.air(C.un(b.dataset.id), CH).slice(0, 3).forEach(function (q, k) { apres(80 + k * 330, function () { if (marche) S.jouer(b.dataset.id, q.m, { d: 0.32, voie: 0 }); }); }); return; }
        tous('.devine .carte').forEach(function (z) { z.disabled = true; }); b.classList.add('bon'); if (premier) bons++; calme(); S.bruit('oui'); dit('Oui, c’est ' + qui.nom.replace(/^L/, 'l') + ' ! ' + (grand ? qui.ou + '.' : ''), true); tour++; outils([{ t: tour < 5 ? 'Suivant' : 'Voir mes étoiles', un: true, id: 'suite', f: tour < 5 ? manche : bilan }]); }; });
    }
    function bilan() { calme(); var n = bons >= 5 ? 3 : bons >= 3 ? 2 : 1; gagner('cordes-oreille', n); S.bruit('fete'); $('#livre').innerHTML = '<h2>' + et(n, 3) + '</h2><p>' + esc('Trouvés du premier coup : ' + bons + ' sur 5.') + '</p><p>' + esc(sel(['Tes oreilles ont bien travaillé !', 'Le secret pour les reconnaître : est-ce que la note dure (on frotte), ou est-ce qu’elle s’éteint (on pince, on frappe) ?'])) + '</p>'; tous('#livre .ets').forEach(function (e) { e.style.display = 'inline-flex'; }); dit('Bravo !'); outils([{ t: 'Rejouer', un: true, id: 'encore', f: function () { oreille(); } }, { t: 'Toutes les cordes', id: 'suite', f: function () { location.hash = ''; } }]); }
    manche();
  }

  /* ---------- l'atelier : la corde toute seule ---------- */
  var ICA = { gestes: '<path d="M3 16h18M8 5v7M8 12l-2-2M8 12l2-2M15 5v7"/>', doigt: '<path d="M3 16h18"/><circle cx="14" cy="11" r="4"/><path d="M14 3v4"/>', tendre: '<path d="M3 8h13a3 3 0 0 1 3 3v3"/><path d="M15 14h8v6h-8z"/>', battre: '<path d="M2 8c3-5 5 5 8 0s5 5 8 0 3 0 4 0M2 16c3-5 5 5 8 0s5 5 8 0 3 0 4 0"/>', caisse: '<path d="M3 8h18M5 11h14v9H5z"/><circle cx="12" cy="15.500" r="2.500"/>', maison: '<path d="M3 12l9-8 9 8M6 10v10h12V10"/>' };
  function atelier(id) { ou = 'atelier'; ins = null; var a = C.acte(id) || C.ACTES[0]; ouvrir('L’atelier : ' + a.nom.toLowerCase()); mini(''); acte(a.id); }
  function acte(id) { calme(); S.taire(); jeu = null; onglet = id; var a = C.acte(id); $('#titre').textContent = a.nom; lecture(''); barre(C.ACTES.map(function (q) { return [q.id, q.nom, ICA[q.id]]; }), id, function (k) { return etoiles['cordes-atelier-' + k]; }, function (k) { location.hash = 'atelier-' + k; }, true); outils([]); montre(id === 'maison'); $('#scene').classList.toggle('bas', id !== 'battre'); dit(sel(a.dit)); A[id](a); }
  // moins de 1,2 s : joueurs.js annonce les points dès qu’il entend un peu plus d’une seconde de silence, et le jeu lui couperait la parole
  function reussi(a, ms) { if (jeu.gagne) return; jeu.gagne = true; gagner('cordes-atelier-' + a.id, 1); apres(ms === undefined ? 900 : ms, function () { S.bruit('fete'); dit(sel(a.fin)); barre(C.ACTES.map(function (q) { return [q.id, q.nom, ICA[q.id]]; }), a.id, function (k) { return etoiles['cordes-atelier-' + k]; }, function (k) { location.hash = 'atelier-' + k; }, true); var s = C.ACTES[C.ACTES.indexOf(a) + 1]; if (s && !$('#suivant')) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros un'; b.id = 'suivant'; b.textContent = 'Ensuite : ' + s.nom.toLowerCase(); b.onclick = function () { location.hash = 'atelier-' + s.id; }; $('#outils').appendChild(b); } }); }
  var OT = Z.outils, A = {};
  function fond(g, W, H) { var d = g.createLinearGradient(0, 0, 0, H); d.addColorStop(0, '#fdf3dc'); d.addColorStop(1, '#efd3a4'); g.fillStyle = d; g.fillRect(0, 0, W, H); }
  function etabli(g, W, y) { var d = g.createLinearGradient(0, y, 0, y + 26); d.addColorStop(0, '#b9783c'); d.addColorStop(1, '#7a4520'); g.fillStyle = 'rgba(80,40,20,.2)'; OT.boite(12, y + 7, W - 24, 26, 10); g.fill(); g.fillStyle = d; OT.boite(8, y, W - 16, 26, 10); g.fill(); }
  function chevalet(g, x, y0, y1) { g.fillStyle = '#5d3015'; g.beginPath(); g.moveTo(x - 4, y0 - 2); g.lineTo(x + 4, y0 - 2); g.lineTo(x + 13, y1); g.lineTo(x - 13, y1); g.closePath(); g.fill(); g.fillStyle = '#f7e6c4'; g.fillRect(x - 4, y0 - 4, 8, 5); }
  function courbe(g, p, c, e, f) { g.beginPath(); p.forEach(function (q, i) { if (i) g.lineTo(q[0], q[1]); else g.moveTo(q[0], q[1]); }); if (f) { g.fillStyle = f; g.fill(); } if (c) { g.strokeStyle = c; g.lineWidth = e; g.lineJoin = 'round'; g.lineCap = 'round'; g.stroke(); } }
  /* la forme de la corde, s de 0 à 1, t en tours. Pincée : l'angle se partage en deux et voyage. Frottée : un seul coin fait le tour (Helmholtz). Frappée : la bosse part des deux côtés. */
  function forme(geste, s, t, p) {
    if (geste === 'frotter') { var k = t % 1, c = k < 0.5 ? 2 * k : 2 - 2 * k, h = 4 * c * (1 - c) * (k < 0.5 ? -1 : 1); return c < 0.001 || c > 0.999 ? 0 : h * (s < c ? s / c : (1 - s) / (1 - c)); }
    function f(z) { z = ((z % 2) + 2) % 2; var sg = z > 1 ? -1 : 1; if (z > 1) z = 2 - z; return sg * (geste === 'pincer' ? (z < p ? z / p : (1 - z) / (1 - p)) : Math.exp(-Math.pow((z - p) / 0.07, 2)) * Math.min(1, z * 12, (1 - z) * 12)); }
    return geste === 'pincer' ? (f(s + 2 * t) + f(s - 2 * t)) / 2 : -(f(s + 2 * t) + f(s - 2 * t)) / 2;
  }
  A.gestes = function (a) {
    var geste = 'pincer', amp = 0, tt = 0, p = 0.25, tire = null, faits = {}, arc = null, ax = 0, vit = 0, m = 57, dern = 0, GN = { pincer: ['guitare', 'Pincer'], frotter: ['violoncelle', 'Frotter'], frapper: ['piano', 'Frapper'] };
    function ok() { faits[geste] = 1; lecture('la : 220 Hz'); if (faits.pincer && faits.frotter && faits.frapper) reussi(a, 950); }
    function x0() { return 46; } function x1(W) { return W - 46; } function yc(H) { return H * 0.46; }
    outils(['pincer', 'frotter', 'frapper'].map(function (k) { return { t: GN[k][1], id: k, p: k === geste, f: function () { geste = k; amp = 0; Z.arreter(); choisi(k); dit({ pincer: 'Tire la corde, et lâche !', frotter: 'Pose l’archet et fais des allers-retours !', frapper: 'Touche la corde : le marteau tape et repart !' }[k]); Z.vivre(); } }; }));
    jeu = { etat: function () { return faits; }, stop: function () { if (arc) { arc.stop(); arc = null; } } };
    Z.monterLibre({
      appuyer: function (x, y) { var t = OT.taille(), s = Math.max(0.06, Math.min(0.94, (x - x0()) / (x1(t[0]) - x0()))); p = s; if (geste === 'pincer') { tire = [x, y]; amp = 0; } else if (geste === 'frapper') { amp = 1; tt = 0; S.jouer('piano', m, { v: 0.85, voie: 0 }); ok(); } else { if (arc) arc.stop(true); arc = S.archet('violoncelle', 220); if (arc) arc.force(0.55); amp = 0.6; vit = 0.5; dern = performance.now() + 200; ax = x; tire = [x, y]; } Z.vivre(); },
      bouger: function (x, y) { if (!tire) return; if (geste === 'frotter') { var d = Math.hypot(x - tire[0], y - tire[1]); vit += 0.3 * (Math.min(1, d / 14) - vit); if (d > 1) dern = performance.now() + 100; if (arc) arc.force(0.25 + 0.75 * vit); if (d > 3) ok(); } tire = [x, y]; Z.vivre(); },
      lacher: function () { if (!tire) return; if (geste === 'pincer') { var H = OT.taille()[1], h = Math.abs(tire[1] - yc(H)); amp = Math.max(0.35, Math.min(1, h / 70)); tt = 0; S.jouer('guitare', m, { v: 0.4 + 0.5 * amp, voie: 0, place: p < 0.17 ? 0.1 : p < 0.3 ? 0.22 : 0.42 }); ok(); } if (arc) { arc.stop(); arc = null; } tire = null; Z.vivre(); },
      touche: function (k) { if (k !== ' ' && k !== 'Enter') return false; this.appuyer(OT.taille()[0] * 0.3, yc(OT.taille()[1]) + 40); if (geste === 'frotter') ok(); var o = this; apres(500, function () { o.lacher(); }); return true; },
      arreter: function () { if (arc) { arc.stop(true); arc = null; } tire = null; amp = 0; },
      vivre: function (dt) { tt += dt * 0.45; if (geste === 'frotter' && tire) { if (performance.now() > dern) { if (arc) arc.force(0); amp *= 0.9; } else amp = Math.max(amp, 0.35 + 0.6 * vit); } else if (!tire) amp *= Math.exp(-dt * (geste === 'frotter' ? 2.5 : 0.55)); if (amp < 0.02) amp = 0; return !!tire || amp > 0; },
      peindre: function (g, W, H) {
        fond(g, W, H); var y = yc(H), a0 = x0(), a1 = x1(W), h = Math.min(H * 0.24, 74), i, k, pts; etabli(g, W, Math.min(H - 40, y + h + 34)); chevalet(g, a0, y, Math.min(H - 40, y + h + 34)); chevalet(g, a1, y, Math.min(H - 40, y + h + 34)); OT.trait([[10, y + 10], [a0, y]], '#7a2d1c', 4); OT.trait([[a1, y], [W - 10, y + 10]], '#7a2d1c', 4);
        if (tire && geste === 'pincer') { var xx = Math.max(a0 + 8, Math.min(a1 - 8, tire[0])), yy = y + Math.max(-h, Math.min(h, tire[1] - y)); if (Math.abs(yy - y) < 9) yy = y + 9; courbe(g, [[a0, y], [xx, yy], [a1, y]], '#7a2d1c', 5); OT.doigt(xx, yy + (yy > y ? 16 : -16)); }
        else { function ligne(t, sg) { pts = []; for (i = 0; i <= 80; i++) pts.push([a0 + (a1 - a0) * i / 80, y + sg * h * amp * forme(geste, i / 80, t, p)]); return pts; } if (amp && CALME) for (k = 0; k < 6; k++) courbe(g, ligne(k / 6 + 0.04, 1), 'rgba(122,45,28,' + (0.22 + 0.06 * k) + ')', 3); else courbe(g, amp ? ligne(tt, 1) : [[a0, y], [a1, y]], '#7a2d1c', 5); }
        if (geste === 'frotter') { var b = tire ? tire[0] : W * 0.78, dy = tire ? Math.max(-60, Math.min(60, tire[1] - y)) : 50; OT.trait([[b - 13, y - 130 + dy], [b - 8, y + 20 + dy], [b - 13, y + 150 + dy]], '#7a3a1c', 7); OT.trait([[b, y - 125 + dy], [b, y + 145 + dy]], '#fff', 9); OT.trait([[b, y - 125 + dy], [b, y + 145 + dy]], '#e8d9bd', 2); }
        if (geste === 'frapper') { var mx = a0 + (a1 - a0) * p, saut = amp > 0.8 ? 12 : 44; OT.trait([[mx, y + saut + 14], [mx + 34, y + saut + 70]], '#a5743c', 9); OT.rond(mx, y + saut, 15, '#c23b36'); OT.rond(mx, y + saut - 5, 11, '#f7efe2'); }
        if (amp > 0 && !tire || geste === 'frotter' && amp) OT.mots('au ralenti, 500 fois plus lent', W / 2, 24, W - 130, 15, '#6b4d42');
      }
    });
  };
  A.doigt = function (a) {
    var s = 1, amp = 0, t = 0, prise = false, vu = {}, MAGIE = [[1 / 2, '1/2', 'moitie'], [2 / 3, '2/3', 'tiers'], [3 / 4, '3/4', 'quart']];
    function m() { return MAGIE.filter(function (q) { return Math.abs(q[0] - s) < 0.001; })[0]; }
    function lire1() { var q = m(); lecture((s > 0.995 ? 'corde entière' : q ? q[1] + ' de la corde' : Math.round(s * 100) + ' %') + ' : ' + Math.round(220 / s) + ' Hz'); }
    function pincer(b) { amp = 1; S.jouer('guitare', 57, { hz: 220 / s, v: 0.85, voie: 0 }); lire1(); var q = m(); if (q && !vu[q[2]]) { vu[q[2]] = 1; if (!(vu.moitie && vu.tiers)) dit(q[2] === 'moitie' ? sel(['La moitié ! C’est la même note, plus haute. Cherche l’autre endroit doré.', 'La moitié : 440, le double de 220. C’est l’octave. Cherche maintenant les deux tiers.']) : q[2] === 'tiers' ? sel(['Les deux tiers ! Que c’est joli. Cherche l’autre endroit doré.', 'Les deux tiers : 330, une fois et demie 220. C’est la quinte. Cherche maintenant la moitié.']) : sel(['Trois quarts : joli aussi !', 'Trois quarts : 293 hertz, c’est la quarte.'])); } else if (s > 0.995 && !vu.entiere) { vu.entiere = 1; dit(sel(['Voilà la corde entière. Glisse ton doigt dessus, et pince encore : elle change de voix.', 'La corde entière : 220 vagues par seconde. Glisse le doigt pour la raccourcir, et pince encore.'])); } if (vu.moitie && vu.tiers) reussi(a, 950); Z.vivre(); }
    function regler(x) { var W = OT.taille()[0], L = W - 80, z = (W - 40 - x) / L; if (z > 0.95) z = 1; s = Math.max(0.3, Math.min(1, z)); MAGIE.forEach(function (q) { if (Math.abs(q[0] - s) * L < 9) s = q[0]; }); lire1(); Z.vivre(); }
    outils([{ t: 'Pincer', un: true, id: 'pince', f: function () { pincer(); } }, { t: 'Corde entière', id: 'entiere', f: function () { s = 1; pincer(); } }]); jeu = { etat: function () { return { s: s, vu: vu }; } };
    Z.monterLibre({
      appuyer: function (x, y) { var W = OT.taille()[0], H = OT.taille()[1], fx = W - 40 - s * (W - 80); prise = y < H * 0.42 + 34 || Math.abs(x - fx) < 40 && s < 1; if (prise) regler(x); else pincer(); },
      bouger: function (x) { if (prise) regler(x); }, lacher: function () { if (prise) { prise = false; pincer(); } }, arreter: function () { prise = false; amp = 0; },
      touche: function (k) { if (k === 'ArrowRight' || k === 'ArrowLeft') { s = Math.max(0.3, Math.min(1, s + (k === 'ArrowRight' ? -1 : 1) / 60)); lire1(); Z.vivre(); return true; } if (k === ' ' || k === 'Enter') { pincer(); return true; } return false; },
      vivre: function (dt) { t += dt; amp *= Math.exp(-dt * 1.3); if (amp < 0.02) amp = 0; return amp > 0; },
      peindre: function (g, W, H) {
        fond(g, W, H); var y = H * 0.42, x0 = 40, x1 = W - 40, L = x1 - x0, fx = x1 - s * L, h = Math.min(30, H * 0.09) * amp, bas = Math.min(H - 36, y + 74), k; etabli(g, W, bas); chevalet(g, x0, y, bas); chevalet(g, x1, y, bas);
        MAGIE.forEach(function (q) { var x = x1 - q[0] * L, f = vu[q[2]]; g.setLineDash([4, 6]); var et1 = q[2] === 'quart' ? 32 : 0; OT.trait([[x, y - 44 - et1], [x, bas - 4]], f ? '#2f9e58' : '#c9922a', 2.5); g.setLineDash([]); g.fillStyle = f ? '#2f9e58' : '#ffcf55'; OT.boite(x - 19, y - 72 - et1, 38, 27, 9); g.fill(); OT.mots(q[1], x, y - 58 - et1, 40, 17, f ? '#fff' : '#4a2a05'); });
        if (fx > x0 + 2) OT.trait([[x0, y], [fx, y]], 'rgba(122,45,28,.4)', 4); k = CALME ? 1 : Math.cos(TAU * t * 5 / Math.max(0.4, s)); courbe(g, [[fx, y]].concat([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15].map(function (i) { return [fx + s * L * i / 16, y - h * Math.sin(Math.PI * i / 16)]; }), [[x1, y]], [15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1].map(function (i) { return [fx + s * L * i / 16, y + h * Math.sin(Math.PI * i / 16)]; })), null, 0, 'rgba(255,190,70,' + 0.55 * amp + ')');
        courbe(g, [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16].map(function (i) { return [fx + s * L * i / 16, y + k * h * Math.sin(Math.PI * i / 16)]; }), '#7a2d1c', 5); if (s < 1) OT.doigt(fx, y, 22); else OT.mots('glisse le doigt ici', x0 + L * 0.2, y - 22, 150, 15, '#6b4d42');
        var by = Math.min(H - 14, bas + 44); if (by < H - 4) { g.fillStyle = 'rgba(122,45,28,.16)'; OT.boite(x0, by - 9, L, 14, 7); g.fill(); g.fillStyle = '#c8641f'; OT.boite(fx, by - 9, Math.max(14, s * L), 14, 7); g.fill(); }
      }
    });
  };
  A.tendre = function (a) {
    var RHO = 1140, LONG = 0.6, d = 0.7, T = 16, amp = 0, t = 0, vu = {}, der = 0, plus = 0;
    function f() { return F.corde(LONG, T, d, RHO); } function kilos() { return (T / 9.81).toFixed(1).replace('.', ','); }
    function pincer(fort) { var h = f(), juste = Math.abs(h - 220) < 1.6; if (juste) h = 220; amp = 1; S.jouer('guitare', 57, { hz: h, v: 0.8, voie: 0 }); lecture(Math.round(h) + ' Hz'); if (juste && !vu[d]) { vu[d] = 1; if (vu[0.7] && vu[1]) reussi(a, 950); else { S.bruit('oui'); dit(d < 1 ? sel(['Le la ! Maintenant, essaie avec la grosse corde.', 'Voilà le la, avec ' + kilos() + ' kilos. Même note avec la grosse corde : faudra-t-il tirer plus, ou moins ?']) : 'Le la ! Maintenant, essaie avec la corde fine.'); } } Z.vivre(); }
    function regler(v, sec) { T = v; Z.vivre(); lecture(Math.round(f()) + ' Hz'); var n = performance.now(); if (n - der > 190 || sec) { der = n; pincer(); } else { clearTimeout(plus); plus = apres(200, function () { pincer(); }); } }
    function corde(k) { d = k; choisi(k < 1 ? 'fine' : 'grosse'); pincer(); }
    outils([{ regle: 'Tendre', id: 'tension', min: 8, max: 90, pas: 0.2, v: T, f: regler }, { t: 'Corde fine', id: 'fine', p: true, f: function () { corde(0.7); } }, { t: 'Corde grosse', id: 'grosse', p: false, f: function () { corde(1); } }]); jeu = { etat: function () { return { T: T, d: d, f: f(), vu: vu }; } }; lecture(Math.round(f()) + ' Hz');
    Z.monterLibre({
      appuyer: function () { pincer(); }, bouger: function () { }, lacher: function () { }, arreter: function () { amp = 0; }, touche: function (k) { if (k !== ' ' && k !== 'Enter') return false; pincer(); return true; }, vivre: function (dt) { t += dt; amp *= Math.exp(-dt * 1.3); if (amp < 0.02) amp = 0; return amp > 0; },
      peindre: function (g, W, H) {
        fond(g, W, H); var y = Math.max(74, H * 0.3), x0 = 40, x1 = W - 92, bas = Math.min(H - 60, y + 66), e = d < 1 ? 3.5 : 8, h = Math.min(26, y * 0.3) * amp, k = CALME ? 1 : Math.cos(TAU * t * 4 * f() / 220), i, pts = [], fus = [], r = 20 + 1.4 * Math.sqrt(T) * Math.min(1, H / 330), juste = Math.abs(f() - 220) < 1.6;
        etabli(g, W - 60, bas); chevalet(g, x0, y, bas); chevalet(g, x1 - 16, y, bas); for (i = 0; i <= 20; i++) { var s = Math.sin(Math.PI * i / 20), x = x0 + (x1 - 16 - x0) * i / 20; pts.push([x, y + k * h * s]); fus.push([x, y - h * s]); } for (i = 20; i >= 0; i--) fus.push([x0 + (x1 - 16 - x0) * i / 20, y + h * Math.sin(Math.PI * i / 20)]); courbe(g, fus, null, 0, 'rgba(255,190,70,' + 0.5 * amp + ')');
        OT.trait([[x1 - 16, y], [x1 + 22, y - 1]], '#7a2d1c', e); g.strokeStyle = '#7a2d1c'; g.lineWidth = e; g.beginPath(); g.arc(x1 + 22, y + 21, 22, -Math.PI / 2, 0); g.lineTo(x1 + 44, bas + 8); g.stroke(); OT.rond(x1 + 22, y + 21, 18, '#8f9aa0'); OT.rond(x1 + 22, y + 21, 6, '#4b555a'); courbe(g, pts, '#7a2d1c', e);
        var py = Math.min(H - r * 1.9 - 4, bas + 8); g.fillStyle = '#4b555a'; g.beginPath(); g.moveTo(x1 + 44 - r * 0.7, py); g.lineTo(x1 + 44 + r * 0.7, py); g.lineTo(x1 + 44 + r, py + r * 1.8); g.lineTo(x1 + 44 - r, py + r * 1.8); g.closePath(); g.fill(); OT.mots(kilos() + ' kg', x1 + 44, py + r, r * 2, 14, '#fff');
        // le cadran : où est le la ?
        var cy = Math.min(H - 18, bas + 60), c0 = 24, c1 = W - 130, px = function (z) { return c0 + (c1 - c0) * Math.max(0, Math.min(1, Math.log(z / 80) / Math.log(400 / 80))); }; if (cy > bas + 30) { g.fillStyle = 'rgba(122,45,28,.18)'; OT.boite(c0, cy - 5, c1 - c0, 10, 5); g.fill(); g.fillStyle = '#2f9e58'; OT.boite(px(220) - 13, cy - 12, 26, 24, 8); g.fill(); OT.mots('la', px(220), cy, 30, 16, '#fff'); g.fillStyle = juste ? '#ffcf55' : '#c8641f'; g.beginPath(); g.moveTo(px(f()), cy - 13); g.lineTo(px(f()) - 9, cy - 28); g.lineTo(px(f()) + 9, cy - 28); g.closePath(); g.fill(); }
      }
    });
  };
  A.battre = function (a) {
    var diff = -6, r1 = null, r2 = null, t = 0, manche = 0, gagne = false;
    function met() { return Math.abs(diff) < 0.35 ? 0 : diff; }
    function lancer() { if (r1) return; r1 = S.archet('jumelle', 220); r2 = S.archet('jumelle', 220); if (r1) { r1.force(0.8); r2.force(0.8); r2.hauteur(220 + met()); } bouton(); Z.vivre(); }
    function arreter(v) { if (r1) { r1.stop(v); r2.stop(v); } r1 = r2 = null; bouton(); Z.vivre(); }
    function bouton() { var b = $('#jouer2'); if (b) { b.textContent = r1 ? 'Arrêter' : 'Frotter les deux'; b.setAttribute('aria-pressed', !!r1); } }
    function lire2() { var m = Math.abs(met()); lecture(grand ? (220 + met()).toFixed(1).replace('.', ',') + ' et 220 Hz : ' + (m ? m.toFixed(1).replace('.', ',') + ' battement' + (m >= 2 ? 's' : '') : 'plus de battement') : m > 3 ? 'wa wa wa wa' : m ? 'wa… wa…' : 'waaaaa !'); }
    function regler(v) { diff = v; if (!r1) lancer(); if (r2) r2.hauteur(220 + met()); lire2(); Z.vivre(); clearTimeout(jeu.k); if (!met() && !gagne) jeu.k = apres(900, function () { if (met() || gagne) return; manche++; if (manche < 2) { S.bruit('oui'); dit(sel(['D’accord ! Encore une fois : je la désaccorde.', 'D’accord ! Encore une fois, avec une corde trop tendue cette fois.'])); apres(1500, function () { diff = 5; $('#cheville').value = 5; if (r2) r2.hauteur(225); lire2(); Z.vivre(); }); } else { gagne = true; reussi(a, 700); apres(2600, function () { arreter(); }); } }); }
    outils([{ regle: 'Cheville', id: 'cheville', min: -8, max: 8, pas: 0.1, v: diff, f: regler }, { t: 'Frotter les deux', id: 'jouer2', p: false, f: function () { if (r1) arreter(); else lancer(); } }]); jeu = { etat: function () { return { diff: diff, manche: manche, joue: !!r1 }; }, stop: function () { arreter(true); } }; lire2();
    Z.monterLibre({
      appuyer: function () { if (r1) arreter(); else lancer(); }, bouger: function () { }, lacher: function () { }, arreter: function () { if (r1) { r1.stop(true); r2.stop(true); } r1 = r2 = null; bouton(); }, touche: function (k) { if (k !== ' ' && k !== 'Enter') return false; this.appuyer(); return true; }, vivre: function (dt) { t += dt; return !!r1; },
      peindre: function (g, W, H) {
        fond(g, W, H); var y = H * 0.24, bas = Math.min(H * 0.56, y + 110), x0 = 40, x1 = W - 60, m = met(), k, i, pts; etabli(g, W, bas); chevalet(g, x0, y, bas); chevalet(g, x1, y, bas);
        [0, 1].forEach(function (j) { var yy = y + j * 26, h = r1 ? 9 : 0; pts = []; for (i = 0; i <= 20; i++) pts.push([x0 + (x1 - x0) * i / 20, yy + (CALME ? 1 : Math.cos(TAU * (t * 6 + (j ? t * Math.min(3, Math.max(-3, m)) : 0)))) * h * Math.sin(Math.PI * i / 20)]); courbe(g, pts, j ? '#a8431f' : '#4a5f9a', 4.5); }); OT.trait([[x1, y], [W - 20, y]], '#4a5f9a', 4.5); OT.trait([[x1, y + 26], [W - 34, y + 26]], '#a8431f', 4.5);
        g.save(); g.translate(W - 26, y + 26); g.rotate(diff * 0.28); g.fillStyle = '#3a2014'; g.beginPath(); g.ellipse(0, 0, 22, 11, 0, 0, TAU); g.fill(); g.restore(); OT.rond(W - 26, y + 26, 6, '#d9b36a');
        // la somme des deux : là où elles vont ensemble, c'est fort ; là où elles se contrarient, on n'entend plus rien. Deux secondes, vraies.
        var hy = (bas + 34 + H) / 2, hh = Math.max(14, (H - bas - 50) / 2), g0 = 18, g1 = W - 18, h1 = [], h2 = []; if (H - bas > 60) { for (i = 0; i <= 160; i++) { var e = Math.abs(Math.cos(Math.PI * m * (i / 160 * 2 + (CALME ? 0 : t * 0.25)))); h1.push([g0 + (g1 - g0) * i / 160, hy - 2 - hh * e]); h2.unshift([g0 + (g1 - g0) * i / 160, hy + 2 + hh * e]); } courbe(g, h1.concat(h2), '#7d4a8f', 2, m ? 'rgba(160,100,180,.5)' : 'rgba(70,170,110,.55)'); }
      }
    });
  };
  A.caisse = function (a) {
    var q = 'nue', amp = 0, t = 0, vu = {}, NOMS = { nue: 'Sans', petite: 'Petite', grande: 'Grande' }, pas = { nue: 0.22, petite: 0.65, grande: 1 };
    function pincer() { amp = 1; t = 0; vu[q] = 1; S.jouer(q, 50, { v: 0.9, voie: 0 }); lecture('ré : 147 Hz'); if (vu.nue && vu.petite && vu.grande) reussi(a, 950); Z.vivre(); }
    outils(['nue', 'petite', 'grande'].map(function (k) { return { t: NOMS[k], id: k, p: k === q, f: function () { q = k; choisi(k); pincer(); } }; })); jeu = { etat: function () { return vu; } };
    Z.monterLibre({
      appuyer: pincer, bouger: function () { }, lacher: function () { }, arreter: function () { amp = 0; }, touche: function (k) { if (k !== ' ' && k !== 'Enter') return false; pincer(); return true; }, vivre: function (dt) { t += dt; amp *= Math.exp(-dt * (q === 'nue' ? 0.9 : 1.3)); if (amp < 0.02) amp = 0; return amp > 0; },
      peindre: function (g, W, H) {
        fond(g, W, H); var y = H * 0.44, l = Math.min(W - 70, 460), x0 = (W - l) / 2, x1 = x0 + l, bh = q === 'grande' ? Math.min(H * 0.36, 150) : Math.min(H * 0.2, 80), k = CALME ? 1 : Math.cos(TAU * t * 5), h = Math.min(18, H * 0.05) * amp, i, pts = [];
        for (i = 0; i < 6; i++) { var rr = CALME ? (i + 1) / 6 : (t * 0.7 + i / 6) % 1, ay = q === 'nue' ? y : y + 20; g.strokeStyle = 'rgba(70,95,154,' + (amp * pas[q] * (1 - rr) * 0.75) + ')'; g.lineWidth = 2 + 7 * pas[q]; g.beginPath(); g.ellipse(W / 2, ay, l * (0.2 + 0.55 * rr), H * (0.1 + 0.42 * rr), 0, Math.PI, TAU); g.stroke(); }
        if (q === 'nue') { etabli(g, W, y + 60); chevalet(g, x0 + 12, y, y + 60); chevalet(g, x1 - 12, y, y + 60); }
        else { var by = y + 20, bo = CALME ? 0 : Math.sin(TAU * t * 5) * 2.5 * amp; g.fillStyle = 'rgba(80,40,20,.22)'; OT.boite(x0 - 12, by + 8, l + 24, bh, 16); g.fill(); var d = g.createLinearGradient(0, by, 0, by + bh); d.addColorStop(0, '#eab976'); d.addColorStop(1, '#a8662a'); g.fillStyle = d; OT.boite(x0 - 16, by - bo, l + 32, bh + bo, 16); g.fill(); g.strokeStyle = '#6b3816'; g.lineWidth = 4; g.stroke(); OT.rond(W / 2, by + bh / 2, bh * 0.3, '#2a140c'); g.strokeStyle = '#f7dca4'; g.lineWidth = 5; g.stroke(); chevalet(g, x0 + 12, y, by - bo); chevalet(g, x1 - 12, y, by - bo); }
        for (i = 0; i <= 20; i++) pts.push([x0 + 12 + (l - 24) * i / 20, y + k * h * Math.sin(Math.PI * i / 20)]); courbe(g, pts, '#7a2d1c', 4.5);
      }
    });
  };
  A.maison = function (a) {
    var i = 0, DES = ['<rect x="30" y="70" width="140" height="70" rx="8" fill="#d99a52" stroke="#6b3816" stroke-width="4"/><path d="M42 82h116v46H42z" fill="#5a2f14"/>', '<path d="M16 88c60-8 110-8 168 0M16 104c60-8 110-8 168 0M16 120c60-8 110-8 168 0" fill="none" stroke="#c8382d" stroke-width="5"/>', '<path d="M52 72v68M148 72v68" stroke="#f2b632" stroke-width="10" stroke-linecap="round"/><path d="M52 140v7M148 140v7" stroke="#5a2f14" stroke-width="6" stroke-linecap="round"/>', '<circle cx="100" cy="98" r="15" fill="#f7c59b" stroke="#7a4227" stroke-width="3"/><path d="M100 58v24" stroke="#7a4227" stroke-width="3" stroke-dasharray="4 5"/>'];
    function dessin() { if (i === 5) return '<svg viewBox="0 0 200 170" aria-hidden="true"><rect x="8" y="112" width="184" height="18" rx="5" fill="#c08a4c" stroke="#6b3816" stroke-width="3"/><path d="M26 112V84M174 112V84" stroke="#8f9aa0" stroke-width="6" stroke-linecap="round"/><path d="M26 87h148" stroke="#3b7fc4" stroke-width="3"/><path d="M80 112l7-24h28l7 24z" fill="#fff" stroke="#8a8f9c" stroke-width="3"/><path d="M84 101h34" stroke="#e76f51" stroke-width="7"/></svg>'; return '<svg viewBox="0 0 200 170" aria-hidden="true">' + DES.slice(0, Math.min(4, i + 1)).join('') + (i === 0 ? '<path d="M40 40c20-16 40 12 60 0s40 12 60 0" fill="none" stroke="#c8382d" stroke-width="5"/><path d="M40 24h120" stroke="#f2b632" stroke-width="8" stroke-linecap="round"/>' : '') + '</svg>'; }
    function page() { var q = C.MAISON[i]; $('#livre').innerHTML = '<div class="dessin">' + dessin() + '</div><h2>' + (i + 1) + '. ' + esc(q.t) + '</h2><p>' + esc(sel(q.d)) + '</p>' + (i === 4 ? '<p><a class="gros" href="../partitions/">Ouvrir le piano du site</a></p>' : ''); $('#livre').scrollTop = 0; if (i) dit(sel(q.d), grand); else dit(sel(a.dit) + ' Il faut : ' + sel(q.d).charAt(0).toLowerCase() + sel(q.d).slice(1), grand); $('#bulle').textContent = insec(i ? q.t : sel(a.dit)); phrase = sel(q.d);
      outils([i ? { t: 'Avant', id: 'avant', f: function () { i--; page(); } } : null, i < C.MAISON.length - 1 ? { t: 'Après', un: true, id: 'apres', f: function () { i++; page(); } } : { t: 'Je l’ai fait !', un: true, id: 'jelaifait', f: function (b) { b.disabled = true; reussi(a, 100); } }]); }
    jeu = { etat: function () { return i; } }; page();
  };

  /* ---------- où l'on est ---------- */
  function route() { var h = location.hash.slice(1); if (/^atelier/.test(h)) atelier(h.slice(8) || (C.ACTES.filter(function (a) { return !etoiles['cordes-atelier-' + a.id]; })[0] || C.ACTES[0]).id); else if (h === 'oreille') oreille(); else if (C.un(h)) instrument(h); else accueil(); }
  document.body.insertAdjacentHTML('beforeend', D.defs()); window.addEventListener('hashchange', route); route();
  window.CordesPage = { scene: Z, etat: function () { return { ou: ou, onglet: onglet, ins: ins && ins.id, jeu: jeu && jeu.etat ? jeu.etat() : null }; } };      // pour le robot
})();
