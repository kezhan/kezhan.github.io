/* L'atelier du robot : l'accueil, les défis, le montage du robot, l'essai libre. Prévoir du doigt, lancer, comparer, chercher l'erreur, changer un seul réglage, relancer.
 * Gardé sur l'appareil : atelier-robot-v1 { 4: { défi: 1 }, 7: { défi: 1 } } (joueurs.js en fait des points, selon la série) ; atelier-robot-v1-journal { muet, n: niveau sans joueur, libre: { robot, prog, sol } }.
 * Tout est ouvert. La carte qui brille suit le niveau (Joueurs.difficulte), jamais affiché. Ce que dit Rivet est toujours écrit dans sa bulle. */
(function () {
  'use strict';
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and inks follow the age
  var S = window.Sim, P = window.Py, X = window.Defis, D = window.Dessins, V = window.Vue, E = window.Editeur, N = window.Son, J = window.Joueurs, CLE = 'atelier-robot-v1', JOURNAL = CLE + '-journal';
  var $ = function (s, z) { return (z || document).querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { 4: {}, 7: {} }, lu = lire(CLE), jl = lire(JOURNAL), carnet = { muet: jl.muet === true, n: jl.n > 0 && jl.n < 20 ? +jl.n : 4.5, libre: jl.libre && typeof jl.libre === 'object' ? jl.libre : null };
  X.liste.forEach(function (d) { if (lu[d.serie] && lu[d.serie][d.id] === 1) memo[d.serie][d.id] = 1; }); N.muet = carnet.muet; function faite(d) { return !!memo[d.serie][d.id]; }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  document.body.insertAdjacentHTML('afterbegin', D.defs());

  /* ---------- le niveau ---------- */
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === null || n === undefined ? carnet.n : n; }
  function conseil() { var n = niveau(), l = X.ordre.filter(function (d) { return !faite(d); }); return l.filter(function (d) { return d.niv >= n - 1.6; })[0] || l[l.length - 1] || null; }

  /* ---------- Rivet parle ---------- */
  var dernier = '', visage = '';
  function dit(t, h, court) { if (!court) { dernier = t; $('#bulle').textContent = insec(t); } tete(h || 'content'); N.dire(t); }
  function tete(h) { var r = robot || X.PETIT, c = h + JSON.stringify(r); if (c !== visage) { visage = c; $('#ami').innerHTML = D.ami(r, h); } }
  $('#redire').onclick = function () { N.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', N.muet); $('#son').setAttribute('aria-label', N.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { N.muet = carnet.muet = !N.muet; if (N.muet) N.taire(); garder(JOURNAL, carnet); boutonSon(); };

  /* ---------- l'accueil ---------- */
  function accueil() {
    quitter(); robot = null; var ici = conseil(), fait = X.liste.filter(faite).length; document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#jeu').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'L’atelier du robot'; if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    $('#accueil').innerHTML = X.ateliers.map(function (a) { return '<div class="partie" style="--ton:' + a.ton + '"><h2>' + a.nom + '</h2><div class="cartes">' + a.defis.map(function (d) { return '<button type="button" class="carte' + (d === ici ? ' ici' : '') + '" data-va="' + d.id + '">' + D.vignette(d) + '<b>' + insec(d.nom) + '</b>' + (faite(d) ? '<span class="etoile" role="img" aria-label="Réussi"></span>' : '') + '</button>'; }).join('') + '</div></div>'; }).join('') +
      '<div class="partie large" style="--ton:#1c8f8a"><h2>À toi !</h2><div class="cartes"><button type="button" class="carte" data-va="libre"><span class="grandami">' + D.ami({ d: 8, e: 16, couleur: true, distance: true, contact: true }, 'bravo') + '</span><b>Mon robot, mon programme</b></button><a class="carte" id="versfiches" href="fiches.html"><span class="grandami">' + feuilles() + '</span><b>Des défis pour ton vrai robot</b></a></div></div>';
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); scrollTo(0, 0);
    dit(!ici ? 'Tu as réussi tous les défis ! Refais ceux que tu veux, ou invente ton propre programme.' : fait ? 'Te revoilà ! La carte qui brille est pour toi, mais tu peux choisir celle que tu veux.' : 'Bonjour, je suis Rivet, le robot à deux moteurs ! Touche la carte qui brille, et on roule.', 'bravo');
  }
  function feuilles() { return '<svg viewBox="0 0 120 116" aria-hidden="true"><rect x="34" y="16" width="62" height="86" rx="6" fill="#d5e9ec" stroke="#2d2a45" stroke-width="3" transform="rotate(9 65 59)"/><rect x="24" y="14" width="62" height="86" rx="6" fill="#fff" stroke="#2d2a45" stroke-width="3"/><path d="M34 30h30M34 42h42" stroke="#9fb0c8" stroke-width="5" stroke-linecap="round"/><path d="M36 86v-16h16v-14h20" fill="none" stroke="#7a4fd6" stroke-width="5" stroke-dasharray="7 6" stroke-linecap="round"/><path d="M35 86h.1" stroke="#ff8a2a" stroke-width="12" stroke-linecap="round"/></svg>'; }
  $('#maison').onclick = accueil;

  /* ---------- un défi ---------- */
  var d = null, robot = null, prog = [], sens = 0, monde = 0, essai = 0, tours = 0, rates = 0, indices = 0, demande = false, phase = '', touche = null, repondu = false, attend = 0, libre = null, SOLS = null;
  function quitter() { attend++; N.taire(); V.arreter(); d = null; phase = ''; $('#feuille').hidden = $('#montage').hidden = true; $('#feuille').innerHTML = $('#montage').innerHTML = ''; }
  function bientot(ms, f) { var k = ++attend; setTimeout(function () { if (k === attend) f(); }, /[?&]presse/.test(location.search) ? 5 : ms); }
  function mots(t) { return sens ? X.miroirMots(t) : t; }
  function tapis() { if (d.libre) return SOLS[libre.sol].t; var t = X.tapisDe(d, d.genre === 'prevoir' ? essai : monde); return sens ? X.miroirTapis(t) : t; }
  function oriente(p) { return P.numeroter(sens ? P.miroir(p) : p); }
  function ecran(id, nom, ton) { document.body.className = 'cahier e-jeu'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', ton); $('#accueil').hidden = true; $('#jeu').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(nom); $('#question').hidden = true; $('#prog').hidden = false; history.replaceState(null, '', '#' + id); scrollTo(0, 0); }
  function ouvrir(id) {
    if (id === 'libre') return essaiLibre(); var y = X.une(id); if (!y) return accueil(); quitter(); d = y; sens = faite(d) && d.genre !== 'prevoir' ? Math.random() < 0.5 ? 1 : 0 : 0; monde = tours = rates = indices = 0; essai = faite(d) && d.essais ? Math.floor(Math.random() * d.essais.length) : 0; demande = repondu = false; touche = null; robot = Object.assign({}, d.robot); V.vitesse = 1;
    ecran(id, d.nom, d.atelier.ton); poser(); dit(mots(d.dit)); if (d.genre === 'prevoir') V.inviter();
  }
  function poser() { prog = oriente(d.genre === 'prevoir' ? d.essais[essai] : d.prog || []); tableau(); ouvrirCode(); phase = 'edit'; actions(); }
  function tableau() { V.ferme = false; V.montrer(tapis(), robot, { pas: !!d.simple, base: d.robot }); }
  function manque(q) { return !robot[q]; }
  function ouvrirCode() {
    var lit = d.genre === 'prevoir' || d.genre === 'monter', def = { J: d.jk || question(), I: d.ik || question(), Q: d.qk || question(), sansSinon: d.sans === 's' };
    E.ouvrir({ prog: prog, cmd: (d.cmd || []).map(function (c) { return sens && d.cmd.indexOf('G') < 0 && c === 'D' ? 'G' : sens && d.cmd.indexOf('D') < 0 && c === 'G' ? 'D' : c; }), max: d.max || 0, fixe: !!d.fixe || lit, simple: !!d.simple, fige: lit, robot: function () { return robot; }, defauts: def, bruit: N.bruit, dire: function (t, court) { dit(t, 'content', court); },
      permis: function (id, quoi) {
        if (phase !== 'edit') return false; if (d.monte && manque(d.monte)) { N.bruit('non'); dit(besoin(d.monte), 'oups'); cligner('#cle'); return false; } var b = quoi === 'pose' && E ? id : id; if (d.genre !== 'reparer') return true;
        if (!repondu && !tours) { dit('Lance-moi d’abord sans rien changer, pour voir l’erreur.'); cligner('#partir'); N.bruit('non'); return false; } if (touche !== null && touche !== b) { dit('Un seul réglage à la fois ! Essaie d’abord celui que tu as changé : touche Partir.', 'oups'); cligner('#partir'); N.bruit('non'); return false; } return true;
      },
      change: function (id) { touche = id; oublier(); if (d.libre) sauver(); actions(); } });
  }
  function question() { return robot.couleur ? { q: 'couleur', v: 'noir' } : robot.distance ? { q: 'distance', op: '<', v: 10 } : robot.contact ? { q: 'contact' } : { q: 'couleur', v: 'noir' }; }
  function besoin(q) { return { couleur: 'Je ne vois pas les couleurs ! Touche la clé, et monte mon œil.', distance: 'Je ne sens pas les murs ! Touche la clé, et monte mon sonar.', contact: 'Il me faut un pare-chocs. Touche la clé.' }[q]; }
  function oublier() { V.guide(null); V.aDepart(); }
  function cligner(q) { var b = $(q); if (!b) return; b.classList.remove('cligne'); void b.offsetWidth; b.classList.add('cligne'); }

  /* ---------- la rangée du bas ---------- */
  var I = {
    aide: '<path d="M9 18h6M10 21h4M12 3a6 6 0 0 0-3.500 10.900V16h7v-2.100A6 6 0 0 0 12 3z"/>', cle: '<path d="M14.500 6.500a4.500 4.500 0 0 0-6 5.700L3.500 17.200a2.300 2.300 0 0 0 3.300 3.300l5-5a4.500 4.500 0 0 0 5.700-6l-2.700 2.700-2.800-.8-.8-2.800z"/>', gomme: '<path d="M4 15.500L13.500 6l6 6-7.500 7.500H8zM9 10.500l6 6M12 19.500h8"/>', tout: '<path d="M5 12a7 7 0 1 0 2.300-5.200M7.500 3v4.200h4.200"/>',
    partir: '<path d="M7 4.500l12 7.500-12 7.500z" fill="currentColor"/>', stop: '<path d="M6.500 6.500h11v11h-11z" fill="currentColor"/>', suite: '<path d="M4 12h15M13 5.500l6.500 6.500-6.500 6.500"/>', sol: '<path d="M4 6l5-2 6 2 5-2v14l-5 2-6-2-5 2zM9 4v14M15 6v14"/>'
  };
  function act(id, cl, dessin, nom, texte, f) { var b = document.createElement('button'); b.type = 'button'; b.id = id; b.className = cl; b.setAttribute('aria-label', nom); b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true">' + dessin + '</svg>' + (texte ? '<span>' + texte + '</span>' : ''); b.onclick = f; $('#actions').appendChild(b); return b; }
  function actions() {
    var z = $('#actions'); z.innerHTML = ''; if (!d) return;
    if (phase === 'roule') { act('vitesse', 'rond2', '', 'Changer la vitesse', '', function () { V.vitesse = V.vitesse === 1 ? 3 : V.vitesse === 3 ? 0.4 : 1; montreVitesse(); }); montreVitesse(); act('stop', 'partir arret', I.stop, 'Arrêter', 'Stop', arret); return; }
    if (phase === 'gagne') { act('terminer', 'partir', I.suite, 'La suite', 'La suite', fin).focus({ preventScroll: true }); return; }
    if (phase === 'encore') { act('encore2', 'partir', I.suite, 'Un autre programme', 'Un autre', function () { essai = (essai + 1) % d.essais.length; poser(); dit('Voici un autre programme. Montre mon chemin avec ton doigt.'); }).focus({ preventScroll: true }); return; }
    if (!d.libre) act('aide', 'rond2 jaune', I.aide, 'Un indice', '', aider); if (d.libre) act('sol', 'rond2', I.sol, 'Changer de tapis', '', changerSol); if (d.regle || d.monte || d.libre) act('cle', 'rond2', I.cle, 'Monter le robot', '', monter); act('gomme', 'rond2', I.gomme, 'Effacer mon trait', '', function () { V.effacerDoigt(); V.inviter(); N.bruit('enleve'); });
    if ((d.cmd || d.libre) && d.genre !== 'monter') act('tout', 'rond2', I.tout, d.prog ? 'Remettre le programme du départ' : 'Enlever tous les blocs', '', function () { touche = null; prog = oriente(d.prog || []); if (d.genre === 'reparer') robot = Object.assign({}, d.robot); oublier(); if (d.libre) sauver(); tableauGarde(); ouvrirCode(); actions(); N.bruit('enleve'); });
    act('partir', 'partir', I.partir, 'Partir', 'Partir', partir);
  }
  function montreVitesse() { var b = $('#vitesse'); b.innerHTML = '<b>' + (V.vitesse === 1 ? '× 1' : V.vitesse === 3 ? '× 3' : 'lent') + '</b>'; }
  function tableauGarde() { V.robot(robot); }
  V.trace = function (l) { if (!d || phase !== 'edit' || l < 6) return; N.bruit('pose'); $('#dessus').innerHTML = ''; cligner('#partir'); };

  /* ---------- partir ---------- */
  function partir() {
    if (phase !== 'edit') return; if (d.monte && manque(d.monte)) { dit(besoin(d.monte), 'oups'); return cligner('#cle'); } if (!prog.length) { dit('Je n’ai pas encore d’ordres. Touche un bloc en couleur pour le poser.', 'oups'); return N.bruit('non'); }
    var trait = V.doigt().length > 1 && S.longueur(V.doigt()) > 6; if (!trait && !d.libre && (d.genre === 'prevoir' || !demande)) { demande = true; V.inviter(); N.bruit('non'); return dit(d.genre === 'prevoir' ? 'Montre d’abord mon chemin : pars de moi, et glisse ton doigt sur le tapis.' : 'Avant de partir : où vais-je aller ? Montre-le avec ton doigt. Puis touche Partir.'); }
    demande = true; phase = 'roule'; tours++; attend++; V.ferme = true; E.figer(true); actions(); tete('content'); N.taire(); N.bruit('machine'); V.lancer(prog, E.allumer, arrive);
  }
  function arret() { V.arreter(); N.taire(); phase = 'edit'; V.ferme = false; E.figer(figeable()); V.aDepart(); actions(); }
  function figeable() { return d.genre === 'prevoir' || d.genre === 'monter'; }
  function cm(v) { v = Math.round(v); return v + (v > 1 ? ' centimètres' : ' centimètre'); }
  function arrive(r) {
    var doigt = V.doigt(), a = doigt.length > 1 && S.longueur(doigt) > 6, c = a ? S.comparer(doigt, r.chemin, Math.min(d.tapis.l, d.tapis.h * 1.5)) : null; E.allumer(null); V.ferme = false; touche = null;
    if (c && !c.ok) V.loupe(c.ou);
    if (d.libre) { phase = 'edit'; E.figer(false); actions(); return dit(({ choc: 'Boum, un mur ! ', sorti: 'Je suis sorti du tapis. ', temps: 'Je pourrais rouler toujours ! ', bloque: 'Je pousse le mur, et rien ne bouge. ' }[r.fin] || 'Programme fini. ') + (c ? c.ok ? 'Ton doigt avait vu juste.' : 'Ton trait et le mien se séparent au rond rouge.' : 'La prochaine fois, montre-moi le chemin avant de partir.'), r.fin === 'choc' ? 'oups' : 'content'); }
    if (d.genre === 'prevoir') { if (c.ok) return gagner('Ton doigt et mes roues ont fait le même chemin !'); rates++; phase = 'encore'; actions(); N.bruit('non'); return dit('Regarde le trait orange : c’est mon vrai chemin. Nos traits se séparent au rond rouge.', 'oups'); }
    if (r.gagne) {
      var N_ = (d.autres || []).length + 1; for (var i = 1; i < N_; i++) { var t = X.tapisDe(d, (monde + i) % N_), q; if (sens) t = X.miroirTapis(t); q = S.executer(robot, t, prog); if (!q.gagne) { rates++; N.bruit('non'); phase = 'edit'; E.figer(figeable()); actions(); dit('Ici, ça marche ! Mais regarde : tout a changé de place. Ton programme marche-t-il encore ? Touche Partir.'); var k = (monde + i) % N_; bientot(1700, function () { monde = k; tableau(); }); return; } }
      return gagner((c && c.ok ? 'Arrivé, et ton doigt avait raison !' : 'Je suis arrivé !') + (N_ > 1 ? ' Et ça marche encore quand tout change de place.' : ''));
    }
    rates++; N.bruit('non'); phase = 'edit'; if (d.genre === 'reparer' && !repondu) return pourquoi(); E.figer(figeable()); actions(); var ca = S.cause(r, tapis()); E.signaler(ca === 'court' || ca === 'loin' || ca === 'etoile' ? null : r.bloc); dit(raconte(r, ca), 'oups'); if (d.genre === 'monter') cligner('#cle');
  }
  function raconte(r, c) {
    var b = tapis().but, dist = b ? Math.hypot(b[0] - r.x, b[1] - r.y) : 0, n = dist / S.tour(robot), tour = Math.round(n * 2) / 2;
    var combien = d.simple ? '' : ' de ' + cm(dist) + (tour >= 0.5 ? ', soit environ ' + P.virgule(tour) + (tour < 2 ? ' tour de roue' : ' tours de roue') : '');
    var t = { choc: 'Boum ! Regarde quel bloc m’a envoyé là.', sorti: 'Je suis sorti du tapis. Regarde l’endroit où mon chemin devient faux.', temps: 'Je roule, je roule, et je n’arrive jamais. Regarde mon chemin orange.', bloque: 'Je pousse le mur, et mes roues tournent pour rien.', etoile: 'Me voilà au garage, mais il manque une étoile.', court: 'Trop court ! Je m’arrête trop tôt' + combien + '.', loin: 'Trop loin ! J’ai dépassé le garage' + combien + '.', cote: 'Je ne suis pas au bon endroit. Cherche où mon chemin quitte le bon.' }[c];
    if (d.genre === 'monter') return t + ' Le programme ne change pas : change mes roues avec la clé.'; return t + (d.simple || rates > 2 ? ' Que changes-tu en premier ?' : ' Que changes-tu en premier ? Un seul réglage, puis relance-moi.');
  }

  /* ---------- la question de l'ingénieur ---------- */
  function pourquoi() {
    var q = d.pourquoi, z = $('#question'), l = q.r.map(function (r, i) { return { r: r, bon: i === 0, t: Math.random() }; }).sort(function (a, b) { return a.t - b.t; }); $('#prog').hidden = $('#outils').hidden = true; $('#actions').innerHTML = ''; z.hidden = false; phase = 'question';
    z.innerHTML = '<h2>' + insec(mots(q.q)) + '</h2>'; l.forEach(function (x) {
      var b = document.createElement('button'); b.type = 'button'; b.className = 'reponse'; b.dataset.bon = x.bon ? 1 : 0; b.innerHTML = '<span class="pic">' + D.icone({ t: x.r[1], c: 'D', k: { q: 'distance' } }) + '</span><span>' + insec(mots(x.r[0])) + '</span>'; z.appendChild(b);
      b.onclick = function () { if (b.disabled) return; if (!x.bon) { b.disabled = true; b.classList.add('faux'); indices++; N.bruit('non'); return dit(mots(x.r[2]), 'oups'); } repondu = true; N.bruit('droit'); z.hidden = true; $('#prog').hidden = false; phase = 'edit'; V.aDepart(); E.figer(false); actions(); dit(mots(x.r[2]) + ' Que changes-tu en premier ? Un seul réglage à la fois.', 'bravo'); if (d.solRobot) cligner('#cle'); };
    });
    var j = l.map(function (x) { return mots(x.r[0]); }); dit(mots(q.q) + ' ' + j[0] + ' ? ' + j[1] + ' ? Ou bien : ' + j[2].charAt(0).toLowerCase() + j[2].slice(1) + ' ?', 'oups');
  }

  /* ---------- l'indice : d'abord des mots, puis le bon chemin en vert ---------- */
  function aider() {
    indices++; if (indices % 2 === 1 || d.genre === 'prevoir') return dit(mots(d.aide)); var r = Object.assign({}, robot, d.solRobot); if (d.monte) r[d.monte] = true; V.guide(S.executer(r, tapis(), oriente(d.sol)).chemin); dit('Les points verts montrent un bon chemin. Quels ordres le suivent ?');
  }

  /* ---------- monter le robot ---------- */
  var PIECES = [
    { k: 'd', nom: 'Les roues', l: [[4, 'Petites', 'Petites roues, larges de 4 centimètres'], [8, 'Grandes', 'Grandes roues, larges de 8 centimètres']] }, { k: 'e', nom: 'L’écart entre les roues', l: [[12, 'Étroit', 'Roues à 12 centimètres l’une de l’autre'], [16, 'Large', 'Roues à 16 centimètres l’une de l’autre']] },
    { k: 'capteurs', nom: 'Les capteurs', l: [['couleur', 'Œil', 'Un œil qui voit la couleur du sol'], ['distance', 'Sonar', 'Un sonar qui mesure la distance du mur'], ['contact', 'Pare-chocs', 'Un pare-chocs qui sent les murs']] }];
  function permise(k, v) { return d.libre || (d.regle || []).indexOf(k) >= 0 || k === 'capteurs' && d.monte === v; }
  function monter() {
    if (phase !== 'edit') return; var z = $('#montage'); z.hidden = false; dessinerMontage(); dit(d.monte ? 'Quel capteur me faut-il ? Touche-le pour le monter.' : 'Voici mes pièces. La règle montre jusqu’où va ma roue en un tour.', 'content');
  }
  function dessinerMontage() {
    var z = $('#montage'), l = PIECES.filter(function (p) { return p.l.some(function (v) { return permise(p.k, v[0]); }); });
    z.innerHTML = '<div class="carton atelier"><div class="etabli"><div class="modele">' + D.ami(robot, 'content') + '</div><div class="ruler">' + D.deroule(robot, 34) + '</div></div><div class="pieces">' + l.map(function (p) { return '<h3>' + p.nom + '</h3><div class="rangee">' + p.l.filter(function (v) { return permise(p.k, v[0]); }).map(function (v) { var mis = p.k === 'capteurs' ? robot[v[0]] : robot[p.k] === v[0]; return '<button type="button" class="piece' + (mis ? ' vu' : '') + '" data-k="' + p.k + '" data-v="' + v[0] + '" aria-pressed="' + !!mis + '" aria-label="' + v[2] + '">' + piece(p.k, v[0]) + '<span>' + v[1] + '</span></button>'; }).join('') + '</div>'; }).join('') + '<button type="button" class="partir" id="monte">C’est monté</button></div></div>';
    qsa('.piece', z).forEach(function (b) { b.onclick = function () { var k = b.dataset.k, v = b.dataset.v, c = 'r-' + k; if (d.genre === 'reparer') { if (!tours) { return dit('Lance-moi d’abord sans rien changer, pour voir l’erreur.'); } if (touche !== null && touche !== c) return dit('Un seul réglage à la fois ! Essaie d’abord celui que tu as changé.', 'oups'); } if (k === 'capteurs') robot[v] = !robot[v]; else robot[k] = +v; touche = c; N.bruit('pose'); dessinerMontage(); dit(b.getAttribute('aria-label') + (k === 'd' ? ' : un tour fait ' + String(Math.round(S.tour(robot) * 10) / 10).replace('.', ',') + ' centimètres.' : k === 'capteurs' && !robot[v] ? ' : démonté.' : '.')); var n = $('.piece[data-k="' + k + '"][data-v="' + v + '"]'); if (n) n.focus({ preventScroll: true }); }; });
    $('#monte').onclick = function () { z.hidden = true; z.innerHTML = ''; V.guide(null); V.robot(robot); if (d.libre) sauver(); ouvrirCode(); actions(); dit(d.genre === 'monter' ? 'Me voilà prêt ! Montre où je vais aller, puis touche Partir.' : d.monte && !manque(d.monte) ? 'Maintenant, je sens ce qui se passe ! Pose le bloc, puis touche Partir.' : 'Me voilà prêt !'); };
  }
  function piece(k, v) {
    if (k === 'd') return '<svg viewBox="0 0 60 50" aria-hidden="true"><circle cx="30" cy="' + (46 - v * 2.7) + '" r="' + v * 2.7 + '" fill="#2b2937"/><circle cx="30" cy="' + (46 - v * 2.7) + '" r="' + v * 1.4 + '" fill="#ffd257"/></svg>';
    if (k === 'e') { var x = v * 1.5; return '<svg viewBox="0 0 60 50" aria-hidden="true"><path d="M' + (30 - x) + ' 25H' + (30 + x) + '" stroke="#8b8fa8" stroke-width="5"/><rect x="' + (26 - x) + '" y="11" width="8" height="28" rx="3" fill="#2b2937"/><rect x="' + (26 + x) + '" y="11" width="8" height="28" rx="3" fill="#2b2937"/><path d="M' + (36 - x) + ' 44H' + (24 + x) + '" stroke="#ff8a2a" stroke-width="3" stroke-linecap="round"/></svg>'; }
    return '<span class="cap f-capteur">' + D.capteur({ q: v, v: 'rouge' }) + '</span>';
  }

  /* ---------- l'essai libre ---------- */
  function sols() { return [{ nom: 'Le grand tapis', t: { l: 120, h: 80, depart: [20, 40, 0], but: null } }, { nom: 'La piste', t: { l: 120, h: 80, depart: [36, 14, 0], but: null, ligne: X.trace(36, 14, 0, [[46], [22, 180], [46], [22, 180]]) } }, { nom: 'Les couleurs', t: { l: 120, h: 80, depart: [16, 40, 0], but: null, zones: [[44, 8, 12, 64, 'rouge'], [82, 8, 12, 64, 'vert']], plots: [[69, 40, 4]] } }, { nom: 'Le labyrinthe', t: X.une('lab-3').tapis }]; }
  function essaiLibre() {
    quitter(); SOLS = SOLS || sols(); var g = carnet.libre || {}, r = g.robot || {}; libre = { sol: SOLS[g.sol] ? +g.sol : 0 }; robot = { d: r.d === 8 ? 8 : 4, e: r.e === 16 ? 16 : 12, couleur: r.couleur === true, distance: r.distance === true, contact: r.contact === true }; sens = 0; tours = rates = 0; touche = null; demande = true;
    d = { id: 'libre', libre: true, genre: 'libre', cmd: ['A', 'R', 'G', 'D', 'P', 'M', 'W', 'S', 'B', 'T'], max: 30, robot: robot, tapis: SOLS[libre.sol].t }; prog = []; try { if (g.prog) { var p = P.numeroter(g.prog); P.parcourir(p, function (b) { if (/undefined|NaN/.test(P.mots(b))) throw 0; }); P.texte(p); prog = p; } } catch (e) { prog = []; }
    ecran('libre', 'Mon robot', '#1c8f8a'); capteursLibres(); tableau(); ouvrirCode(); phase = 'edit'; actions(); dit('Monte ton robot avec la clé, choisis un tapis, et invente ton programme. Je fais tout ce que tu écris !');
  }
  function capteursLibres() { d.cmd = ['A', 'R', 'G', 'D', 'P', 'M', 'W', 'S', 'B', 'T'].concat(robot.couleur || robot.distance || robot.contact ? ['J', 'Q', 'I'] : []); }
  function changerSol() { if (phase !== 'edit') return; libre.sol = (libre.sol + 1) % SOLS.length; d.tapis = SOLS[libre.sol].t; tableau(); sauver(); N.bruit('pose'); dit(SOLS[libre.sol].nom + '.'); }
  function sauver() { capteursLibres(); carnet.libre = { robot: robot, sol: libre.sol, prog: P.copie(prog) }; garder(JOURNAL, carnet); }

  /* ---------- gagné ---------- */
  function gagner(t) {
    phase = 'gagne'; V.ferme = true; var net = rates + (indices > 1 ? 1 : 0) <= (d.genre === 'reparer' || d.genre === 'monter' ? 1 : 0); if (J && J.resultat) try { J.resultat(net); } catch (x) { /* sans joueur */ } carnet.n = Math.max(3.5, Math.min(14, carnet.n + (net ? 0.35 : 0))); garder(JOURNAL, carnet);
    if (!faite(d)) { memo[d.serie][d.id] = 1; garder(CLE, memo); } else if (J && J.mission) try { J.mission(false, d.serie); } catch (x) { /* sans joueur */ } $('#scene').classList.remove('gagne'); void $('#scene').offsetWidth; $('#scene').classList.add('gagne'); N.bruit('juste'); actions(); dit(t + ' Touche La suite.', 'bravo');
  }
  function fin() {
    var y = d, F = $('#feuille'), l = y.atelier.defis, apres = l[l.indexOf(y) + 1], suite = apres && !faite(apres) && apres.niv <= niveau() + 1.5 ? apres : conseil(); F.hidden = false;
    var liens = { pas: ['../jeu-robot/', 'Le robot explorateur'], roues: ['../jeu-engrenages/', 'L’atelier des engrenages'], moteurs: ['../jeu-circuits/', 'L’atelier des guirlandes'], boucles: ['../jeu-formes/', 'L’atelier des formes'], capteurs: ['../jeu-robot/', 'Le robot explorateur'], ligne: ['../jeu-3d-cubes/', 'Les cubes de l’architecte'], laby: ['../jeu-tresor/', 'La carte au trésor'] }[y.atelier.id];
    F.innerHTML = '<div class="carton"><div class="haut">' + D.ami(robot, 'bravo') + '<h2>Bravo !</h2></div><p class="idee">' + insec(y.idee) + '</p><p class="loin" hidden>' + insec(y.loin) + '</p><div class="rang2" id="fbs"></div><div class="liens">' + (y.fiche ? '<a href="fiches.html#fiche-' + y.fiche + '">Avec un vrai robot</a>' : '') + '<a href="' + liens[0] + '">' + liens[1] + '</a></div></div>';
    function b(id, cl, t, f) { var x = document.createElement('button'); x.type = 'button'; x.id = id; x.className = 'gros ' + cl; x.textContent = t; x.onclick = f; $('#fbs').appendChild(x); return x; }
    var a = b('suite', 'un', suite ? 'Continuer' : 'Les défis', function () { if (suite) ouvrir(suite.id); else accueil(); }), p = b('plusloin', '', 'Plus loin', function () { $('.loin').hidden = false; p.hidden = true; dernier = y.loin; N.dire(y.loin); }); b('encore', '', 'Encore', function () { ouvrir(y.id); }); b('reecouter', '', 'Réécouter', function () { N.dire(dernier); }); a.focus({ preventScroll: true });
    dernier = 'Bravo ! ' + y.idee + ' Touche ' + (suite ? 'Continuer' : 'Les défis') + '.'; N.dire(dernier);
  }

  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!d || d.id !== i)) ouvrir(i); });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && !$('#montage').hidden) $('#monte').click(); });
  window.Jeu = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: d && d.id, phase: phase, prog: P.copie(prog), robot: Object.assign({}, robot), sens: sens, monde: monde, essai: essai, rates: rates, tours: tours, touche: touche, place: null, faits: X.liste.filter(faite).map(function (x) { return x.id; }) }; }, attendu: function () { return { sol: d.sol ? sens ? P.miroir(d.sol) : d.sol : null, robot: Object.assign({}, robot, d.solRobot, d.monte ? JSON.parse('{"' + d.monte + '":true}') : {}), chemin: S.executer(robot, tapis(), prog).chemin }; } };
  var h = location.hash.slice(1); if (h === 'libre' || X.une(h)) ouvrir(h); else accueil();
})();
