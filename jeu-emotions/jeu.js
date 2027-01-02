/* Le pays des émotions — le jeu.
   Dix façons de jouer servent aux vingt missions : trouver qui ressent quoi, fabriquer un visage, deviner après une petite
   scène, respirer avec la fleur, mesurer au thermomètre, chercher le besoin, les bonnes idées, les mots pour le dire.
   Une réponse inattendue n'est jamais punie : elle ouvre une explication, et on continue.
   Rien ne sort de l'appareil : seules les missions réussies et le réglage du son sont gardés dans le navigateur. */
(function () {
'use strict';
var P = window.Persos, D = window.Decors, DATA = window.Missions, MOTS = DATA.MOTS, CLE = 'jeu-emotions';
var $ = function (s, r) { return (r || document).querySelector(s); };
var $$ = function (s, r) { return [].slice.call((r || document).querySelectorAll(s)); };
var calme = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
var corps = document.body, scene = $('#scene'), choix = $('#choix'), zoneJeu = $('#jeu');

var memo = { fait: { 4: [], 7: [], 9: [] }, muet: false };
try {
  // une sauvegarde abîmée ne doit jamais bloquer le jeu : on ne garde que les missions qui existent
  var lu = JSON.parse(localStorage.getItem(CLE) || '{}') || {};
  [4, 7, 9].forEach(function (a) {
    var f = lu.fait && lu.fait[a];
    if (Array.isArray(f)) memo.fait[a] = DATA.M[a].map(function (m) { return m.id; }).filter(function (id) { return f.indexOf(id) >= 0; });
  });
  memo.muet = lu.muet === true;
} catch (e) { memo = { fait: { 4: [], 7: [], 9: [] }, muet: false }; /* navigation privée ou sauvegarde illisible : le jeu marche sans mémoire */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) {} }

// La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
var JR = window.Joueurs;
window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'vivre');      // the common style: letters, sizes and inks follow the age
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function finie(a) { return memo.fait[a].length >= DATA.M[a].length; }
function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }
function entrer(a) { age = a; corps.dataset.age = a; corps.dataset.serie = a; sons.clic(); carte(); }

var fautes = 0, age = 4, liste = [], numero = -1, minuteries = [], arrets = [];

/* ---------- petits outils ---------- */
function apres(ms, f) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, calme ? Math.min(ms, 500) : ms); minuteries.push(id); return id; }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function esc(t) { return typo(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
function nom(q) { return P.QUI[q].nom; }
function fem(q) { return P.QUI[q].g === 'f'; }
function il(q) { return fem(q) ? 'elle' : 'il'; }
function mot(e) { return MOTS[e] || DATA.NUANCES[e]; }
function adj(e, q) { var m = mot(e.replace(/\d$/, '')); return fem(q) ? m.f : m.m; }
function est(e, q) { return (mot(e).a ? 'a ' : DATA.NUANCES[e] && /^Se sentir/.test(mot(e).def) ? 'se sent ' : 'est ') + adj(e, q); }          // « est triste », « a peur »
function etiquette(e, q) { return maj(mot(e).a ? 'a ' + adj(e, q) : adj(e, q)); }
function signe(e, q) { return MOTS[e].signe.replace('{il}', il(q)); }
function de(q) { return /^[aeiouyéèh]/i.test(nom(q)) ? 'd’' + nom(q) : 'de ' + nom(q); }

/* ---------- le son : Web Audio pour les bruits, la voix du navigateur pour les consignes ---------- */
var ctx = null, voix = null;
function audio() {
  if (memo.muet) return null;
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ctx = new A(); } catch (e) { return null; } }
  if (ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function note(f, t0, d, type, vol, f2) {
  var c = audio(); if (!c) return;
  var o = c.createOscillator(), g = c.createGain(), t = c.currentTime + (t0 || 0);
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + d);
  g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || .12, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + d);
  o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + d + .05);
}
var soufflant = null;
var sons = {
  clic: function () { note(520, 0, .09, 'sine', .08); },
  pose: function () { note(587, 0, .12, 'triangle', .1); },
  bon: function () { note(659, 0, .16, 'triangle', .12); note(988, .1, .3, 'triangle', .1); },
  doux: function () { note(392, 0, .22, 'sine', .08); note(440, .16, .3, 'sine', .07); },      // « hm ? » : deux notes qui remontent, jamais un buzzer
  etape: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * .1, .3, 'triangle', .1); }); },
  bravo: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, i * .13, .42, 'triangle', .11); }); },
  souffle: function (entre, duree) {     // une note très douce qui monte quand on inspire, descend quand on souffle
    var c = audio(); sons.chut(); if (!c) return;
    var o = c.createOscillator(), g = c.createGain(), t = c.currentTime, d = duree / 1000;
    o.type = 'sine'; o.frequency.setValueAtTime(entre ? 196 : 294, t); o.frequency.linearRampToValueAtTime(entre ? 294 : 196, t + d);
    g.gain.setValueAtTime(.0001, t); g.gain.linearRampToValueAtTime(.07, t + .4); g.gain.linearRampToValueAtTime(.0001, t + d);
    o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + d + .1); soufflant = { o: o, g: g };
  },
  chut: function () { if (soufflant && ctx) { try { soufflant.g.gain.cancelScheduledValues(ctx.currentTime); soufflant.g.gain.setTargetAtTime(.0001, ctx.currentTime, .08); soufflant.o.stop(ctx.currentTime + .4); } catch (e) {} } soufflant = null; }
};
function choisirVoix() {
  if (!window.speechSynthesis) return;
  var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
  voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
}
function dire(t) {
  if (memo.muet || !window.speechSynthesis || !t) return;
  try {
    speechSynthesis.cancel();
    var net = String(t).replace(/[«»]/g, ''), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, net) : net);      // Langues.dit : la voix d’une autre langue retrouve la phrase écrite, guillemets compris
    u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = .9; u.pitch = 1.08;
    speechSynthesis.speak(u);
  } catch (e) {}
}
function chut() { if (window.speechSynthesis) try { speechSynthesis.cancel(); } catch (e) {} sons.chut(); }

/* ---------- la consigne en haut, la bulle d'explication en bas ---------- */
var derniere = '';
function consigne(t, picto) {
  derniere = t; $('#texte').textContent = typo(t); $('#picto').innerHTML = picto || '';
  var c = $('#consigne'); c.classList.remove('neuve'); void c.offsetWidth; c.classList.add('neuve');
  if (age === 4) dire(t);
}
function etapes(n) { var b = $('#etapes'), h = '', i; for (i = 0; i < n; i++) h += '<i></i>'; b.innerHTML = h; b.hidden = n < 2; }
function etapeFaite(i) { var p = $$('#etapes i')[i]; if (p) p.className = 'ok'; }
function bulle(t, o) {
  o = o || {};
  var b = $('#bulle'), s = $('#bulleSuite');
  b.className = ''; void b.offsetWidth; b.className = 'ouverte ' + (o.ton || 'doux');
  $('#bulleTexte').textContent = typo(t);
  s.hidden = !o.suite;
  var ne = performance.now();
  s.onclick = o.suite ? function () { if (performance.now() - ne < 450) return; sons.clic(); fermerBulle(); o.suite(); } : null;
  if (o.suite) { $('span', s).textContent = o.mot || 'Continuer'; if (age !== 4) s.focus({ preventScroll: true }); }
  if (age === 4) dire(t + (o.suite ? ' Touche la flèche pour continuer.' : ''));
}
function fermerBulle() { $('#bulle').className = ''; $('#bulleTexte').textContent = ''; $('#bulleSuite').hidden = true; $('#bulleSuite').onclick = null; }

/* ---------- des morceaux d'écran ---------- */
function carteDe(q, e, o) { return P.perso(q, e, o); }
function vignette(quis, emos, objet, o) {
  o = o || {};
  return '<div class="vignette n' + quis.length + (objet ? ' v-' + objet : '') + '">' + D.fond(o.cour ? 'cour' : 'pre') +
    quis.map(function (q, i) { return '<div class="v-perso p' + (i + 1) + '">' + P.perso(q, emos[i] || 'calme', { masque: !emos[i] }) + '</div>'; }).join('') +
    (objet ? '<div class="v-objet">' + D.O[objet] + '</div>' : '') + '</div>';
}
function montrerEmo(i, q, e) { var el = $('.v-perso.p' + (i + 1)); if (!el) return; el.innerHTML = P.perso(q, e); el.classList.remove('pop'); void el.offsetWidth; el.classList.add('pop'); }
function plateau(vign, texte, plus) { return '<div class="plateau">' + vign + '<div class="cote-texte">' + (texte ? '<p class="histoire-carte">' + esc(texte) + '</p>' : '') + (plus || '') + '</div></div>'; }
function boutonMot(e, q, avecTete) { return (avecTete ? '<span class="tete">' + P.perso(q, e, { tete: true, sansAnim: true }) + '</span>' : '') + '<b>' + esc(etiquette(e, q)) + '</b>'; }
function etoilesSur(el) {
  if (!el || calme) return;
  var r = el.getBoundingClientRect(), b = document.createElement('div'), i, h = '';
  b.className = 'gerbe'; b.style.left = (r.left + r.width / 2) + 'px'; b.style.top = (r.top + r.height / 2) + 'px';
  for (i = 0; i < 8; i++) h += '<i style="--a:' + (i * 45 + 10) + 'deg;--c:' + ['#ffd166', '#ff9fb5', '#7fd6c2', '#b9a4f0'][i % 4] + '"></i>';
  b.innerHTML = h; document.body.appendChild(b); setTimeout(function () { b.remove(); }, 800);
}

/* Poser une question : des boutons, une ou plusieurs bonnes réponses, une explication à chaque fois. */
function poser(o) {
  var trouve = 0, n = o.n || 1, fini = false, ou = o.ou || choix;
  if (!o.ordreFixe) o.options = melange(o.options);       // la bonne réponse n'est jamais deux fois au même endroit
  ou.innerHTML = '<div class="options ' + (o.classe || '') + ' q' + o.options.length + '">' + o.options.map(function (op, i) {
    return '<button type="button" class="opt" data-i="' + i + '"' + (op.aria ? ' aria-label="' + op.aria + '"' : '') + '>' + op.h + '<span class="coche" aria-hidden="true"></span></button>';
  }).join('') + '</div>';
  $$('.opt', ou).forEach(function (b) {
    b.addEventListener('click', function () {
      if (fini || b.classList.contains('bon')) return;
      var op = o.options[+b.dataset.i];
      if (o.avant && o.avant(op, b) === false) return;
      if (op.ok) {
        b.classList.add('bon'); b.classList.remove('vu'); trouve++; sons.bon(); etoilesSur(b);
        if (trouve >= n) { fini = true; $('.options', ou).classList.add('fini'); o.fini(op, b); }
        else { var reste = n - trouve; bulle((op.pq ? op.pq + ' ' : 'Oui ! ') + (reste > 1 ? 'Encore ' + reste + ' à trouver.' : 'Encore une à trouver.'), { ton: 'bon' }); if (o.encore) o.encore(op, b); }
      } else {
        b.classList.remove('hop'); void b.offsetWidth; b.classList.add('hop'); if (!o.sansTrace) b.classList.add('vu'); fautes++; sons.doux();
        bulle(typeof o.autre === 'function' ? o.autre(op) : op.pq, { ton: 'doux' });
      }
    });
  });
}
/* Mélanger les manches sans poser deux fois de suite la même question. */
function sansRedite(t) {
  var a, k, ok, cle = function (m) { return m.cible || m.emo || ''; };
  for (k = 0; k < 20; k++) { a = melange(t); ok = a.every(function (m, i) { return !i || !cle(m) || cle(m) !== cle(a[i - 1]); }); if (ok) break; }
  return a;
}
/* Une suite de manches, avec les petits ronds de la barre. */
function manches(def, jouer) {
  var i = 0, lot = /^(qui|pareil|mot|deux|idees|phrase)$/.test(def.jeu) ? sansRedite(def.manches) : def.manches; etapes(lot.length);
  (function suivante() {
    if (i >= lot.length) { finMission(def); return; }
    fermerBulle(); choix.innerHTML = '';
    jouer(lot[i], function () { etapeFaite(i); i++; sons.etape(); suivante(); }, i);
  })();
}

/* ====================== LES JEUX ====================== */
var JEUX = {};

/* --- 4 ans : trouver, parmi trois habitants, celui qui ressent l'émotion demandée --- */
function troisHabitants(m, modele) {
  var quis = melange(Object.keys(P.QUI)), emos = melange([m.cible].concat(m.autres));
  return { modele: modele ? quis[3] : null, options: emos.map(function (e, i) {
    var q = quis[i];
    return { h: carteDe(q, e), ok: e === m.cible, q: q, e: e, aria: nom(q) };
  }) };
}
JEUX.qui = function (def) {
  manches(def, function (m, suite) {
    var t = troisHabitants(m), question = MOTS[m.cible].a ? 'Qui a peur ?' : 'Qui est ' + MOTS[m.cible].m + ' ?';
    scene.innerHTML = ''; consigne(question);
    poser({ ou: scene, classe: 'habitants', options: t.options,
      autre: function (op) { return (fem(op.q) ? 'Elle, elle ' : 'Lui, il ') + est(op.e, op.q) + ' : ' + signe(op.e, op.q) + '. Cherche encore : ' + question.toLowerCase(); },
      fini: function (op) { bulle('Oui ! ' + nom(op.q) + ' ' + est(op.e, op.q) + ' : ' + signe(op.e, op.q) + '.', { ton: 'bon', suite: suite }); } });
  });
};
JEUX.pareil = function (def) {
  manches(def, function (m, suite) {
    var t = troisHabitants(m, true), mq = t.modele, question = 'Qui se sent comme ' + nom(mq) + ' ?';
    scene.innerHTML = '<div class="pareil"><div class="modele"><span class="cadre">' + carteDe(mq, m.cible) + '</span><b>' + nom(mq) + '</b></div><div class="lesautres"></div></div>';
    consigne(question);
    poser({ ou: $('.lesautres'), classe: 'habitants', options: t.options,
      autre: function (op) { return (fem(op.q) ? 'Elle, elle ' : 'Lui, il ') + est(op.e, op.q) + '. ' + nom(mq) + ', ' + il(mq) + ' ' + est(m.cible, mq) + ' : ' + signe(m.cible, mq) + '. Cherche encore !'; },
      fini: function (op) { bulle('Oui ! ' + nom(op.q) + ' et ' + nom(mq) + ' se sentent pareil : ' + (fem(op.q) && fem(mq) ? 'elles' : 'ils') + ' ' + (MOTS[m.cible].a ? 'ont peur' : 'sont ' + pluriel(m.cible, fem(op.q) && fem(mq))) + '.', { ton: 'bon', suite: suite }); } });
  });
};
function pluriel(e, f) { var a = f ? MOTS[e].f : MOTS[e].m; return /[sx]$|colère$/.test(a) ? a : a + 's'; }

/* --- 4 ans : l'atelier des visages. On choisit les sourcils, les yeux et la bouche. --- */
JEUX.fabrique = function (def) {
  var RANGS = [['s', 'Les sourcils', 'les sourcils'], ['y', 'Les yeux', 'les yeux'], ['b', 'La bouche', 'la bouche']];
  manches(def, function (m, suite) {
    var q = m.qui, sel = { s: null, y: null, b: null }, fini = false, autreQ = Object.keys(P.QUI).filter(function (k) { return k !== q; })[2];
    function memeChose(r, a, b) { return a === b || (r === 'y' && /peur|surprise/.test(a) && /peur|surprise/.test(b)); }
    function dessine() {
      var spec = { bras: 'bas' };
      RANGS.forEach(function (r) { if (sel[r[0]]) spec[r[0]] = P.EMO[sel[r[0]]][r[0]]; });
      $('.at-perso').innerHTML = P.perso(q, spec, { sansAnim: true });
    }
    scene.innerHTML = '<div class="atelier"><div class="at-perso"></div></div>';
    choix.innerHTML = '<div class="rangees">' + RANGS.map(function (r) {
      return '<div class="rangee" data-r="' + r[0] + '"><span class="nomr">' + r[1] + '</span>' + melange(def.choix).map(function (e) {
        return '<button type="button" class="piece" data-e="' + e + '" aria-label="' + r[1] + ' ' + (MOTS[e].visage) + '">' + P.morceau(r[0], e, q) + '</button>';
      }).join('') + '</div>';
    }).join('') + '</div>';
    dessine();
    consigne('Fabrique un visage ' + MOTS[m.cible].visage + '.', P.perso(autreQ, m.cible, { tete: true, sansAnim: true }));
    $$('.piece', choix).forEach(function (b) {
      b.addEventListener('click', function () {
        if (fini) return;
        var rg = b.parentNode, r = rg.dataset.r;
        $$('.piece', rg).forEach(function (x) { x.classList.toggle('choisie', x === b); });
        $$('.rangee', choix).forEach(function (x) { x.classList.remove('regarde'); });
        sel[r] = b.dataset.e; sons.pose(); dessine();
        if (!(sel.s && sel.y && sel.b)) { if ($('#bulle').classList.contains('ouverte')) fermerBulle(); return; }
        var manque = RANGS.filter(function (x) { return !memeChose(x[0], sel[x[0]], m.cible); })[0];
        if (!manque) {
          fini = true; $('.rangees').classList.add('fini');
          $('.at-perso').innerHTML = P.perso(q, m.cible); $('.at-perso').classList.add('pop');
          sons.bon(); etoilesSur($('.at-perso'));
          bulle('Bravo ! ' + nom(q) + ' ' + est(m.cible, q) + ' : ' + signe(m.cible, q) + '.', { ton: 'bon', suite: suite });
        } else {
          $('.rangee[data-r="' + manque[0] + '"]').classList.add('regarde'); sons.doux();
          bulle('Presque ! Regarde ' + manque[2] + '. Sur un visage ' + MOTS[m.cible].visage + ', ' + (DATA.PARTS[m.cible][manque[0]] + '.').replace('!.', '!'), { ton: 'doux' });
        }
      });
    });
  });
};

/* --- 4 ans : une petite scène animée, puis « comment se sent-il ? » --- */
JEUX.scene = function (def) {
  manches(def, function (m, suite) {
    var q = m.qui;
    scene.innerHTML = '<div class="plateau seul">' + vignette([q], [null], m.objet) + '</div>';
    consigne(m.dit + ' Comment se sent-' + il(q) + ' ?');
    poser({ classe: 'visages', options: m.choix.map(function (e) { return { h: '<span class="tete">' + P.perso(q, e, { tete: true }) + '</span>', ok: e === m.cible, e: e, aria: 'Un visage ' + MOTS[e].visage }; }),
      autre: function (op) { return 'Ça, c’est un visage ' + MOTS[op.e].visage + '. ' + m.indice + ' Cherche encore !'; },
      fini: function () { montrerEmo(0, q, m.cible); bulle(m.apres, { ton: 'bon', suite: suite }); } });
  });
};

/* --- la fleur qui respire : on appuie, elle s'ouvre lentement (on inspire) ; on lâche, elle se referme (on souffle) --- */
JEUX.respire = function (def) {
  var q = def.qui, n = 0, o = 0, sens = 0, appui = false, auto = false, plein = false, tAppui = 0, tPlein = 0, dernier = 0, raf = 0, fini = false;
  var DUREE = age === 4 ? 3400 : 4000;
  etapes(def.n);
  scene.innerHTML = '<div class="respire">' + (def.thermo ? thermoHTML(def.thermo, q, false) : '') +
    '<div class="resp-perso"></div>' +
    '<button type="button" class="fleur" aria-label="La fleur : appuie pour inspirer, lâche pour souffler">' + D.fleur() + '<span class="mot">Appuie</span></button></div>';
  choix.innerHTML = '';
  var fleur = $('.fleur'), petales = $$('.petale', fleur), mot = $('.mot', fleur), halo = $('.halo', fleur);
  function etat() {
    var e = def.etats[Math.min(n, def.etats.length - 1)], el = $('.resp-perso');
    el.innerHTML = P.perso(q, e); el.classList.remove('pop'); void el.offsetWidth; el.classList.add('pop');
    if (def.thermo) thermoRegle(/3$/.test(e) ? 3 : /colere$|peur$/.test(e) ? 2 : /1$|inquiet/.test(e) ? 1 : 0);
  }
  function dessine() {
    var k = o * o * (3 - 2 * o), i, a, p;                      // un mouvement adouci au début et à la fin
    for (i = 0; i < petales.length; i++) {
      p = petales[i]; a = +p.dataset.a + (1 - k) * 34;
      p.setAttribute('transform', 'rotate(' + a.toFixed(1) + ') scale(' + (.5 + .5 * k).toFixed(3) + ')');
    }
    halo.setAttribute('r', (70 + 52 * k).toFixed(1));
    scene.style.setProperty('--o', k.toFixed(3));
  }
  function dit(t) { mot.textContent = t; }
  function pas(t) {
    raf = 0; if (fini) return;
    var dt = Math.min(64, t - (dernier || t)); dernier = t;
    if (sens > 0) {
      o += dt / DUREE;
      if (o >= 1) { o = 1; if (!plein) { plein = true; tPlein = t; }
        if (auto || !appui || t - tPlein > 1400) { sens = -1; auto = false; dit('Souffle…'); sons.souffle(false, DUREE); } else dit('Lâche et souffle'); }
    } else if (sens < 0) {
      o -= dt / DUREE;
      if (o <= 0) {
        o = 0; sens = 0; dernier = 0; dessine();
        if (plein) { plein = false; unDePlus(); } else { dit('Appuie'); bulle('Tout doucement… Laisse la fleur s’ouvrir en grand avant de souffler.', { ton: 'doux' }); }
        return;
      }
    }
    dessine(); raf = requestAnimationFrame(pas);
  }
  function unDePlus() {
    etapeFaite(n); n++; etat(); sons.pose();
    if (n >= def.n) { fini = true; fleur.disabled = true; dit('Bravo'); fleur.classList.add('finie'); bulle(def.fin, { ton: 'bon', suite: function () { finMission(def); } }); return; }
    dit('Encore'); fermerBulle();
    if (age !== 4) bulle(n === 1 ? 'Une respiration. Sens-tu ton ventre qui se gonfle ?' : 'Encore ' + (def.n - n) + '. Le thermomètre redescend.', { ton: 'bon' });
  }
  function debut() {
    if (fini || appui) return; appui = true; tAppui = performance.now();
    if (sens < 0 && o > .25) return;                        // on laisse finir le souffle en cours
    if (sens === 0) { plein = false; fermerBulle(); }
    sens = 1; auto = false; dit('Inspire…'); sons.souffle(true, DUREE * (1 - o));
    if (!raf) { dernier = 0; raf = requestAnimationFrame(pas); }
  }
  function finAppui() {
    if (!appui) return; appui = false;
    if (sens <= 0) return;
    if (plein) { sens = -1; dit('Souffle…'); sons.souffle(false, DUREE); }
    else if (performance.now() - tAppui < 450) auto = true;                   // un simple toucher : la fleur fait le tour toute seule
    else if (o >= .55) { plein = true; sens = -1; dit('Souffle…'); sons.souffle(false, DUREE * o); }   // presque en grand : ça compte
    else { sens = -1; dit('Souffle…'); sons.chut(); }
  }
  fleur.addEventListener('pointerdown', function (ev) { ev.preventDefault(); try { fleur.setPointerCapture(ev.pointerId); } catch (e) {} debut(); });
  fleur.addEventListener('pointerup', finAppui); fleur.addEventListener('pointercancel', finAppui);
  fleur.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  fleur.addEventListener('keydown', function (ev) { if ((ev.key === ' ' || ev.key === 'Enter') && !ev.repeat) { ev.preventDefault(); debut(); } });
  fleur.addEventListener('keyup', function (ev) { if (ev.key === ' ' || ev.key === 'Enter') { ev.preventDefault(); finAppui(); } });
  arrets.push(function () { fini = true; if (raf) cancelAnimationFrame(raf); scene.style.removeProperty('--o'); });
  etat(); dessine(); consigne(def.dit);
};

/* --- 7 ans : lire une émotion fine sur un habitant --- */
JEUX.mot = function (def) {
  manches(def, function (m, suite) {
    var q = m.qui;
    scene.innerHTML = '<div class="vedette"><div class="grand-perso">' + P.perso(q, m.emo) + '</div><b class="prenom">' + nom(q) + '</b></div>';
    consigne('Regarde bien ' + nom(q) + '. Comment se sent-' + il(q) + ' ?');
    poser({ classe: 'mots', options: melange([m.emo].concat(m.autres)).map(function (e) { return { h: boutonMot(e, q), ok: e === m.emo, e: e }; }),
      autre: function (op) { return MOTS[op.e].def + ' Regarde encore ' + nom(q) + ' : ' + signe(m.emo, q) + '.'; },
      fini: function () { bulle('Oui, ' + nom(q) + ' est ' + adj(m.emo, q) + ' : ' + signe(m.emo, q) + '. ' + MOTS[m.emo].def, { ton: 'bon', suite: suite }); } });
  });
};

/* --- 7 ans : une situation, et l'émotion qu'elle fait naître --- */
function devinerEmotion(m, q, apres) {
  consigne('Comment se sent ' + nom(q) + ' ?');
  poser({ classe: 'mots', options: m.choix.map(function (e) { return { h: boutonMot(e, q, true), ok: e === m.cible, e: e }; }),
    autre: function (op) { return MOTS[op.e].def + ' ' + m.indice; },
    fini: function () { montrerEmo(0, q, m.cible); apres(); } });
}
JEUX.situation = function (def) {
  manches(def, function (m, suite) {
    scene.innerHTML = plateau(vignette([m.qui], [null], m.objet), m.texte);
    devinerEmotion(m, m.qui, function () { bulle('Oui, ' + nom(m.qui) + ' ' + est(m.cible, m.qui) + '. ' + MOTS[m.cible].def, { ton: 'bon', suite: suite }); });
  });
};

/* --- 7 ans : situation, émotion, puis le besoin qui se cache derrière --- */
JEUX.besoin = function (def) {
  manches(def, function (m, suite) {
    var q = m.qui;
    scene.innerHTML = plateau(vignette([q], [null], m.objet), m.texte, '<p class="maillons"><span class="m1">Ce qui arrive</span><span class="m2">L’émotion</span><span class="m3">Le besoin</span></p>');
    $('.maillons').dataset.n = 1;
    devinerEmotion(m, q, function () {
      $('.maillons').dataset.n = 2; $('.m2').textContent = etiquette(m.cible, q);
      bulle('Oui, ' + nom(q) + ' ' + est(m.cible, q) + '. ' + MOTS[m.cible].def, { ton: 'bon', suite: function () {
        consigne('De quoi ' + nom(q) + ' a-t-' + il(q) + ' besoin ?');
        poser({ classe: 'idees', options: m.besoins.map(function (b) { return { h: '<b>' + esc(b.t) + '</b>', ok: b.ok, pq: b.pq }; }),
          fini: function (op) { $('.maillons').dataset.n = 3; $('.m3').textContent = 'Le besoin : ' + op.h.replace(/<[^>]+>/g, '').toLowerCase(); bulle(op.pq, { ton: 'bon', suite: suite }); } });
      } });
    });
  });
};

/* --- 7 ans : plusieurs bonnes idées à trouver (la colère qui monte, l'ami triste) --- */
JEUX.idees = function (def) {
  manches(def, function (m, suite) {
    scene.innerHTML = plateau(vignette(m.quis, m.emos, m.objet), m.texte);
    consigne(m.question);
    poser({ classe: 'idees', n: m.n, options: m.idees.map(function (b) { return { h: '<b>' + esc(b.t) + '</b>', ok: b.ok, pq: b.pq }; }),
      fini: function (op) { montrerEmo(0, m.quis[0], 'soulage'); bulle(op.pq + ' Tu as trouvé ' + m.n + ' bonnes idées. Il y en a sûrement d’autres !', { ton: 'bon', suite: suite }); } });
  });
};

/* --- 7 ans : « Je me sens… parce que… » --- */
JEUX.phrase = function (def) {
  manches(def, function (m, suite) {
    var q = m.qui;
    scene.innerHTML = plateau(vignette([q], [null], m.objet), m.texte, '<p class="phrase"><span>Je me sens</span> <i class="trou t1">…</i> <span>parce que</span> <i class="trou t2">…</i></p>');
    consigne('Aide ' + nom(q) + ' à dire ce qu’' + il(q) + ' ressent. D’abord : « Je me sens… »');
    $('.t1').classList.add('actif');
    poser({ classe: 'mots', options: m.choix.map(function (e) { return { h: boutonMot(e, q, true), ok: e === m.cible, e: e }; }),
      autre: function (op) { return MOTS[op.e].def + ' ' + m.indice; },
      fini: function () {
        montrerEmo(0, q, m.cible); $('.t1').textContent = adj(m.cible, q); $('.t1').classList.remove('actif'); $('.t1').classList.add('plein'); $('.t2').classList.add('actif');
        apres(700, function () {
          consigne('Et maintenant : « … parce que… »');
          poser({ classe: 'idees', options: m.causes.map(function (c) { return { h: '<b>… parce que ' + esc(c.t) + '.</b>', ok: c.ok, pq: c.pq, t: c.t }; }),
            fini: function (op) {
              $('.t2').textContent = op.t; $('.t2').classList.remove('actif'); $('.t2').classList.add('plein'); $('.phrase').classList.add('dite');
              var ph = 'Je me sens ' + adj(m.cible, q) + ' parce que ' + op.t + '.';
              bulle('« ' + ph + ' » ' + nom(q) + ' parle de ce qu’' + il(q) + ' ressent, sans accuser personne. Les autres peuvent comprendre.', { ton: 'bon', suite: suite });
            } });
        });
      } });
  });
};

/* --- 7 ans : deux émotions en même temps --- */
JEUX.deux = function (def) {
  manches(def, function (m, suite) {
    var q = m.qui, trouvees = [];
    scene.innerHTML = plateau(vignette([q], [null], m.objet), m.texte);
    consigne(nom(q) + ' ressent deux émotions à la fois. Lesquelles ?');
    poser({ classe: 'mots', n: 2, options: m.choix.map(function (e) { return { h: boutonMot(e, q, true), ok: m.cibles.indexOf(e) >= 0, e: e, pq: 'Oui, ' + nom(q) + ' ' + est(e, q) + '.' }; }),
      autre: function (op) { return MOTS[op.e].def + ' Ce n’est pas ce que vit ' + nom(q) + ' ici. Relis l’histoire.'; },
      encore: function (op) { trouvees.push(op.e); montrerEmo(0, q, op.e); },
      fini: function (op) {
        trouvees.push(op.e);
        var v = $('.vignette'); v.classList.add('double');
        $('.v-perso.p1').outerHTML = '<div class="v-perso p1 pop">' + P.perso(q, m.cibles[0]) + '</div><span class="plus" aria-hidden="true">+</span><div class="v-perso p2 pop">' + P.perso(q, m.cibles[1]) + '</div>';
        bulle(m.apres, { ton: 'bon', suite: suite });
      } });
  });
};

/* --- 7 ans : le thermomètre des émotions --- */
function thermoHTML(emo, q, cliquable) {
  var mots = DATA.NIVEAUX[emo].mots, g = fem(q) ? 1 : 0, h = '', n;
  for (n = 3; n >= 1; n--) h += '<button type="button" class="cran" data-n="' + n + '"' + (cliquable ? '' : ' disabled') + '><i></i><span>' + esc(maj(mots[n - 1][g])) + '</span></button>';
  return '<div class="thermo" style="--n:0"><div class="tube"><i class="mercure"></i></div><div class="crans">' + h + '</div></div>';
}
function thermoRegle(n) { var t = $('.thermo'); if (!t) return; t.style.setProperty('--n', n); $$('.cran', t).forEach(function (b) { b.classList.toggle('actif', +b.dataset.n === n); b.classList.toggle('dessous', +b.dataset.n < n); }); }
JEUX.thermo = function (def) {
  var ART = { colere: 'la colère', joie: 'la joie', tristesse: 'la tristesse', peur: 'la peur' };
  manches(def, function (m, suite) {
    var q = m.qui, niv = DATA.NIVEAUX[m.emo], g = fem(q) ? 1 : 0;
    if (m.type === 'ordre') {
      var prochain = 1;
      scene.innerHTML = '<div class="ordre">' + thermoHTML(m.emo, q, false) + '<div class="trois"></div></div>';
      consigne('Voici trois ' + niv.nom + '. Touche-les de la plus petite à la plus grande.');
      poser({ ou: $('.trois'), classe: 'habitants', n: 3, sansTrace: true, options: melange([1, 2, 3]).map(function (k) { return { h: carteDe(q, m.emo + k) + '<em class="rang"></em>', k: k, ok: false, aria: nom(q) }; }),
        avant: function (op, b) {
          if (op.k !== prochain) { op.ok = false; return true; }
          op.ok = true; $('.rang', b).textContent = prochain; thermoRegle(prochain); op.pq = maj(niv.mots[prochain - 1][g]) + (prochain === 1 ? ' : c’est la plus petite.' : ' : c’est déjà plus fort.'); prochain++; return true;
        },
        autre: function (op) { return op.k > prochain ? 'Celle-là est plus forte : regarde ses sourcils et sa bouche. Cherche d’abord la plus petite de celles qui restent.' : 'Regarde encore : il en reste une plus petite.'; },
        fini: function () { bulle(maj(niv.mots[0][g]) + ', ' + niv.mots[1][g] + ', ' + niv.mots[2][g] + ' : c’est la même émotion, mais pas la même force.', { ton: 'bon', suite: suite }); } });
      return;
    }
    var fini = false;
    scene.innerHTML = '<div class="plateau avec-thermo">' + vignette([q], [null], m.objet) + '<div class="cote-texte"><p class="histoire-carte">' + esc(m.texte) + '</p></div>' + thermoHTML(m.emo, q, true) + '</div>';
    consigne('À ton avis, jusqu’où monte ' + ART[m.emo] + ' ' + de(q) + ' ? Touche le thermomètre.');
    $$('.cran').forEach(function (b) {
      b.addEventListener('click', function () {
        if (fini) return; var n = +b.dataset.n;
        thermoRegle(n); montrerEmo(0, q, m.emo + n);
        if (m.ok.indexOf(n) >= 0) { fini = true; sons.bon(); etoilesSur(b); $$('.cran').forEach(function (x) { x.disabled = true; }); bulle(m.pq + ' Chacun ressent à sa façon.', { ton: 'bon', suite: suite }); }
        else { fautes++; sons.doux(); bulle(m.autre + ' Essaie un autre niveau.', { ton: 'doux' }); }
      });
    });
  });
};

/* --- 7 ans : un petit conflit de cour d'école, vu des deux côtés, puis réparé --- */
JEUX.cour = function (def) {
  manches(def, function (m, suite) {
    var k = 0;
    scene.innerHTML = plateau(vignette(m.quis, [null, null], m.objet, { cour: true }), m.texte);
    (function etape() {
      var e = m.etapes[k], q;
      if (!e) { m.quis.forEach(function (x, i) { montrerEmo(i, x, i ? 'joie1' : 'soulage'); }); bulle(m.fin, { ton: 'bon', suite: suite }); return; }
      consigne(e.q);
      if (e.idees) {
        poser({ classe: 'idees', n: e.n, options: e.idees.map(function (b) { return { h: '<b>' + esc(b.t) + '</b>', ok: b.ok, pq: b.pq }; }),
          fini: function (op) { bulle(op.pq, { ton: 'bon', suite: function () { k++; etape(); } }); } });
        return;
      }
      q = m.quis[e.de]; $$('.v-perso').forEach(function (el, i) { el.classList.toggle('vise', i === e.de); });
      poser({ classe: 'mots', options: e.choix.map(function (x) { return { h: boutonMot(x, q, true), ok: e.cible.indexOf(x) >= 0, e: x }; }),
        autre: function (op) { return MOTS[op.e].def + ' ' + e.indice; },
        fini: function (op) { montrerEmo(e.de, q, op.e); $$('.v-perso').forEach(function (el) { el.classList.remove('vise'); });
          bulle(e.bravo || ('Oui, ' + nom(q) + ' ' + est(op.e, q) + '. ' + e.indice), { ton: 'bon', suite: function () { k++; etape(); } }); } });
    })();
  });
};

/* --- la série la plus difficile : une histoire et des questions qui s'enchaînent (voir grands.js) --- */
JEUX.suite = function (def) {
  var ordreFixe = def.fixe, lot = { jeu: 'suite', manches: (ordreFixe ? def.manches : melange(def.manches)).slice(0, def.tire) }; Object.keys(def).forEach(function (k) { if (k !== 'manches') lot[k] = def[k]; });
  manches(lot, function (m, suite) {
    var k = 0, emos = m.quis.map(function (q, i) { return m.emos && m.emos[i] || null; }), plus = '';
    if (m.besoins) plus = '<div class="besoins">' + m.quis.map(function (q, i) { return '<p><span class="tete">' + P.perso(q, 'calme', { tete: true, sansAnim: true }) + '</span><b>' + esc(m.besoins[i]) + '</b><i class="etat" aria-hidden="true"></i></p>'; }).join('') + '</div>';
    if (m.message) plus = '<p class="message">' + m.message.map(function (t) { return '<span>' + esc(t) + '</span>'; }).join(' ') + '</p>';
    scene.innerHTML = plateau(vignette(m.quis, emos, m.objet, { cour: m.quis.length > 1 }), m.texte, plus);
    function apresEtape(t) { var dernier = k === m.etapes.length - 1; bulle(t, { ton: 'bon', suite: function () { k++; if (dernier && m.fin && m.etapes.length > 1) bulle(m.fin, { ton: 'bon', suite: suite }); else if (dernier) suite(); else etape(); } }); }
    function idees(l, e) { return l.map(function (b) { return { h: '<b>' + esc(b.t) + '</b>', ok: b.ok, pq: b.pq, t: b.t, s: b.s }; }); }
    function etape() {
      var e = m.etapes[k], q = m.quis[e.de || 0]; consigne(e.q.replace('{nom}', nom(q)));
      $$('.v-perso').forEach(function (el, i) { el.classList.toggle('vise', m.quis.length > 1 && e.de === i); }); $$('.message span').forEach(function (s, i) { s.classList.toggle('actif', i === k); });
      if (e.mots) poser({ classe: 'mots fins', n: e.cible.length, options: e.mots.map(function (x) { return { h: '<b>' + esc(etiquette(x, q)) + '</b>', ok: e.cible.indexOf(x) >= 0, e: x, pq: 'Oui, ' + nom(q) + ' ' + est(x, q) + '.' }; }),
        autre: function (op) { return mot(op.e).def + ' ' + e.indice; }, encore: function (op) { montrerEmo(e.de || 0, q, mot(op.e).v || op.e); },
        fini: function (op) { montrerEmo(e.de || 0, q, mot(op.e).v || op.e); apresEtape(op.pq + ' ' + (e.cible.length > 1 ? 'Les deux émotions sont là, en même temps.' : mot(op.e).def)); } });
      else if (e.tri) poser({ classe: 'idees deuxchoix', ordreFixe: true, options: e.tri.map(function (t, i) { return { h: '<b>' + esc(t) + '</b>', ok: i === e.bon, pq: i ? 'Regarde encore : une caméra pourrait le filmer. C’est donc un fait.' : 'Est-ce qu’une caméra pourrait le filmer ? Non : c’est ce qu’on ajoute dans sa tête.' }; }), fini: function () { apresEtape(e.pq); } });
      else if (e.ordre) {
        var prochain = 0;
        poser({ classe: 'idees ordonne', n: e.ordre.length, sansTrace: true, options: e.ordre.map(function (t, i) { return { h: '<em class="rang"></em><b>' + esc(maj(t)) + '</b>', i: i, ok: false }; }),
          avant: function (op, b) { op.ok = op.i === prochain; if (op.ok) { prochain++; $('.rang', b).textContent = prochain; op.pq = 'Oui.'; } return true; },
          autre: function () { return prochain ? 'Pas encore. Qu’est-ce qui vient juste après « ' + e.ordre[prochain - 1] + ' » ?' : 'Pas encore : cherche ce qui vient en tout premier.'; }, fini: function () { apresEtape(e.apres); } });
      } else if (e.accord) {
        var note = function (op) { $$('.besoins p').forEach(function (p, i) { p.className = op.s[i] ? 'oui' : 'non'; $('.etat', p).textContent = op.s[i] ? '✓' : '✗'; }); };
        poser({ classe: 'idees', options: idees(e.accord), autre: function (op) { note(op); return op.pq; }, fini: function (op) { note(op); m.quis.forEach(function (x, i) { montrerEmo(i, x, 'joie1'); }); apresEtape(op.pq + ' ' + m.fin); } });
      } else poser({ classe: 'idees', n: e.n || 1, options: idees(e.idees), fini: function (op) {
        if (e.phrase) { var s = $$('.message span')[k]; s.textContent = typo(op.t); s.className = 'plein'; }
        if (k === m.etapes.length - 1) m.quis.forEach(function (x, i) { montrerEmo(i, x, 'soulage'); }); apresEtape(op.pq); } });
    }
    etape();
  });
};

/* ====================== LES ÉCRANS ====================== */
function ecran(e) {
  corps.dataset.ecran = e;
  $('#accueil').hidden = e !== 'accueil'; $('#carte').hidden = e !== 'carte'; zoneJeu.hidden = e !== 'jeu';
  $('#reecouter').hidden = e !== 'carte' || age !== 4 || !window.speechSynthesis;   // pendant une mission, le bouton est dans la bulle
  $('#maison').hidden = e !== 'jeu'; $('#consigne').hidden = e !== 'jeu'; if (e !== 'jeu') $('#etapes').hidden = true;
}
function nettoyer() {
  minuteries.forEach(clearTimeout); minuteries = [];
  arrets.forEach(function (f) { try { f(); } catch (e) {} }); arrets = [];
  chut(); fermerBulle(); scene.innerHTML = ''; choix.innerHTML = '';
}
function fait(i) { return memo.fait[age].indexOf(liste[i].id) >= 0; }
function carte() {
  nettoyer(); ecran('carte');
  liste = DATA.M[age]; $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
  var prochaine = -1, h = '', c, i;
  for (i = 0; i < liste.length; i++) if (!fait(i)) { prochaine = i; break; }
  $('#titreCarte').textContent = prochaine < 0 ? 'Tu as tout réussi ! Rejoue quand tu veux.' : 'Choisis une mission';
  for (c = 0; c < 2; c++) {
    var tout = true, rang = '';
    for (i = c * 5; i < c * 5 + 5; i++) {
      var d = liste[i], f = fait(i); if (!f) tout = false;
      rang += '<button type="button" class="mission' + (f ? ' faite' : '') + (i === prochaine ? ' prochaine' : '') + '" data-i="' + i + '" aria-label="Mission ' + (i + 1) + ' : ' + d.titre + (f ? ' (réussie)' : '') + '">' +
        '<span class="pastille">' + P.perso(d.icone[0], d.icone[1], { tete: true, sansAnim: true }) + '<i class="num">' + (i + 1) + '</i><i class="ok" aria-hidden="true"></i></span><span class="nomm">' + esc(d.titre) + '</span></button>';
    }
    h += '<div class="chemin c' + c + '"><p class="ruban"><b>' + (c + 1) + '</b>' + DATA.CHEMINS[age][c] + '</p><div class="rang">' + rang +
      '<div class="lot' + (tout ? ' gagne' : '') + '" aria-label="' + (tout ? 'Chemin terminé' : 'Un paquet de cartes à gagner au bout du chemin') + '"><span class="pastille">' + (tout ? D.O.etoile : D.O.paquet) + '</span><span class="nomm">' + (tout ? 'Chemin terminé !' : 'Au bout du chemin') + '</span></div></div></div>';
  }
  $('#chemins').innerHTML = rangHistoires() + h;
  var ne = performance.now();     // le deuxième toucher d'un double toucher (sur « 4 ans », sur la maison…) ne lance pas une mission au hasard
  $$('.mission').forEach(function (b) { b.addEventListener('click', function () { if (performance.now() - ne < 450) return; sons.clic(); lancer(+b.dataset.i); }); });
  $$('.conte-choix').forEach(function (b) { b.addEventListener('click', function () { if (performance.now() - ne < 450) return; sons.clic(); conter(+b.dataset.h); }); });
  var p = memo.fait[age].length && $('.mission.prochaine'); if (p && p.scrollIntoView) p.scrollIntoView({ block: 'nearest' });
  derniere = prochaine < 0 ? 'Tu as tout réussi ! Rejoue quand tu veux.' : 'Choisis une histoire, ou la mission qui bouge.'; if (age === 4) dire(derniere);
}

/* ---------- les petites histoires (histoires.js) : ni note, ni points, ni « réussi » ----------
   Celles que l'on a lues sont gardées à part (jeu-emotions-journal) : cette clé ne compte pas dans le niveau du joueur. */
var LUES = CLE + '-journal', lues = [];
try { lues = JSON.parse(localStorage.getItem(LUES)) || []; if (!Array.isArray(lues)) lues = []; } catch (e) { lues = []; }
function rangHistoires() {
  return '<div class="chemin contes"><p class="ruban"><b aria-hidden="true">♥</b>Les petites histoires</p><div class="rang">' + Histoires[age].map(function (H, i) {
    var lue = lues.indexOf(age + H.id) >= 0;
    return '<button type="button" class="conte-choix" data-h="' + i + '" aria-label="Histoire : ' + typo(H.titre) + (lue ? ' (déjà lue)' : '') + '"><span class="pastille">' + P.perso(H.icone[0], H.icone[1], { tete: true, sansAnim: true }) + (lue ? '<i class="lue">' + D.O.coeur + '</i>' : '') + '</span><span class="nomm">' + esc(H.titre) + '</span></button>';
  }).join('') + '</div></div>';
}
function moi() { var j = joueur(); return j && JR.dessin ? JR.dessin(j) : P.perso('pilou', 'calme'); }
function conter(i) {
  nettoyer(); $('#etapes').hidden = true;
  var H = Histoires[age][i], essayes = [];
  zoneJeu.className = 'j-conte'; ecran('jeu');
  function tableau(p, boutons) {      // une page : l'image, ce qui se passe, et de quoi continuer
    fermerBulle();
    scene.innerHTML = '<div class="page"><div class="vignette conte n' + p.g.length + '">' + D.fond(H.lieu || '') + '<div class="troupe">' + p.g.map(function (x) {
      return '<div class="c-perso' + (x[0] === 'moi' ? ' moi' : '') + '">' + (x[0] === 'moi' ? moi() : P.perso(x[0], x[1])) + '</div>';
    }).join('') + (p.o ? '<div class="c-objet">' + D.O[p.o] + '</div>' : '') + '</div></div><p class="recit" aria-live="polite">' + esc(p.t) + '</p></div>';
    choix.innerHTML = '<div class="suites">' + boutons.map(function (b, k) { return '<button type="button" class="gros' + (k ? ' leger' : '') + '">' + esc(b[0]) + '</button>'; }).join('') + '</div>';
    var ne = performance.now();
    $$('.suites button', choix).forEach(function (b, k) { b.addEventListener('click', function () { if (performance.now() - ne < 350) return; sons.clic(); boutons[k][1](); }); });
  }
  function entete(t, q) { consigne(t, P.perso(q || H.icone[0], 'calme', { tete: true, sansAnim: true })); }
  function lire(t) { derniere = t; if (age === 4) dire(t); }
  function debut(n) {
    if (n >= H.debut.length) return ressent();
    entete(H.titre); tableau(H.debut[n], [['Et alors ?', function () { debut(n + 1); }]]); lire(H.debut[n].t);
  }
  function options(classe, liste, prendre) {
    choix.innerHTML = '<div class="options ' + classe + '">' + liste.join('') + '</div>';
    var ne = performance.now();
    $$('.opt', choix).forEach(function (b, k) { b.addEventListener('click', function () { if (performance.now() - ne < 350) return; sons.clic(); prendre(k); }); });
  }
  function ressent() {
    var r = H.ressent, soi = r.qui === 'moi', q = soi ? 'bao' : r.qui, p = H.debut[H.debut.length - 1];
    tableau(p, []);
    entete(soi ? 'Et toi, que sens-tu à ce moment-là ?' : 'Que ressent ' + nom(q) + ', à ton avis ?', q);
    options('visages sentir', Histoires.sentir[age].map(function (e) { return '<button type="button" class="opt">' + P.perso(q, e, { tete: true, sansAnim: true }) + '<b>' + Histoires.noms[e] + '</b></button>'; }), function () {
      // aucune réponse n'est fausse : on ne devine pas les gens, on les écoute
      var t = soi ? 'Merci de l’avoir dit. On peut sentir plusieurs choses en même temps.' : nom(q) + ' te confie : « ' + r.dit + ' »';
      tableau({ t: t, g: soi ? p.g : [[q, p.g.filter(function (x) { return x[0] === q; })[0] ? p.g.filter(function (x) { return x[0] === q; })[0][1] : H.icone[1]], ['moi', '']] }, [['Et maintenant ?', agir]]);
      entete(soi ? 'Ce que tu sens compte.' : 'Écoutons ' + nom(q) + '.', q); lire(t);
    });
  }
  function agir() {
    tableau(essayes.length ? { t: 'Que pourrait-on faire d’autre ?', g: H.debut[H.debut.length - 1].g, o: H.debut[H.debut.length - 1].o } : H.debut[H.debut.length - 1], []);
    entete(H.agir.q); lire(H.agir.q + ' ' + H.agir.c.map(function (c) { return c.t; }).join(', ou ') + '.');
    options('gestes', H.agir.c.map(function (c, k) { return '<button type="button" class="opt' + (essayes.indexOf(k) >= 0 ? ' essaye' : '') + '"><span class="geste">' + D.O[c.i] + '</span><b>' + esc(c.t) + '</b></button>'; }), function (k) {
      var c = H.agir.c[k]; if (essayes.indexOf(k) < 0) essayes.push(k);
      var b = [['La suite', fin]]; if (essayes.length < H.agir.c.length) b.push(['Essayer autre chose', agir]);
      entete(c.t); tableau({ t: c.dit, g: c.g, o: c.o || c.i }, b); lire(c.dit);
    });
  }
  function fin() {
    entete('Un peu plus tard…'); tableau(H.fin, [['Pour en parler ensemble', parler]]); lire(H.fin.t);
    if (lues.indexOf(age + H.id) < 0) { lues.push(age + H.id); try { localStorage.setItem(LUES, JSON.stringify(lues)); } catch (e) { /* mémoire pleine */ } }
  }
  function parler() {
    var n = (i + 1) % Histoires[age].length;
    entete('Pour en parler ensemble'); tableau({ t: H.parler, g: [H.icone.slice(0, 1).concat('joie1'), ['moi', '']], o: 'parole' }, [['Une autre histoire', function () { conter(n); }], ['Toutes les missions', carte]]); lire(H.parler);
  }
  debut(0);
}
function lancer(i) {
  nettoyer(); fautes = 0; numero = i; var def = liste[i];
  zoneJeu.className = 'j-' + def.jeu; ecran('jeu');
  JEUX[def.jeu](def);
}

/* ---------- la fin d'une mission, et le paquet de cartes au bout d'un chemin ---------- */
var suiteApres = null;
function finMission(def) {
  var i = numero, deja = fait(i), c = Math.floor(i / 5), k, tout = true, prochain = -1;
  if (!deja) { try { if (joueur()) JR.resultat(fautes <= (age === 9 ? 3 : 2)); } catch (e) { /* sans joueur */ } memo.fait[age].push(def.id); noter(); }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
  for (k = c * 5; k < c * 5 + 5; k++) if (!fait(k)) tout = false;
  for (k = 1; k <= liste.length; k++) if (!fait((i + k) % liste.length)) { prochain = (i + k) % liste.length; break; }
  suiteApres = { chemin: !deja && tout ? c : -1, prochain: prochain };
  chut(); fermerBulle();
  $('#badge').innerHTML = P.perso(def.icone[0], 'joie', { tete: true });
  $('.etoiles3').innerHTML = D.O.etoile + D.O.etoile + D.O.etoile;
  $('#bravoMission').textContent = typo('Mission ' + (i + 1) + ' : ' + def.titre);
  $('#savoir').textContent = typo(def.savoir);
  $('#suite').hidden = prochain < 0; 
  ouvrir('#bravo'); sons.bravo(); confettis();
  apres(700, function () { dire('Bravo ! ' + def.savoir + (age === 4 && prochain >= 0 ? ' Touche le gros bouton pour continuer.' : '')); });
  (prochain < 0 ? $('#versCarte') : $('#suite')).focus({ preventScroll: true });
}
function ouvrir(s) { var v = $(s); v.hidden = false; v.classList.remove('entre'); void v.offsetWidth; v.classList.add('entre'); }
function apresBravo(versProchain) {
  var s = suiteApres; if (!s) return; suiteApres = null;
  var aller = function () { if (versProchain && s.prochain >= 0) lancer(s.prochain); else carte(); };
  chut(); $('#bravo').hidden = true;
  if (s.chemin < 0) { aller(); return; }
  // un chemin entier vient d'être réussi pour la première fois : un paquet de cartes, une seule fois par chemin et par âge
  var adresse = '';
  try { adresse = window.Paquet && window.Paquet.donner ? (window.Paquet.donner(age === 4 ? '4' : '7', 'emotions-' + age + '-chemin-' + (s.chemin + 1)) || '') : ''; } catch (e) { adresse = ''; }
  var nomChemin = DATA.CHEMINS[age][s.chemin];
  $('#cadeauDessin').innerHTML = adresse ? D.O.paquet : D.O.etoile;
  $('#cadeauTitre').textContent = typo(adresse ? 'Un paquet de cartes pour toi !' : 'Chemin terminé !');
  $('#cadeauTexte').textContent = typo(adresse ? 'Tu es arrivé au bout de « ' + nomChemin + ' ». Voici un paquet de cartes à ouvrir.' : 'Tu es arrivé au bout de « ' + nomChemin + ' ». Les habitants te disent merci !');
  $('#ouvrir').hidden = !adresse; if (adresse) $('#ouvrir').href = adresse;
  ouvrir('#cadeau'); sons.bravo(); confettis(); dire($('#cadeauTitre').textContent);
  $('#continuer').onclick = function () { $('#cadeau').hidden = true; aller(); };
  (adresse ? $('#ouvrir') : $('#continuer')).focus({ preventScroll: true });
}

/* ---------- les confettis : une seule gerbe, courte ---------- */
function confettis() {
  if (calme) return;
  var cv = $('#confettis'), c = cv.getContext('2d'), w = cv.width = window.innerWidth, h = cv.height = window.innerHeight, t0 = 0, i;
  var COUL = ['#ff7d6b', '#7fd6c2', '#ffd166', '#b9a4f0', '#ff9fb5', '#97caf6'], ps = [];
  for (i = 0; i < 54; i++) ps.push({ x: w / 2 + (Math.random() - .5) * w * .3, y: h * .42, vx: (Math.random() - .5) * w * .9, vy: -h * (.35 + Math.random() * .6), r: 5 + Math.random() * 6, a: Math.random() * 6, c: COUL[i % 6] });
  cv.style.display = 'block';
  (function pas(t) {
    if (!t0) t0 = t; var s = (t - t0) / 1000, k;
    c.clearRect(0, 0, w, h);
    if (s > 1.9) { cv.style.display = 'none'; return; }
    for (k = 0; k < ps.length; k++) {
      var p = ps[k], x = p.x + p.vx * s, y = p.y + p.vy * s + h * .9 * s * s;
      c.globalAlpha = Math.max(0, 1 - s / 1.9); c.fillStyle = p.c;
      c.beginPath(); c.ellipse(x, y, p.r, p.r * .55, p.a + s * 5, 0, 6.283); c.fill();
    }
    requestAnimationFrame(pas);
  })(performance.now());
}

/* ---------- au démarrage ---------- */
function majSon() { corps.classList.toggle('muet', memo.muet); $('#son').setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
$('#pays').innerHTML = D.fond();
$('#dessin4').innerHTML = '<span class="duo">' + P.perso('pilou', 'joie') + P.perso('mina', 'surprise') + '</span>';
$('#dessinDeux').innerHTML = P.perso('nour', 'surprise', { tete: true }) + P.perso('bao', 'joie1', { tete: true });
$('#dessin7').innerHTML = '<span class="duo">' + P.perso('tom', 'fier') + P.perso('nour', 'inquiet') + '</span>';
$$('.age').forEach(function (b) { b.addEventListener('click', function () { entrer(serieDe(+b.dataset.age)); }); });
$('#plusFacile').addEventListener('click', function () { entrer(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { entrer(age === 4 ? 7 : 9); });
$('#changer').addEventListener('click', function () { sons.clic(); nettoyer(); ecran('accueil'); });
$('#maison').addEventListener('click', function () { sons.clic(); carte(); });
['#redire', '#reecouter'].forEach(function (s) { $(s).addEventListener('click', function () { var t = $('#bulle').classList.contains('ouverte') ? $('#bulleTexte').textContent : derniere; if (memo.muet) { memo.muet = false; noter(); majSon(); } dire(t); }); });
$('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) chut(); else sons.clic(); });
$('#suite').addEventListener('click', function () { sons.clic(); apresBravo(true); });
$('#versCarte').addEventListener('click', function () { sons.clic(); apresBravo(false); });
document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && corps.dataset.ecran === 'jeu' && $('#bravo').hidden && $('#cadeau').hidden) carte(); });
window.addEventListener('pagehide', chut);
document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
  if (document.hidden) { chut(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
});
if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
majSon(); ecran('accueil');
})();
