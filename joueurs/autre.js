/* Comprendre l'autre : un moment par jeu (jeu-…/autre.html), jamais une leçon. Quelqu'un se conduit d'une façon étonnante ; l'enfant parie, regarde, demande,
 * se met à sa place, puis décide, et voit ce que chaque décision change. Rien n'est noté : un choix qui n'aide pas montre autre chose, et l'on essaie autrement.
 * Une page charge joueurs.js, autre.css, ce fichier, les dessins du jeu, puis son histoire (jeu-…/autre.js), qui appelle Autre.jouer({
 *   cle      la clé de la partie du jeu ; l'histoire finie s'écrit dans cle + '-autre' { faits: { id: 1 } }, et joueurs.js en fait des points
 *   id, titre, qui (son nom), retour (le nom du jeu),
 *   scene(etat)   le dedans d'un dessin de 400 sur 300, pour chaque état cité plus bas
 *   etonne   { s, t }                                      ce qui étonne
 *   pari     { q, choix: [[texte, ce qu'on en dit une fois qu'on sait] × 3] }
 *   regarde  { s, t, points: [[x, y, ce que l'on voit, nom] × 2 ou 3] }
 *   demande  { s, q, choix: [[question, réponse, 1 si elle ouvre, état]] }
 *   place    { s, bouton, t, puis: { s, de, bouton, t } (une autre place, facultatif), essai: { q, choix: [[texte, réponse, 1 si juste]] } (facultatif) }
 *   decide   { q, choix: [[texte, ce qui arrive, 1 si cela ouvre un chemin, état]] }
 *   vrai     { s, q, choix: [texte × 3], bon: rang, t, doute (facultatif) }
 *   relie    une phrase vraie qui relie à un autre sujet
 * }). Contrôle : joueurs/outils/autre-verifier.js (appelé par le verifier.js de chaque jeu) et joueurs/outils/autre.js, le robot qui joue tout en se trompant exprès. */
(function (R) {
  'use strict';
  var METHODE = 'Regarder, demander, puis décider : cela marche partout.';
  // les moments des jeux : une histoire finie dans l'un, et la méthode n'est plus redite dans les autres
  var CLES = ['metiers-progres', 'pompiers-v1', 'poste-v1', 'route-progres', 'course-dragons-1', 'echecs-royaume'];
  var ENCRE = '#2b2140';

  /* ---------- dessiner quelqu'un : debout, les pieds en (x, y), haut de 118 à l'échelle 1 ---------- */
  function trait(d, c, w, e) { return '<path d="' + d + '" fill="none" stroke="' + e + '" stroke-width="' + (w + 4) + '" stroke-linecap="round" stroke-linejoin="round"/><path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
  var COIFFES = {
    court: 'M-18-98Q-20-120 0-121 20-120 18-98 14-108 4-109-8-108-13-104Z',
    long: 'M-18-96Q-22-122 0-122 22-122 18-96L22-72Q15-68 13-76L14-100Q4-110-12-102L-13-76Q-15-68-22-72Z',
    boucle: 'M-19-94Q-27-104-18-111-17-123-5-122 5-129 13-120 25-117 20-105 25-98 18-94 16-105 5-106-9-107-14-101Z',
    chignon: 'M-18-97Q-20-120 0-121 20-120 18-97 13-109 0-109-13-109-18-97ZM-7-120a8 8 0 1 1 14 0Z',
    ras: 'M-17-102Q-16-119 0-119 16-119 17-102 8-111 0-111-8-111-17-102Z'
  };
  // o : { x, y, s, peau, cheveux, coiffe, haut, bas, mains: [[x, y], [x, y]], humeur, regard (-1, 0, 1), tourne, plus (dessous), dessus, encre }
  function perso(o) {
    var e = o.encre || ENCRE, m = o.mains || [[-24, -44], [24, -44]], r = (o.regard || 0) * 2.4, h = o.humeur || 'calme', S = ' stroke="' + e + '" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round"';
    function bras(i) { var c = i ? 1 : -1, a = 'M' + c * 13 + '-68Q' + (c * 13 + m[i][0]) / 2 * 1.25 + ' ' + ((-68 + m[i][1]) / 2 + 5) + ' ' + m[i][0] + ' ' + m[i][1]; return trait(a, o.haut, 8, e) + '<circle cx="' + m[i][0] + '" cy="' + m[i][1] + '" r="5" fill="' + o.peau + '"' + S + '/>'; }
    var bouche = { calme: 'M-5-86q5 3 10 0', joie: 'M-6-88q6 8 12 0Z', peur: 'M-4-84q4-5 8 0', triste: 'M-5-84q5-4 10 0', ronde: 'M-3-85a3 3.600 0 1 0 6 0 3 3.600 0 1 0-6 0Z' }[h];
    var sourcils = { peur: 'M-11-103l6-3M11-103l-6-3', triste: 'M-11-103l6-2M11-103l-6-2', ronde: 'M-11-106h5M11-106h-5' }[h] || 'M-11-104q3-2 6 0M5-104q3-2 6 0';
    return '<g transform="translate(' + o.x + ' ' + o.y + ') scale(' + (o.tourne ? -1 : 1) * (o.s || 1) + ' ' + (o.s || 1) + ')">' + (o.plus || '')
      + trait('M-7-38L-8-5', o.bas, 10, e) + trait('M7-38L8-5', o.bas, 10, e) + '<path d="M-17 0q0-7 9-7 6 0 6 7zM17 0q0-7-9-7-6 0-6 7z" fill="' + e + '"/>'
      + '<path d="M-15-74Q0-81 15-74L17-34Q0-29-17-34Z" fill="' + o.haut + '"' + S + '/>' + bras(0) + bras(1)
      + '<path d="M-5-82h10v8h-10z" fill="' + o.peau + '"' + S + '/><ellipse cx="0" cy="-97" rx="16.500" ry="18.500" fill="' + o.peau + '"' + S + '/>'
      + '<path d="' + (COIFFES[o.coiffe] || COIFFES.court) + '" fill="' + o.cheveux + '"' + S + '/><ellipse cx="' + (-6.500 + r) + '" cy="-96" rx="1.900" ry="2.700" fill="' + e + '"/><ellipse cx="' + (6.500 + r) + '" cy="-96" rx="1.900" ry="2.700" fill="' + e + '"/>'
      + '<path d="' + sourcils + '" fill="none" stroke="' + e + '" stroke-width="1.800" stroke-linecap="round"/><path d="' + bouche + '" fill="' + (h === 'joie' || h === 'ronde' ? '#8d2f3a' : 'none') + '" stroke="' + e + '" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>' + (o.dessus || '') + '</g>';
  }
  // une bulle ; lignes : le texte déjà coupé ; pointe : où va la queue ; pense : des ronds au lieu d'une queue
  function bulle(x, y, l, h, lignes, pointe, pense, taille) {
    var t = taille || 15, S = ' fill="#fff" stroke="' + ENCRE + '" stroke-width="2.4"', q = '';
    if (pointe && pense) q = '<circle cx="' + (x + (pointe[0] - x) * .55) + '" cy="' + (y + (pointe[1] - y) * .62) + '" r="6"' + S + '/><circle cx="' + (x + (pointe[0] - x) * .8) + '" cy="' + (y + (pointe[1] - y) * .84) + '" r="3.600"' + S + '/>';
    if (pointe && !pense && Math.abs(pointe[0] - x) > l / 2) {      // la queue sort par le côté
      var c = pointe[0] < x ? -1 : 1, b = x + c * l / 2; pense = true; q = '<path d="M' + (b - c * 6) + ' ' + (y - 9) + 'L' + pointe[0] + ' ' + pointe[1] + 'L' + (b - c * 6) + ' ' + (y + 7) + '"' + S + ' stroke-linejoin="round"/>';
    }
    var haut = pointe && pointe[1] < y, bord = haut ? y - h / 2 : y + h / 2, px = pointe ? Math.max(x - l / 2 + 22, Math.min(x + l / 2 - 22, pointe[0])) : 0;
    return q + '<rect x="' + (x - l / 2) + '" y="' + (y - h / 2) + '" width="' + l + '" height="' + h + '" rx="' + Math.min(18, h / 2) + '"' + S + '/>'
      + (pointe && !pense ? '<path d="M' + (px - 8) + ' ' + bord + 'L' + pointe[0] + ' ' + pointe[1] + 'L' + (px + 8) + ' ' + bord + '" fill="#fff" stroke="' + ENCRE + '" stroke-width="2.4" stroke-linejoin="round"/><path d="M' + (px - 7) + ' ' + (bord + (haut ? 2 : -2)) + 'h14" stroke="#fff" stroke-width="4"/>' : '')
      + lignes.map(function (s, i) { return '<text x="' + x + '" y="' + (y + (i - (lignes.length - 1) / 2) * t * 1.15 + t * .35) + '" text-anchor="middle" font-size="' + t + '" font-weight="700" fill="' + ENCRE + '">' + s + '</text>'; }).join('');
  }
  R.Autre = { perso: perso, bulle: bulle, trait: trait, ENCRE: ENCRE, METHODE: METHODE, CLES: CLES, jouer: function (H) { R.Autre.HISTOIRE = H; if (typeof document !== 'undefined') lancer(H); return H; } };
  if (typeof module === 'object') module.exports = R.Autre;

  /* ---------- la page ---------- */
  var OEIL = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M2.500 12Q12 2.500 21.500 12 12 21.500 2.500 12Z"/><circle cx="12" cy="12" r="3.200" class="p"/></svg>', PARLE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 4.500h16v11h-8.500l-5 4v-4H4z"/><path d="M9.500 8.500q.3-1.800 2.500-1.800t2.400 1.700q0 1.200-2.300 2.100M12.100 13h.01"/></svg>', FOURCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 21v-7Q12 9 5 7M12 14Q12 9 19 7M8 4 4.500 7 8 10.500M16 4l3.500 3L16 10.500"/></svg>';
  function typo(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/ ([−+=]) (?=\d)/g, '\u00a0$1\u00a0').replace(/-(t)-(?=il|elle|on)/g, '-\u2060$1-\u2060'); }
  function lancer(H) {
    var D = document, $ = function (i) { return D.getElementById(i); }, J = R.Joueurs, muet = false, cle = H.cle + '-autre', dit = '', parle = 0, ici = 0, vus = {}, tentes = {}, pari = -1, verrou = 0;
    function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
    function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
    function faits(k) { var f = lire(k + '-autre').faits; return f && typeof f === 'object' && !Array.isArray(f) ? f : {}; }
    try { JSON.parse(localStorage.getItem(cle)); } catch (e) { try { localStorage.removeItem(cle); } catch (e2) { /* sans mémoire */ } }      // une mémoire illisible empêcherait les points de compter
    var reglage = lire(cle + '-son'); muet = 'muet' in reglage ? !!reglage.muet : !!lire(H.cle).muet;
    var dejaDit = CLES.some(function (k) { return Object.keys(faits(k)).length > 0; });
    D.title = H.titre;
    D.body.innerHTML = '<header><a id="retour" href="./">' + '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M14.500 5 8 12l6.500 7"/></svg><span></span></a><h1></h1>'
      + '<button type="button" id="redire" aria-label="Réécouter"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 5h16v11h-8l-5 4v-4H4zM8.500 10.500h.01M12 10.500h.01M15.500 10.500h.01"/></svg></button>'
      + '<button type="button" id="son"><svg viewBox="0 0 24 24" aria-hidden="true"><path class="p" d="M4 9.500h4l5-4v13l-5-4H4z"/><path class="ondes" d="M16 9q2 3 0 6M18.500 6.500q4 5.500 0 11"/><path class="croix" d="M16 9l5 6M21 9l-5 6"/></svg></button></header>'
      + '<main><div id="gauche"><div id="cadre"><div id="scene"></div><div id="points"></div><p id="chez" hidden></p></div><ol id="pas" aria-label="Où j’en suis"><li>' + OEIL + '<span>Regarder</span></li><li>' + PARLE + '<span>Demander</span></li><li>' + FOURCHE + '<span>Décider</span></li></ol></div><section id="panneau" aria-live="polite"></section></main>';
    $('retour').querySelector('span').textContent = H.retour; D.querySelector('h1').textContent = H.titre;
    function taire() { parle++; try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
    function dire(t) {
      dit = t || dit; taire(); if (muet || !dit || !R.speechSynthesis || !R.SpeechSynthesisUtterance) return; var moi = parle;
      setTimeout(function () { if (moi !== parle) return; try { var u = new SpeechSynthesisUtterance((R.Langues && R.Langues.dit || function (e, d) { return d; })(dit, dit.replace(/[«»]/g, ''))), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); })[0]; u.lang = 'fr-FR'; u.rate = .95; if (v) u.voice = v; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }, 60);
    }
    var ctx = null;
    function note(l) { if (muet) return; try { ctx = ctx || new (R.AudioContext || R.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .1; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(.12, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .28); o.connect(g).connect(ctx.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans son */ } }
    function dessine(etat, chez) {
      var s = $('scene'); if (s.dataset.etat !== etat) { s.dataset.etat = etat; s.innerHTML = '<svg viewBox="0 0 400 300" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + H.scene(etat) + '</svg>'; }
      $('chez').hidden = !chez; $('chez').textContent = chez ? typo(chez) : ''; $('cadre').className = chez ? 'place' : etat === H.vrai.s ? 'petit' : ''; $('points').innerHTML = '';
    }
    function etape(n, fini) { [].forEach.call($('pas').children, function (l, i) { l.className = i < n || fini ? 'fait' : i === n ? 'ici' : ''; }); }
    function bouton(t, classe, f) { var b = D.createElement('button'); b.type = 'button'; b.className = classe; b.textContent = typo(t); b.onclick = function (e) { if (e.isTrusted && Date.now() < verrou) return; f(b); }; $('panneau').appendChild(b); return b; }
    // un écran : une phrase, puis ce que l'on peut toucher. Un double toucher ne saute rien.
    function ecran(t, plus) { verrou = Date.now() + 260; var p = $('panneau'); p.innerHTML = ''; p.className = ''; var e = D.createElement('p'); e.className = 'dit'; e.textContent = typo(t); p.appendChild(e); p.scrollTop = 0; dire(t + (plus ? ' ' + plus : '')); return e; }
    function choix(l, f, classe) { l.forEach(function (c, i) { var b = bouton(c, 'choix' + (classe ? ' ' + classe(i) : ''), function (b) { f(i, b); }); b.dataset.i = i; }); }
    function lus(l) { return l.join('. ').replace(/([?!.»])\. /g, '$1 '); }

    function debut() { ici = 0; vus = {}; tentes = {}; pari = -1; etape(-1); dessine(H.etonne.s); ecran(H.etonne.t); bouton('Pourquoi ?', 'suite', parier); }
    function parier() { var l = H.pari.choix.map(function (c) { return c[0]; }); note([440]); ecran(H.pari.q, lus(l)); choix(l, function (i) { pari = i; note([523, 659]); regarder(); }); }
    function regarder() {
      etape(0); dessine(H.regarde.s); ecran(H.regarde.t); var reste = H.regarde.points.length;
      H.regarde.points.forEach(function (p, i) {
        var b = D.createElement('button'); b.type = 'button'; b.className = 'loupe'; b.dataset.i = i; b.setAttribute('aria-label', 'Regarder : ' + p[3]); b.style.left = p[0] / 4 + '%'; b.style.top = p[1] / 3 + '%'; b.innerHTML = OEIL; $('points').appendChild(b);
        b.onclick = function () { if (!b.classList.contains('vu')) { reste--; b.classList.add('vu'); } note([587, 740]); ecran(p[2]); if (!reste) bouton('Je demande', 'suite', demander); };
      });
    }
    function demander() {
      etape(1); dessine(H.demande.s); var l = H.demande.choix.map(function (c) { return c[0]; }); ecran(H.demande.q, lus(l));
      choix(l, function (i) { var c = H.demande.choix[i]; vus['d' + i] = 1; dessine(c[3] || H.demande.s); note(c[2] ? [523, 784] : [330]); ecran(c[1]); if (c[2]) bouton(H.place.bouton, 'suite pieds', place); else bouton('Demander autrement', 'suite', demander); }, function (i) { return vus['d' + i] ? 'vu' : ''; });
    }
    function place() {
      dessine(H.place.s, 'À la place ' + H.de); note([392, 494, 587]); var x = H.place.essai;
      if (!x) {
        ecran(H.place.t); var u = H.place.puis; if (!u) { bouton('Je décide', 'suite', decider); return; }
        bouton(u.bouton, 'suite pieds', function () { dessine(u.s, 'À la place ' + u.de); note([392, 494, 587]); ecran(u.t); bouton('Je décide', 'suite', decider); }); return;
      }
      ecran(H.place.t + ' ' + x.q, lus(x.choix.map(function (c) { return c[0]; }))); choix(x.choix.map(function (c) { return c[0]; }), function (i) {
        var c = x.choix[i]; note(c[2] ? [523, 784] : [330]); ecran(c[1]); if (c[2]) { dessine(x.s || H.place.s, 'À la place ' + H.de); bouton('Je décide', 'suite', decider); } else bouton('Essayer encore', 'suite', place); });
      $('panneau').className = 'court';
    }
    function decider(encore) {
      etape(2); dessine(H.decide.s || H.demande.s); var l = H.decide.choix.map(function (c) { return c[0]; }), avant = encore === true || pari < 0 ? '' : H.pari.choix[pari][1] + ' ';
      ecran(avant + H.decide.q, lus(l)); choix(l, function (i) {
        var c = H.decide.choix[i]; tentes[i] = 1; dessine(c[3]); note(c[2] ? [523, 659, 784] : [370, 330]); ecran(c[1]);
        if (H.decide.choix.some(function (c, k) { return tentes[k] && c[2]; })) { bouton('La suite', 'suite', vrai); if (Object.keys(tentes).length < l.length) bouton('Et si j’avais fait autrement ?', 'autre', function () { decider(true); }); } else bouton('Essayer autrement', 'suite', function () { decider(true); });
      }, function (i) { return tentes[i] ? 'vu' : ''; });
    }
    function vrai() {
      etape(3, true); dessine(H.vrai.s); var e = ecran('Une histoire vraie. ' + H.vrai.q, lus(H.vrai.choix)); e.innerHTML = '<b class="ruban"></b><span></span>'; e.firstChild.textContent = H.vrai.legende || 'Une histoire vraie'; e.lastChild.textContent = typo(H.vrai.q); if (H.vrai.legende) dire(H.vrai.legende + '. ' + H.vrai.q + ' ' + lus(H.vrai.choix));
      choix(H.vrai.choix, function (i) { note([523, 659, 784]); var t = (i === H.vrai.bon ? 'Bien vu ! ' : '') + H.vrai.t; dessine(H.vrai.apres || H.vrai.s); ecran(t); if (H.vrai.doute) { var d = D.createElement('p'); d.className = 'doute'; d.textContent = typo(H.vrai.doute); $('panneau').appendChild(d); dire(t + ' ' + H.vrai.doute); } bouton('La fin', 'suite', fin); });
    }
    function fin() {
      dessine(H.fin || H.vrai.s); note([523, 659, 784, 1047]); var t = (dejaDit ? '' : METHODE + ' ') + H.relie, m = lire(cle), f = faits(H.cle); ecran(t); f[H.id] = 1; m.faits = f; ecrire(cle, m);
      var a = D.createElement('a'); a.className = 'suite'; a.id = 'revenir'; a.href = './'; a.textContent = 'Revenir au jeu'; $('panneau').appendChild(a); bouton('Encore une fois', 'autre', function () { dejaDit = true; debut(); });
    }
    function majSon() { $('son').setAttribute('aria-pressed', muet); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
    $('son').onclick = function () { muet = !muet; ecrire(cle + '-son', { muet: muet }); majSon(); if (muet) taire(); else dire(); }; majSon();
    $('redire').onclick = function () { if (muet) { muet = false; ecrire(cle + '-son', { muet: false }); majSon(); } dire(); };
    R.addEventListener('pagehide', taire); D.addEventListener('visibilitychange', function () { if (D.hidden) taire(); });
    debut();
  }
})(typeof window === 'undefined' ? globalThis : window);
