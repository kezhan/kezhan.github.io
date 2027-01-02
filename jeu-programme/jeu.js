/* Le cahier de l'école : la page des lignes du programme, et l'écran où l'on joue une ligne.
 * Gardé dans « cahier-ecole » : { faits: { 'fr-cp-maths/compter': étoiles 1 à 3 }, muet,
 *   controles: [{ t date, p programme, i partie (-1 : toutes ; -2 : préparé par un parent, avec x, nom et r, joueurs/prepares.js), n questions, j justes, s secondes, c 1 si chronométré }], su: { ligne: [date, 1 juste ou 0] } au dernier contrôle,
 *   main: '' (pas encore choisi), 'main' ou 'clavier' : comment l'enfant préfère répondre quand on lui propose d'écrire (a-la-main.js),
 *   classe: la page ouverte, pages: { matière: la page choisie dans cette matière } }. Cinq questions par ligne, de la plus simple à la plus dure.
 * Le premier essai seul compte ; après une erreur on explique, après deux on montre. L'avis va au moteur de niveau (Joueurs.resultat) avant l'écriture de la sauvegarde. */
(function () {
  'use strict';
  var CLE = 'cahier-ecole', X = window.Exos, P = window.Programmes, JR = window.Joueurs, NB = 5;
  var $ = function (s, d) { return (d || document).querySelector(s); }, $$ = function (s, d) { return [].slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)'), PRESSE = /[?&]presse\b/.test(location.search);
  var memo = { faits: {}, muet: false, main: '', controles: [], su: {}, classe: '', pages: {} };
  try { var lu = JSON.parse(localStorage.getItem(CLE)); if (lu && typeof lu === 'object') { if (lu.faits && typeof lu.faits === 'object') Object.keys(lu.faits).forEach(function (l) { var n = Math.round(+lu.faits[l]); if (n >= 1 && n <= 3) memo.faits[l] = n; }); memo.muet = !!lu.muet; if (/^(main|clavier)$/.test(lu.main)) memo.main = lu.main; if (typeof lu.classe === 'string') memo.classe = lu.classe; if (lu.pages && typeof lu.pages === 'object') Object.keys(lu.pages).forEach(function (m) { if (typeof lu.pages[m] === 'string') memo.pages[m] = lu.pages[m]; }); if (Array.isArray(lu.controles)) memo.controles = lu.controles.filter(function (c) { return c && c.t > 0 && c.n > 0 && c.j >= 0 && c.j <= c.n; }); if (lu.su && typeof lu.su === 'object') Object.keys(lu.su).forEach(function (l) { var v = lu.su[l]; if (Array.isArray(v) && v[0] > 0) memo.su[l] = [v[0], v[1] ? 1 : 0]; }); } } catch (e) { /* mémoire refusée ou abîmée : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }

  /* ---------- sons et voix ---------- */
  var ctx = null, voix = null;
  function note(f, t0, d, v) { if (memo.muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); var t = ctx.currentTime + t0, o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.value = f; g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(v || 0.12, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + d); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + d + 0.05); } catch (e) { /* pas de son */ } }
  var SON = { coup: function () { note(150, 0, 0.22, 0.3); note(95, 0.01, 0.3, 0.25); }, tic: function () { note(900, 0, 0.05, 0.05); }, oui: function () { [784, 1046, 1318].forEach(function (f, i) { note(f, i * 0.09, 0.45); }); }, non: function () { note(392, 0, 0.16, 0.08); note(330, 0.13, 0.22, 0.08); }, fete: function () { [523, 659, 784, 1046, 880, 1046, 1318].forEach(function (f, i) { note(f, i * 0.13, 0.5); }); } };
  function choisirVoix() { try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { /* pas de voix */ } consigne(); }
  // la voix dit une phrase, ou une suite de [phrase, bouton à montrer pendant qu'elle le nomme]
  var parole = 0, enCours = [];
  function montrer(k) { $$('#scene .nomme').forEach(function (b) { b.classList.remove('nomme'); }); var b = !k ? null : $('#scene [data-k="' + k + '"]'); if (b) b.classList.add('nomme'); }
  function taire() { parole++; enCours = []; try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } montrer(''); }
  // ce que la voix dit : les signes en mots
  var UNITES = { km: 'kilomètre', cm: 'centimètre', m: 'mètre', kg: 'kilogramme', g: 'gramme', dm: 'décimètre', mm: 'millimètre', t: 'tonne', L: 'litre', dL: 'décilitre', cL: 'centilitre', h: 'heure', min: 'minute', dam: 'décamètre', hm: 'hectomètre', mg: 'milligramme', mL: 'millilitre', hL: 'hectolitre', s: 'seconde' }, AU = { '²': ' carré', '³': ' cube' };
  function parle(t) {
    if (prog.max > 1e6) t = t.replace(/(\d)\u00a0(?=\d{3}(?!\d))/g, '$1');      // « 12 345 678 » se dit d'un coup
    return t.replace(/<[^>]*>/g, ' ').replace(/\u2060/g, '').replace(/[\u00a0\u202f]/g, ' ').replace(prog.max > 10000 ? /(^|[^\d ] ?|[^\d] )(\d{1,3}) (\d{3})(?!\d)/g : /(^|[^\d ] ?|[^\d] )(\d{1,2}) (\d{3})(?!\d)/g, '$1$2$3').replace(/(\d+),(\d\d) ?€/g, function (x, e, c) { return e + (+e > 1 ? ' euros ' : ' euro ') + (+c ? 'et ' + +c + (+c > 1 ? ' centimes' : ' centime') : ''); }).replace(/(\d+)\s*€/g, function (x, n) { return n + (+n > 1 ? ' euros' : ' euro'); })
      .replace(/(\d+)\/(\d+)/g, function (x, n, d) { return X.fraction ? X.fraction(+n, +d) : x; }).replace(/ − /g, ' moins ').replace(/ \+ /g, ' plus ').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/ = /g, ' égale ').replace(/ < /g, ' plus petit que ').replace(/ > /g, ' plus grand que ')
      .replace(/(\d+) (km|m|dm|cm)([²³])/g, function (x, n, u, e) { return n + ' ' + UNITES[u] + (+n > 1 ? 's' : '') + AU[e] + (+n > 1 ? 's' : ''); }).replace(/(^| )(km|m|dm|cm)([²³])/g, function (x, d, u, e) { return d + UNITES[u] + 's' + AU[e] + 's'; }).replace(/(\d+) ?°(?! ?C)/g, function (x, n) { return n + (+n > 1 ? ' degrés' : ' degré'); }).replace(/^°$/, 'degrés').replace(/ %/g, ' pour cent').replace(/\[([A-Z])([A-Z])\]/g, '$1 $2')
      .replace(/(\d+) (km|hm|dam|dm|cm|mm|m|kg|mg|g|t|hL|dL|cL|mL|L|h|min|s)(?![\wà-ÿ’])/g, function (x, n, u) { return n + ' ' + UNITES[u] + (+n > 1 ? 's' : ''); }).replace(/^(km|hm|dam|dm|cm|mm|m|kg|mg|g|t|hL|dL|cL|mL|L|h|min|s)$/, function (u) { return UNITES[u]; });
  }
  /* Dans une autre langue, les pages de français gardent leurs mots et leurs textes en français, et disent leurs consignes dans la langue de l'enfant (joueurs/textes/LANGUE/cahier-francais.js, la table « question » ; cahier-francais-gestes.js, la table « gestes »). */
  var exercice = false;
  function deFrancais() { return etrangere() && prog.matiere === 'Français' && traduit(prog); }
  function redit(e) { return deFrancais() && e.brut || e.textContent; }
  function ecrire(e, t) { t = propre(t); e.brut = t; if (!deFrancais()) { e.textContent = t; return; } e.innerHTML = (LANG.consigne(t, 'question') || [[t, true]]).map(function (m) { return '<span lang="' + (m[1] ? 'fr' : LANG.langue) + '">' + esc(m[0]) + '</span>'; }).join(' '); }
  function enDeuxLangues(t, table) { var l = LANG.consigne(t, table); return l ? l.map(function (m) { return m[1] ? '\u201c' + parle(m[0]).replace(/[\u201c\u201d]/g, '') + '\u201d' : m[0]; }).join(' ') : ''; }
  function dire(t, table) {
    if (memo.muet || !window.speechSynthesis || !window.SpeechSynthesisUtterance || document.hidden) return; taire(); var moi = parole;
    try { (Array.isArray(t) ? t : [[t, '']]).forEach(function (m) { var v = parle(m[0]); if (LANG) LANG.dit(m[0], v); var u = new SpeechSynthesisUtterance(v); if ((exercice || table === 'question') && deFrancais()) u.consigne = enDeuxLangues(m[0], table || 'question'); u.lang = 'fr-FR'; u.rate = 0.92; if (voix) u.voice = voix; if (m[1]) { u.onstart = function () { if (moi === parole) montrer(m[1]); }; u.onend = function () { if (moi === parole) montrer(''); }; } enCours.push(u); speechSynthesis.speak(u); }); } catch (e) { /* pas de voix */ }
  }
  choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* vieux navigateur */ }

  var minuteries = [];
  function plusTard(f, ms) { minuteries.push(setTimeout(f, PRESSE ? Math.min(ms, 30) : ms)); }
  function arreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); }

  /* ---------- les essais en vrai : un parent dit oui dans son espace, et les points arrivent (joueurs/missions.js) ---------- */
  var M = window.Missions;
  function essai(l) { var j = joueur(), m = j && M ? M.une(j.id, 'ecole/' + l.cle) : null; return m ? { attend: m.attend, fois: m.fois } : { attend: false, fois: 0 }; }
  function peindreEssai(z, l) {
    var j = joueur(), e = essai(l); z.innerHTML = '';
    if (!j || !M) { z.innerHTML = '<p class="petit">Choisis ton personnage pour gagner des points avec tes essais.</p>'; return; }
    if (e.attend) { z.innerHTML = '<p class="petit">Montre ton essai à un grand : c’est lui qui dit oui, et tes points arrivent.</p><a class="btn clair" href="../joueurs/parents.html">Je suis un grand</a>'; return; }
    if (e.fois) z.innerHTML = '<p class="petit">Déjà réussi en vrai ✓ Tu peux recommencer.</p>';
    var b = bouton('Je l’ai essayé !', '', function () {
      z.innerHTML = '<p class="petit">Alors, avant d’essayer, tu avais deviné ?</p><div class="constat"></div>'; dire('Alors, avant d’essayer, tu avais deviné ?');
      [['Oui, juste !', 1], ['Presque', 2], ['Non, surprise !', 3]].forEach(function (x) { $('.constat', z).appendChild(bouton(x[0], 'clair', function () { if (M.essayer(j.id, 'ecole/' + l.cle, l.nom, l.vrai, x[1])) { SON.oui(); peindreEssai(z, l); dire('Bravo ! Montre ton essai à un grand.'); } else z.innerHTML = '<p class="petit">Il y a déjà trop de choses à montrer. Va d’abord voir un grand.</p>'; })); });
    }); b.id = 'essaye'; z.appendChild(b);
  }

  /* ---------- la page du cahier ---------- */
  var prog = P[0], lignes = [];
  /* Une autre langue : les questions d'une page sont dans joueurs/textes/LANGUE/cahier-fr-gs-maths.js (et les mots de toutes dans cahier-mots.js), demandées quand on ouvre la page. Sans ce fichier, elles restent en français, marquées comme telles, et la page le dit. */
  var LANG = window.Langues, traduits = {};
  function etrangere() { return !!(LANG && LANG.active); }
  function traduit(p) { return !etrangere() || LANG.a(p.matiere === 'Français' ? 'cahier-francais' : 'cahier-' + p.id); }
  function enFrancais() { return traduit(prog) && !deFrancais() ? '' : ' lang="fr"'; }
  // les maths d'une classe relisent les phrases des classes d'avant, du CP au CM2 (la même règle est dans outils/phrases.js)
  function textesDe(id) { var c = ['fr-cp-maths', 'fr-ce1-maths', 'fr-ce2-maths', 'fr-cm1-maths', 'fr-cm2-maths'], i = c.indexOf(id); if (/-francais$/.test(id)) return ['cahier-francais', 'cahier-francais-gestes']; return ['cahier-mots', 'cahier-gestes', 'cahier-histoires'].concat((i < 0 ? [id] : c.slice(0, i + 1)).map(function (x) { return 'cahier-' + x; })); }
  function avecTextes(p, suite) {      // tout de suite en français, ou si ces textes sont déjà là
    var t = traduits[p.id]; if (!etrangere() || !traduit(p)) { suite(); return; } if (t === true) { LANG.remettre(textesDe(p.id)); suite(); return; } if (t) { t.push(suite); return; } t = traduits[p.id] = [suite];
    LANG.avec(textesDe(p.id), function () { traduits[p.id] = true; LANG.remettre(textesDe(prog.id)); t.forEach(function (f) { f(); }); });
  }
  function charger(p) { prog = p; avecTextes(p, function () { }); lignes = []; p.parties.forEach(function (pa, i) { pa.lignes.forEach(function (l) { lignes.push({ cle: p.id + '/' + l[0], id: l[0], nom: l[1], texte: l[2], exo: l[3], jeu: l[4], vrai: l[5], partie: i }); }); }); }
  /* Le pays et la classe. « fr-cp-maths » : le pays, puis la classe, décrits dans pays/fr.js. On ne montre que ce qui a un programme.
   * La classe ouverte : celle d'une adresse ; sinon la dernière choisie par l'enfant, gardée avec son personnage ; sinon celle qui lui va. */
  var PAYS = (window.PaysEcole || []).filter(function (c) { return P.some(function (p) { return p.id.split('-')[0] === c.id; }); });
  function classe(id) { return P.filter(function (p) { return p.id === id; })[0]; }
  function pays(p) { return PAYS.filter(function (c) { return c.id === p.id.split('-')[0]; })[0]; }
  function rang(p) { return pays(p).classes.filter(function (c) { return c[0] === p.id.split('-')[1]; })[0][2]; }      // l'ordre des classes, le même d'un pays à l'autre ; jamais montré
  // les pages d'un pays dans une matière ; s'il n'y en a pas, celles de sa première matière
  function matieres(c) { var t = []; P.forEach(function (p) { if (pays(p) === c && t.indexOf(p.matiere) < 0) t.push(p.matiere); }); return t; }
  function deCePays(c, m) { var t = matieres(c); m = m || prog.matiere; if (t.indexOf(m) < 0) m = t[0]; return P.filter(function (p) { return pays(p) === c && p.matiere === m; }).sort(function (a, b) { return rang(a) - rang(b); }); }
  // les jeux du site qui travaillent une matière : ceux que citent ses lignes, et le cahier lui-même
  var JEUX = {}; P.forEach(function (p) { var t = JEUX[p.matiere] = JEUX[p.matiere] || ['jeu-programme']; p.parties.forEach(function (pa) { pa.lignes.forEach(function (l) { if (l[4] && t.indexOf(l[4]) < 0) t.push(l[4]); }); }); });
  // une classe est derrière lui quand presque toutes ses lignes sont réussies ici, ou presque tous ses calculs sus dans les autres jeux (joueurs/calcul.js)
  function acquise(p, j) {
    var n = 0, f = 0, vus; p.parties.forEach(function (pa) { pa.lignes.forEach(function (l) { n++; if (memo.faits[p.id + '/' + l[0]]) f++; }); }); if (f >= 0.8 * n) return true;
    try { vus = window.Calcul && p.matiere === 'Mathématiques' ? Calcul.bilan(j.id).filter(function (s) { return s.vu && s.age >= rang(p) && s.age < rang(p) + 1; }) : []; } catch (e) { vus = []; } return vus.length >= 6 && vus.filter(function (s) { return s.m >= 0.8; }).length >= 0.85 * vus.length;
  }
  // la page qui lui va, d'après ce qu'il montre en jouant et non d'après son âge : la dernière classe que son niveau atteint, puis la suivante si celle-là est acquise
  function conseil(c, m) { var t = deCePays(c, m), j = joueur(), i = 0, k, n; if (!j) return null; n = JR.force(j, JEUX[t[0].matiere]); for (k = 0; k < t.length; k++) if (rang(t[k]) <= n) i = k; while (i < t.length - 1 && acquise(t[i], j)) i++; return t[i]; }
  function entree(c, m) { var t = deCePays(c, m); return t.filter(function (p) { return p.id.split('-')[1] === c.entree; })[0] || t[0]; }
  var ADRESSE = { classe: (/[?&]classe=([\w-]+)/.exec(location.search) || [])[1], ligne: (/[?&]ligne=([\w-]+)/.exec(location.search) || [])[1] };
  function contient(p) { return p && p.parties.some(function (pa) { return pa.lignes.some(function (l) { return l[0] === ADRESSE.ligne; }); }); }
  charger(classe(ADRESSE.classe) || ADRESSE.ligne && (contient(classe(memo.classe)) ? classe(memo.classe) : [entree(PAYS[0])].concat(P).filter(contient)[0]) || classe(memo.classe) || conseil(PAYS[0]) || entree(PAYS[0]));
  // dès qu'il joue dans une classe, le cahier se rouvre là : quelques erreurs ne changent pas sa page toute seule (la tête de son personnage montre toujours la classe conseillée)
  function rester() { if (!memo.classe && !ADRESSE.classe && !ADRESSE.ligne) { garderPage(prog); garder(); } }
  function garderPage(p) { memo.classe = p.id; memo.pages[p.matiere] = p.id; }
  function choisirClasse(p, debut) { garderPage(p); garder(); charger(p); cahier(true); SON.tic(); dire((debut || '') + presentation()); }
  // une autre matière : la page qu'il y avait choisie, sinon celle qui lui va
  function choisirMatiere(m) { var c = pays(prog), g = classe(memo.pages[m]); if (prog.matiere === m) { dire(m + '. ' + presentation()); return; } if (memo.classe === prog.id) memo.pages[prog.matiere] = prog.id; choisirClasse(g && pays(g) === c ? g : conseil(c, m) || entree(c, m), m + '. '); }
  var MATIERES = { 'Mathématiques': ['Maths', '<svg viewBox="0 0 48 40" aria-hidden="true"><g stroke="#2b3358" stroke-width="2" stroke-linejoin="round"><rect x="3" y="20" width="18" height="17" rx="3" fill="#ffc93c"/><rect x="21" y="20" width="18" height="17" rx="3" fill="#8fd0f0"/><rect x="12" y="3" width="18" height="17" rx="3" fill="#ff9d86"/></g><g font-size="15" font-weight="800" text-anchor="middle" fill="#2b3358"><text x="21" y="17">1</text><text x="12" y="34">2</text><text x="30" y="34">3</text></g></svg>'], 'Français': ['Français', '<svg viewBox="0 0 48 40" aria-hidden="true"><path fill="#fff" stroke="#2b3358" stroke-width="2" stroke-linejoin="round" d="M24 9C18 4 10 4 3 6v28c7-2 15-2 21 3 6-5 14-5 21-3V6c-7-2-15-2-21 3z"/><path d="M24 9v28" stroke="#2b3358" stroke-width="2"/><g font-size="19" font-weight="800" text-anchor="middle"><text x="13.500" y="26" fill="#e2543b">a</text><text x="34.500" y="26" fill="#2f74b8">b</text></g></svg>'], 'Sciences': ['Sciences', '<svg viewBox="0 0 48 40" aria-hidden="true"><g stroke="#2b3358" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"><path d="M13 4h12M16 4v11L6 32q-2 5 4 5h18q6 0 4-5L22 15V4" fill="#fff"/><path d="M11 25h16l5 8q1 4-4 4H10q-5 0-4-4z" fill="#4fb865"/><path d="M38 37V22" fill="none"/><path d="M38 25q-1-9-9-9 0 9 9 9zM38 21q0-9 8-10 1 10-8 10z" fill="#8fd86f"/></g><circle cx="16" cy="31" r="2" fill="#fff"/><circle cx="22" cy="29" r="1.500" fill="#fff"/></svg>'], 'Histoire-géographie': ['Histoire-géo', '<svg viewBox="0 0 48 40" aria-hidden="true"><g stroke="#2b3358" stroke-width="2" stroke-linejoin="round"><circle cx="17" cy="19" r="14" fill="#8fd0f0"/><path d="M8 9q7-4 10 1 1 5-5 7 0 6-5 4-4-6 0-12zM20 21q7-3 9 2-2 7-8 8-4-5-1-10z" fill="#8fd86f"/><path d="M28 38V22h3v3h3v-3h4v3h3v-3h3v16z" fill="#ffc93c"/><path d="M34 38v-5q2-3 4 0v5z" fill="#2b3358"/></g></svg>'] };
  function presentation() { return prog.classe + (PAYS.length > 1 ? ', ' + pays(prog).nom : '') + '. ' + (prog.carte ? prog.carte.dit + ' ' : '') + 'À toi : ' + prochaine().nom + '.'; }
  function peindreChoix() {
    var ici = pays(prog), c = conseil(ici), j = joueur(), ms = matieres(ici); $('#matieres').hidden = ms.length < 2;
    $('#matieres').innerHTML = ms.map(function (m) { var x = MATIERES[m] || [m, '']; return '<button type="button" data-matiere="' + esc(m) + '" aria-pressed="' + (m === prog.matiere) + '" aria-label="' + esc(m) + '">' + x[1] + '<b>' + esc(x[0]) + '</b></button>'; }).join('');
    $('#pays').innerHTML = PAYS.map(function (x) { return '<button type="button" data-pays="' + x.id + '" aria-pressed="' + (x === ici) + '"><i>' + x.drapeau + '</i><span>' + esc(x.nom) + '</span></button>'; }).join('');
    $('#classes').innerHTML = deCePays(ici).map(function (p) { var pour = p === c; return '<button type="button" class="carte' + (/section/.test(p.classe) ? ' section' : '') + '" data-classe="' + p.id + '" aria-pressed="' + (p === prog) + '"' + (pour ? ' aria-label="' + esc(p.classe) + ', ton personnage t’y attend"' : '') + '>' + (pour ? '<i class="tonperso" aria-hidden="true">' + JR.dessin(j, 'tete') + '</i>' : '') + (p.carte ? p.carte.dessin.replace('<svg', '<svg lang="fr"') : '') + '<b>' + esc(p.classe) + '</b></button>'; }).join('');
  }
  function etoiles(n) { return '<span class="etoiles" aria-label="' + n + ' étoile' + (n > 1 ? 's' : '') + ' sur 3">' + [1, 2, 3].map(function (i) { return '<i class="' + (i <= n ? 'ok' : '') + '">★</i>'; }).join('') + '</span>'; }
  // la prochaine ligne : la première jamais réussie ; sinon la moins bien réussie
  function prochaine() { var i, m = null; for (i = 0; i < lignes.length; i++) if (!memo.faits[lignes[i].cle]) return lignes[i]; lignes.forEach(function (l) { if (!m || memo.faits[l.cle] < memo.faits[m.cle]) m = l; }); return m; }
  // le petit dessin d'une ligne (signes.js), dans son rond
  function astre(l) { return '<i class="vignette" lang="fr" aria-hidden="true">' + SignesCahier.de(prog.matiere, l.id, l.exo, prog.id) + '</i>'; }
  function couronne(l) { var n = l.length, T = 2 * Math.PI, xy = function (a) { return (50 + 45 * Math.sin(a)).toFixed(1) + ' ' + (50 - 45 * Math.cos(a)).toFixed(1); }, e = n > 1 ? 0.09 : 0.001; return '<svg class="couronne" viewBox="0 0 100 100" aria-hidden="true">' + l.map(function (x, i) { var a = T * i / n + e, b = T * (i + 1) / n - e; return '<path class="' + (memo.faits[x.cle] ? 'ok' : '') + '" d="M' + xy(a) + 'A45 45 0 ' + (b - a > Math.PI ? 1 : 0) + ' 1 ' + xy(b) + '"/>'; }).join('') + '</svg>'; }
  // une ligne de n'importe quelle page du cahier
  function trouver(cle) { var c = cle.split('/'), pr = classe(c[0]), l = null; if (pr) pr.parties.forEach(function (pa) { pa.lignes.forEach(function (x) { if (x[0] === c[1]) l = { cle: cle, nom: x[1], prog: pr, astre: '<i class="vignette" lang="fr" aria-hidden="true">' + SignesCahier.de(pr.matiere, x[0], x[3], pr.id) + '</i>' }; }); }); return l; }
  // deux lignes qui s'éclairent (familles.js) : un pont entre leurs deux dessins ; toucher un bout l'ouvre, toucher la phrase la dit
  function pont(x) { var bout = function (cle) { var l = trouver(cle); return '<button type="button" class="bout" data-cle="' + cle + '" aria-label="' + esc(l.nom + (l.prog.matiere === prog.matiere ? '' : ', ' + l.prog.matiere)) + '">' + l.astre + '</button>'; }; return trouver(x[0]) && trouver(x[1]) ? '<div class="pont">' + bout(x[0]) + '<button type="button" class="arche">' + esc(propre(x[2])) + '</button>' + bout(x[1]) + '</div>' : ''; }
  function pontsDe(l) { var vus = []; l.forEach(function (x) { Familles.de(x.cle).forEach(function (y) { if (!vus.some(function (z) { return z[2] === y[2]; })) vus.push(y); }); }); return vus.length ? '<div class="ponts">' + vus.map(pont).join('') + '</div>' : ''; }
  function franchir(ev) { var b = ev.target.closest('.bout'), a = ev.target.closest('.arche'), c; if (a) dire(a.textContent); if (!b) return; c = classe(b.dataset.cle.split('/')[0]); if (c !== prog) charger(c); commencer(b.dataset.cle); }
  function cahier(garderPlace) {
    arreter(); C = null; var n = lignes.filter(function (l) { return memo.faits[l.cle]; }).length, p = prochaine(), haut = document.documentElement.scrollTop;
    document.body.dataset.ecran = 'cahier'; tourner(); $('#jeu').hidden = true; $('#cahier').hidden = false; $('#maison').hidden = true; $('#redire').hidden = false;
    $('#classe').textContent = prog.matiere + ' · ' + prog.classe + ' · ' + prog.pays; $('#fait').style.width = 100 * n / lignes.length + '%'; $('#combien').textContent = n + ' ligne' + (n > 1 ? 's' : '') + ' réussie' + (n > 1 ? 's' : '') + ' sur ' + lignes.length;
    document.body.classList.toggle('oral', !!prog.oral); document.body.classList.toggle('petits', !!prog.petits); document.body.classList.toggle('dessins', !!prog.dessins); peindreChoix(); $('#grand').hidden = !!prog.oral; $('#enFrancais').hidden = traduit(prog) && !deFrancais(); $('#enFrancais').textContent = deFrancais() ? 'Ici, on apprend le français : les consignes sont traduites, les mots et les histoires restent en français.' : 'Les questions de cette page sont en français.'; $('#aVenir').hidden = !prog.suite; $('#aVenir').textContent = prog.suite || '';
    $('#suite b').textContent = p.nom; $('#suite small').textContent = !n ? 'Commence ici' : n < lignes.length ? 'Continue' : 'Refais-la'; $('#suite i').outerHTML = astre(p); $('#suite').dataset.cle = p.cle; $('#lestextes').open = false; $('#textes').innerHTML = '';
    var parts = prog.parties.map(function (pa, i) { var t = lignes.filter(function (l) { return l.partie === i; }); return { nom: pa.nom, i: i, lignes: t, faites: t.filter(function (l) { return memo.faits[l.cle]; }).length }; });
    // la carte : les grandes familles d'un mot, leurs parties, et autour de chacune un arc par ligne, doré quand elle est réussie
    var fam = Familles.branches[prog.id], teinte = {}, G = fam ? fam.map(function (f, i) { return { nom: f[0], c: i, p: f.slice(1).map(function (n) { teinte[n] = i; return parts[n]; }) }; }) : [{ nom: '', p: parts }];
    var medaille = function (x) { var n = x.lignes.length, c = teinte[x.i] === undefined ? x.i % 6 : teinte[x.i]; return '<a href="#partie' + x.i + '" data-partie="' + x.i + '" class="c' + c + (x.faites === n ? ' fini' : '') + (x.i === p.partie ? ' ici' : '') + '"><span class="medaille">' + couronne(x.lignes) + astre(x.lignes[0]) + '<small aria-label="' + x.faites + ' sur ' + n + '">' + (x.faites === n ? '✓' : x.faites + '/' + n) + '</small></span><b>' + esc(x.nom.replace(/^(Lire, étape \d) : .*/, '$1')) + '</b></a>'; };
    $('#sommaire').className = fam ? '' : 'simple'; $('#sommaire').innerHTML = G.map(function (g) { return '<div class="branche' + (fam ? ' c' + g.c : '') + '" style="--n:' + g.p.length + '">' + (g.nom ? '<h3>' + esc(g.nom) + '</h3>' : '') + '<div>' + g.p.map(medaille).join('') + '</div></div>'; }).join('');
    $('#parties').innerHTML = parts.map(function (x) {
      return '<section class="partie c' + (teinte[x.i] === undefined ? x.i % 6 : teinte[x.i]) + '" id="partie' + x.i + '"><div class="entete"><h2>' + esc(x.nom) + '</h2>' + (prog.oral ? '' : '<button type="button" class="btn clair controler" data-partie="' + x.i + '" aria-label="Faire le contrôle : ' + esc(x.nom) + '">Contrôle</button>') + '</div><div class="lignes">' + x.lignes.map(function (l) { var e = memo.faits[l.cle] || 0, v = essai(l), su = memo.su[l.cle] && memo.su[l.cle][1]; return '<button type="button" class="ligne' + (e ? ' faite' : '') + (l === p ? ' ici' : '') + '" data-cle="' + l.cle + '">' + (l === p ? '<em class="fanion">Par ici !</em>' : '') + astre(l) + '<b>' + esc(l.nom) + '</b><i class="bas">' + (e ? etoiles(e) : '') + (v.attend ? '<em class="attend">À montrer</em>' : v.fois ? '<em>En vrai ✓</em>' : '') + (su ? '<em class="su">Contrôle ✓</em>' : '') + '</i></button>'; }).join('') + '</div>' + pontsDe(x.lignes) + '</section>';
    }).join(''); peindrePrepares(); Chemin.poser($('#parties'));
    var AU = prog.oral ? 'En ' + prog.classe.toLowerCase() : 'Au ' + prog.classe, relues = prog.parties.filter(function (pa) { return !pa.extrait; }).length; $('#recopie').textContent = prog.parties.some(function (pa) { return pa.lignes.some(function (l) { return /^À relire/.test(l[2]); }); }) ? 'les lignes suivent le programme officiel' : 'chaque ligne est recopiée du texte officiel'; $('#extraits').hidden = relues === prog.parties.length; $('#extraits').textContent = relues ? ' ' + AU + ', seules les lignes des nombres jusqu’à mille ont été relues dans le texte entier ; les autres viennent d’extraits et seront relues.' : ' ' + AU + ', le texte entier n’a pas encore pu être relu : les lignes viennent d’extraits. Celles qui commencent par « À relire » disent l’idée, pas les mots exacts.'; $('#source').href = prog.source.url; $('#source').textContent = prog.source.titre; document.documentElement.scrollTop = garderPlace ? haut : 0;
  }

  // les espaces et les traits d'union qui ne se coupent pas en fin de ligne (« a-t-on » reste entier : \u2060 colle sans se voir, et parle() l'enlève ; un nombre en cinq mots ou plus ne tiendrait pas : il se coupe)
  function unis(t) { return t.replace(/[A-Za-zÀ-ÿœŒ]+(?:-[A-Za-zÀ-ÿœŒ]+)+/g, function (m) { return m.split('-').length < 5 ? m.replace(/-/g, '-\u2060') : m; }); }
  function propre(t) { return unis(t).replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u00a0').replace(/ ([?!:;»€])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=(?:km|hm|dam|dm|cm|mm|m|kg|mg|g|t|hL|dL|cL|mL|L|h|min|s)\b(?!’))/g, '$1\u00a0').replace(/(\d) %/g, '$1\u00a0%').replace(/(\d\u00a0h) (?=\d)/g, '$1\u00a0').replace(/ ([+−×÷=<>]) (?=\S)/g, '\u00a0$1\u00a0'); }

  // la même colle dans les phrases d'une scène (un nombre écrit seul, en trois mots ou plus, peut se couper : il ne tiendrait pas en grand sur un téléphone)
  function coller(racine) { var w = document.createTreeWalker(racine, NodeFilter.SHOW_TEXT), t; while ((t = w.nextNode())) if (/[A-Za-zÀ-ÿœŒ]-[A-Za-zÀ-ÿœŒ]/.test(t.data) && (/\S \S/.test(t.data) || t.data.split('-').length < 3)) t.data = unis(t.data); }

  /* ---------- une ligne : cinq questions ---------- */
  var L = null, q = null, k = 0, essais = 0, fautes = 0, dernier = '', pret = false, ruse = null;
  // une question ratée où un calcul est écrit : la ruse qui va bien pour lui (« Calculer malin ») ; sinon, celle de la ligne, s'il y en a une
  function classeMaths() { return (/^fr-(\w+)-maths$/.exec(prog.id) || [])[1]; }
  function chercherRuse() { return window.Ruses && classeMaths() && Ruses.dansTexte(q.dit + ' ; ' + $('#scene .vue').textContent, 'jeu-programme', JR && JR.difficulte && JR.difficulte() || (classeMaths() === 'cp' ? 6 : 8)); }
  function commencer(cle) { rester(); C = null; tourner(); $('#aide').className = ''; L = lignes.filter(function (l) { return l.cle === cle; })[0]; if (!L) return; aMain = { des: 1 + Math.floor(Math.random() * 3), fait: false }; ruse = null; k = 0; fautes = 0; dernier = ''; document.body.dataset.ecran = 'jeu'; $('#cahier').hidden = true; $('#jeu').hidden = false; $('#maison').hidden = $('#redire').hidden = false; $('#titre').textContent = L.nom; document.documentElement.scrollTop = 0; pret = false; avecTextes(prog, function () { if (L && L.cle === cle && document.body.dataset.ecran === 'jeu') poser(); }); }
  // le dessin de la ligne ne doit ni souffler la réponse ni en montrer une autre : pas de dessin écrit (« 1 h = 60 min »), ni de forme, de fraction ou d'horloge particulière
  var SANS_EMBLEME = {}; 'ombreS face faces sommets nomformes solides quadri triangles angles para verifregle egalfrac compfrac compun durees'.split(' ').forEach(function (x) { SANS_EMBLEME[x] = 1; });
  function empreinte(x) { return x.dit + (x.vue || '') + (x.options ? '' : JSON.stringify(x.bon || '')) + JSON.stringify(x.sol || x.modele || ''); }
  // l'énoncé d'un exercice pas encore traduit est en français, dans toutes les langues du site ; les messages du cahier, eux, se traduisent
  function question(oui) { exercice = oui; $('#dit').brut = ''; if (oui && !traduit(prog)) $('#dit').lang = 'fr'; else $('#dit').removeAttribute('lang'); }
  function poser() {
    arreter(); if (parMain) parMain.finir(); parMain = ecrite = null; if (C) L = C.lignes[k]; var rang = C ? 2 + k % 2 : memo.faits[L.cle] === 3 ? Math.min(4, k + 1) : k, i = 0; do { q = X.X[L.exo](rang); } while (empreinte(q) === dernier && ++i < 20); dernier = empreinte(q); essais = 0; pret = false;
    $('#pts').innerHTML = C ? '' : [0, 1, 2, 3, 4].map(function (j) { return '<i class="' + (j < k ? 'ok' : j === k ? 'ici' : '') + '"></i>'; }).join(''); if (C) $('#titre').textContent = 'Question ' + (k + 1) + ' sur ' + C.lignes.length;
    question(true); ecrire($('#dit'), q.dit); $('#aide').hidden = true; $('#aide').textContent = ''; var s = $('#scene'); s.className = (C ? 'muette ' : '') + 't-' + q.type + (q.etroit ? ' etroit' : '') + (q.classe ? ' ' + q.classe : '') + (q.large ? ' large' : '') + (prog.max > 1000 ? ' grands' : ''); s.innerHTML = '<div class="vue"' + enFrancais() + '>' + (q.vue || '') + '</div><div class="reponse"' + (deFrancais() ? ' lang="fr" data-consignes="gestes"' : '') + '></div>'; $('#bas').innerHTML = '';
    if (!q.vue) { if (!C && !SANS_EMBLEME[L.id] && q.type === 'choix' && !oral() && q.options.every(function (o) { return !o.v; }) && !/<text/.test(astre(L))) { $('.vue', s).innerHTML = '<div class="embleme" aria-hidden="true">' + astre(L) + '</div>'; } else $('.vue', s).hidden = true; } T[q.type]($('.reponse', s), $('.vue', s)); coller(s); if (q.regle) { var b = bouton(q.geste || 'Poser ' + (q.outil || 'la règle'), 'clair', function () { s.classList.toggle('pose'); }); $('#bas').appendChild(b); }
    consigne(); aRedire = q.voix || null; if (!proposerMain()) dire(q.voix || q.dit); plusTard(function () { pret = true; }, 250); window.scrollTo(0, 0); Taille.neuve();
  }
  /* Écrire à la main, de temps en temps (a-la-main.js) : une question par feuille au plus, jamais la première (donc jamais deux de suite), jamais au contrôle, et seulement si la réponse est courte. */
  var aMain = { des: 9, fait: true }, parMain = null, ecrite = null;
  function proposerMain() {
    var z = $('#scene .reponse'), bons = !C && !prog.petits && !aMain.fait && k >= aMain.des && z.ecrit && Gestes.aLaMain(q, prog); if (!bons) return false; aMain.fait = true;
    var texte = Gestes.consigneMain(q.dit), dit = function (v) { return Array.isArray(v) ? v.map(function (m) { return m[0]; }).join(' ') : v; }, voixMain = q.type === 'choix' ? texte : Gestes.consigneMain(dit(q.voix || q.dit)), clavierDabord = memo.main ? memo.main === 'clavier' : !Gestes.tactile();
    parMain = Gestes.ecrireALaMain(z, function (t, r) { ecrite = r; z.ecrit(t); ecrite = null; }, {
      bons: bons, consigne: propre(memo.muet || !voix ? q.secours || texte : texte), voix: parle(voixMain), image: q.type === 'poser' && (q.vue || '').split('<svg').length === 2 ? q.vue.slice(q.vue.indexOf('<svg'), q.vue.indexOf('</svg>') + 6) : '', petit: oral() || undefined,
      autre: q.type === 'poser' ? 'Avec les étiquettes' : q.type === 'choix' ? 'Avec les cartes' : 'Au clavier', clavier: clavierDabord, oral: oral(), bas: $('#bas'), dire: dire, tic: SON.tic, actif: function () { return !!q && !$('#scene').classList.contains('finie'); },
      choisi: function (clavier) { memo.main = clavier ? 'clavier' : 'main'; garder(); }, change: function (main) { aRedire = main ? voixMain : q.voix || null; if (main && !essais) { if (texte !== q.dit) ecrire($('#dit'), texte); consigne(); } else if (!main) { ecrire($('#dit'), q.dit); consigne(); } }
    }); dire(clavierDabord ? q.voix || q.dit : voixMain + (oral() ? ' Touche le crayon.' : '')); return true;
  }
  // quand on n'entend rien (son coupé, ou pas de voix française), la consigne écrite dit ce que la voix aurait dit
  var aRedire = null;
  function consigne() { if (q && q.secours && !C && document.body.dataset.ecran === 'jeu') ecrire($('#dit'), memo.muet || !voix ? q.secours : q.dit); }
  // la maternelle ne lit pas : chaque bouton porte aussi un dessin (style.css, « oral »)
  function oral() { return document.body.classList.contains('oral'); }
  function bouton(t, c, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'btn ' + (c || ''); b.textContent = t; b.addEventListener('click', f); return b; }
  function verifier(f) { var b = bouton('Vérifier', '', function () { if (pret) f(); }); b.id = 'ok'; $('#bas').appendChild(b); return b; }
  // juste ou non. montrer : ce qui fait voir la bonne réponse ; refaire : ce qui remet la question en état pour un deuxième essai
  function juger(bien, montrer, refaire) {
    if (!pret) return; if (C) { copie(bien); return; } if (!essais && joueur() && !(memo.faits[L.cle] === 3)) JR.resultat(bien); essais++;
    if (bien) { SON.oui(); fin(true); return; }
    if (essais === 1) { fautes++; ruse = chercherRuse() || ruse; } if (prog.petits) SON.tic(); else SON.non(); $('#scene').classList.remove('non'); void $('#scene').offsetWidth; $('#scene').classList.add('non');
    if (essais < 2) { aide((prog.petits ? 'Regarde avec moi. ' : 'Pas encore. ') + piste(q)); if (refaire) refaire(); if (prog.petits) guider(); } else { montrer(); fin(false); }
  }

  // en petite et en moyenne section, l'erreur ne laisse jamais seul : la bonne réponse s'éclaire, et l'enfant fait le geste avec elle
  function guider() { if (!/^(choix|touche|ordre)$/.test(q.type)) return; var b = $('#scene [data-k="' + (q.type === 'ordre' ? q.bon[$$('#scene .pose').length] : q.bon) + '"]'); if (b) b.classList.add('guide'); }

  /* ---------- le contrôle : comme en classe. Un seul essai, pas d'aide, une note, puis la correction ---------- */
  var C = null, SECONDES = 40;      // par question, quand on choisit le chrono
  function melanger(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  // dix questions : une par ligne d'abord ; pour le grand contrôle, chaque partie à son tour, dans ce qui a déjà été appris s'il y en a assez
  function tirer(i) {
    var l = lignes.filter(function (x) { return i < 0 || x.partie === i; }), su = l.filter(function (x) { return memo.faits[x.cle]; }), t = [], g; if (i < 0) { if (su.length >= 10) l = su; g = prog.parties.map(function (p, n) { return melanger(l.filter(function (x) { return x.partie === n; })); }); while (t.length < 10 && g.some(function (x) { return x.length; })) melanger(g).forEach(function (x) { if (x.length && t.length < 10) t.push(x.pop()); }); return t; }
    while (t.length < 10) t = t.concat(melanger(l)); return t.slice(0, 10);
  }
  /* Les contrôles préparés par un parent (joueurs/prepares.js) : i = -2, et PREP dit lequel. */
  var PREP = null;
  function nomControle(i) { return i === -2 ? PREP.nom : i < 0 ? 'Le grand contrôle' : prog.parties[i].nom; }
  function noteDe(c) { return memo.controles.filter(function (r) { return r.i === -2 && r.x === c.x; }).reduce(function (a, r) { return Math.max(a, r.j / r.n); }, -1); }
  function peindrePrepares() {
    var z = $('#prepares'), l = window.Prepares ? Prepares.aVoir().filter(function (c) { return classe(c.p); }) : []; z.hidden = !l.length; z.innerHTML = l.map(function (c) {
      var p = classe(c.p), n = c.l.filter(function (y) { return memo.faits[c.p + '/' + y]; }).length, m = noteDe(c), q = Prepares.quand(c); return '<section class="prepare"><div><small>Ton contrôle' + (q ? ', ' + q : '') + '</small><b>' + esc(c.nom) + '</b><span>' + esc(p.matiere) + '. ' + (n ? n + ' sur ' + c.l.length + ' déjà réussi' + (n > 1 ? 's' : '') + '.' : c.l.length > 1 ? c.l.length + ' choses à revoir.' : 'Une chose à revoir.') + (m >= 0 ? ' Ta meilleure note : ' + Math.round(m * c.n) + ' sur ' + c.n + '.' : '') + '</span></div><button type="button" class="btn clair" data-entrainer="' + c.x + '">M’entraîner</button><button type="button" class="btn" data-preparer="' + c.x + '">Le contrôle</button></section>';
    }).join('');
  }
  function preparer(x, jouer) {
    var c = Prepares.aVoir().filter(function (y) { return y.x === x; })[0], l, valeur = function (y) { return (memo.su[y.cle] && memo.su[y.cle][1] ? 10 : 0) + (memo.faits[y.cle] || 0); }; if (!c) { cahier(true); return; } if (prog.id !== c.p) charger(classe(c.p)); PREP = c;
    if (!jouer) { annoncer(-2); return; } l = lignes.filter(function (y) { return c.l.indexOf(y.id) >= 0; }).sort(function (a, b) { return valeur(a) - valeur(b); }); commencer(l[0].cle);
  }
  function ecranJeu(titre) { aRedire = null; question(false); document.body.dataset.ecran = 'jeu'; $('#cahier').hidden = true; $('#jeu').hidden = false; $('#maison').hidden = $('#redire').hidden = false; $('#titre').textContent = titre; $('#pts').innerHTML = ''; $('#aide').hidden = true; $('#aide').className = ''; $('#bas').innerHTML = ''; document.documentElement.scrollTop = 0; }
  function annoncer(i) {
    arreter(); C = null; q = null; var NQ = i === -2 ? PREP.n : 10; ecranJeu(nomControle(i)); $('#dit').textContent = 'Le contrôle'; $('#scene').className = 'bilan';
    var passes = memo.controles.filter(function (c) { return c.p === prog.id && c.i === i && (i !== -2 || c.x === PREP.x); }), m = passes.reduce(function (a, c) { return Math.max(a, c.j / c.n); }, 0);
    $('#scene').innerHTML = '<ul class="regles"><li>' + (NQ === 10 ? 'Dix' : NQ) + ' questions, comme en classe.</li><li>Un seul essai pour chacune, et pas d’aide.</li><li>À la fin : ta note, puis la correction.</li><li>Une erreur n’enlève rien : elle montre ce qu’il faut revoir.</li></ul>' + (passes.length ? '<p class="petit">Ta meilleure note : ' + Math.round(m * NQ) + ' sur ' + NQ + '.</p>' : '');
    $('#bas').appendChild(bouton('Commencer', 'or', function () { debuter(i, false); })); $('#bas').appendChild(bouton('Avec le chrono : ' + Math.round(NQ * SECONDES / 60) + ' minutes', 'clair', function () { debuter(i, true); })); $('#bas').appendChild(bouton('Mon cahier', 'clair', function () { cahier(); })); dire('Le contrôle. ' + (NQ === 10 ? 'Dix' : NQ) + ' questions, comme en classe. Un seul essai pour chacune. À la fin, tu verras ta note et la correction.');
  }
  function debuter(i, chrono) { rester(); var l = i === -2 ? Prepares.tirer(PREP, lignes, memo.su, melanger) : tirer(i); C = { i: i, lignes: l, rep: [], t: Date.now(), fin: chrono ? Date.now() + l.length * SECONDES * 1000 : 0 }; k = 0; fautes = 0; dernier = ''; ecranJeu(''); poser(); tourner(); }
  function mmss(s) { return Math.floor(s / 60) + ' min ' + String(s % 60 + 100).slice(1); }
  var tour = null; function tourner() { clearTimeout(tour); var h = $('#horloge'); h.hidden = !(C && C.fin); if (h.hidden) return; var r = Math.max(0, Math.ceil((C.fin - Date.now()) / 1000)); h.textContent = mmss(r); h.classList.toggle('peu', r <= 60); if (!r) { rendre(); return; } tour = setTimeout(tourner, 250); }
  function copie(bien) { if (joueur() && !(memo.faits[L.cle] === 3 && bien)) JR.resultat(bien); C.rep.push({ l: L, q: q, bien: bien }); pret = false; essais = 9; SON.tic(); $$('#scene button, #ok').forEach(function (b) { b.disabled = true; }); taire(); plusTard(function () { if (!C) return; if (++k < C.lignes.length) poser(); else rendre(); }, 350); }
  function reponse(x) { var r = x.type === 'virgule' || x.type === 'decimal' ? Gestes[x.mil ? 'ecritM' : 'ecrit'](x.bon, x.u) + (x.u ? ' ' + x.u : '') : x.type === 'nombre' ? (prog.max > 1000 ? X.nombre(x.bon) : x.bon) + (x.u ? ' ' + x.u : '') : /^(choix|lecture)$/.test(x.type) && !x.options[x.bon].v ? x.options[x.bon].t : x.type === 'ordre' && x.bon.every(function (i) { return !x.items[i].v; }) ? x.bon.map(function (i) { return x.items[i].t; }).join(', ') : ''; return r === '' ? '' : 'La réponse : ' + r + '. '; }
  function rendre() {
    arreter(); var c = C, n = c.lignes.length, j = c.rep.filter(function (r) { return r.bien; }).length, s = Math.min(Math.round((Date.now() - c.t) / 1000), c.fin ? n * SECONDES : 1e6), fini = c.rep.length === n, rates = [], t = Date.now(); C = null; q = null; tourner();
    c.rep.forEach(function (r) { memo.su[r.l.cle] = [t, r.bien ? 1 : 0]; }); c.rep.forEach(function (r) { if (!r.bien) { memo.su[r.l.cle][1] = 0; if (rates.indexOf(r.l) < 0) rates.push(r.l); } }); var note = { t: t, p: prog.id, i: c.i, n: n, j: j, s: s, c: c.fin ? 1 : 0 }; if (c.i === -2) { note.x = PREP.x; note.nom = PREP.nom; note.r = rates.map(function (l) { return l.id; }); } memo.controles.push(note); memo.controles = memo.controles.slice(-80); garder();
    ecranJeu(nomControle(c.i)); $('#redire').hidden = true; if (j >= n * 0.8) SON.fete(); else SON.oui(); var mot = j === n ? 'Tout est juste, bravo !' : j >= n * 0.8 ? 'Contrôle réussi !' : j >= n / 2 ? 'Tu avances bien. Regarde la correction.' : 'Tu sais maintenant ce qu’il faut revoir.'; $('#dit').textContent = mot;
    $('#scene').className = 'bilan copie'; $('#scene').innerHTML = '<p class="note"><b>' + j + '</b> sur ' + n + '</p><p class="petit">' + (fini ? 'Copie rendue en ' + mmss(s) + '.' : 'Le temps est fini : ' + c.rep.length + ' question' + (c.rep.length > 1 ? 's' : '') + ' faite' + (c.rep.length > 1 ? 's' : '') + ' sur ' + n + '.') + '</p><ol class="correction">' + c.lignes.map(function (l, x) { var r = c.rep[x]; return '<li class="' + (!r ? 'vide' : r.bien ? 'juste' : 'faux') + '"><b>' + esc(l.nom) + '</b><i>' + (!r ? 'Pas faite' : r.bien ? 'Juste' : 'À revoir') + '</i>' + (r && !r.bien ? '<p' + enFrancais() + '>' + esc(propre(r.q.dit)) + '</p><p class="rep"' + enFrancais() + '>' + esc(propre(reponse(r.q) + r.q.aide)) + '</p>' : '') + '</li>'; }).join('') + '</ol>';
    rates.slice(0, 3).forEach(function (l, x) { $('#bas').appendChild(bouton('Revoir : ' + l.nom, x ? 'clair' : 'or', function () { commencer(l.cle); })); }); $('#bas').appendChild(bouton(c.i === -2 ? 'Le refaire' : 'Un autre contrôle', 'clair', function () { annoncer(c.i); })); $('#bas').appendChild(bouton('Mon cahier', rates.length ? 'clair' : 'or', function () { cahier(); })); dire(mot + ' ' + j + ' sur ' + n + '.');
  }
  // au CM1, ces questions portent leur propre piste (exos-cm1.js) : elle dit où regarder
  function piste(x) { return prog.petits ? x.aide : x.piste && (x.sh || /^(choix|touche|nombre|ordre|points|virgule)$/.test(x.type)) ? x.piste : /^(choix|touche|eclair|lecture)$/.test(x.type) ? 'Regarde encore, et essaie une autre réponse.' : 'Reprends doucement, tu as un autre essai.'; }
  function aide(t, v) { var a = $('#aide'); a.hidden = false; ecrire(a, t); if (q && q.voix) aRedire = v || q.voix; dire(v || t); }
  function fin(bien) {
    pret = false; $('#scene').classList.add('finie'); $$('#scene button, #ok').forEach(function (b) { b.disabled = true; }); $('#bas').innerHTML = ''; $('#aide').className = bien ? 'bien' : ''; var mot = bien ? ['Bravo ! ', 'Oui ! ', 'C’est ça ! ', 'Bien vu ! '][Math.floor(Math.random() * 4)] : 'Voici la réponse. '; aide(mot + q.aide, mot + (q.aideVoix || q.aide) + (bien && ecrite ? ' ' + Gestes.motForme(ecrite) : '')); if (!bien && q.aideVue) { var im = document.createElement('div'); im.className = 'enimage'; im.innerHTML = q.aideVue; $('#aide').appendChild(im); }
    var s = bouton(k < NB - 1 ? 'Continuer' : 'Terminer', 'or', function () { if (!pret) return; $('#aide').className = ''; if (++k < NB) poser(); else fete(); }); s.id = 'continuer'; $('#bas').appendChild(s); if (bien && ecrite) { Gestes.montrerLettre($('#aide'), ecrite, dire); Gestes.garderMot(ecrite); } plusTard(function () { pret = true; }, 350);
  }
  function fete() {
    arreter(); aRedire = null; var e = fautes ? fautes < 3 ? 2 : 1 : 3, avant = memo.faits[L.cle] || 0, p; if (e > avant) { memo.faits[L.cle] = e; garder(); } p = lignes.slice(lignes.indexOf(L) + 1).filter(function (l) { return !memo.faits[l.cle]; })[0] || prochaine(); SON.fete(); $('#pts').innerHTML = ''; question(false); $('#dit').textContent = e === 3 ? 'Parfait, aucune erreur !' : e === 2 ? 'Bien joué, ligne réussie !' : 'Ligne terminée. Tu peux la refaire pour gagner des étoiles.'; $('#aide').hidden = true; $('#bas').innerHTML = '';
    $('#scene').className = 'bilan'; $('#scene').innerHTML = etoiles(e) + '<div class="vrai"><h3>Essaie en vrai</h3><p>' + esc(L.vrai) + '</p><div id="monEssai"></div></div>'; peindreEssai($('#monEssai'), L); histoire(L); $('#scene').insertAdjacentHTML('beforeend', pontsDe([L]));
    if (p && p !== L) { var s = bouton('Ligne suivante : ' + p.nom, 'or', function () { commencer(p.cle); }); s.id = 'suivante'; $('#bas').appendChild(s); } $('#bas').appendChild(bouton('Refaire', 'clair', function () { commencer(L.cle); }));
    var J = window.LiensJeux, autres = J.pour(L.id).filter(function (d) { return d !== L.jeu && d !== 'jeu-notions'; }); if (L.jeu) autres.unshift(L.jeu); var ru = ruse || window.Ruses && classeMaths() && Ruses.ligne(classeMaths(), L.id); if (ru) { var r = document.createElement('a'); r.className = 'btn clair autre'; r.id = 'ruse'; r.href = ru.href; r.textContent = ru.texte; $('#bas').appendChild(r); } autres.slice(0, ru ? 1 : 2).forEach(function (d) { var a = document.createElement('a'); a.className = 'btn clair autre'; a.href = '../' + d + '/'; a.textContent = J.noms[d] || 'S’entraîner dans un autre jeu'; $('#bas').appendChild(a); }); $('#bas').appendChild(bouton('Mon cahier', 'clair', function () { cahier(); })); dire($('#dit').textContent + ' Essaie en vrai. ' + L.vrai);
  }

  // une petite histoire vraie, pour qui veut (programmes/fr-cm1-maths.js : histoires) : d'où vient ce qu'on vient d'apprendre
  // en maternelle (programmes/fr-gs-francais.js), une question d'abord : h[3] = { q la question, choix [des dessins], bon, scene }. On devine, il n'y a pas de faute, et l'histoire répond
  function histoire(l) {
    var h = (prog.histoires || {})[l.id], fr = traduit(prog) ? '' : ' lang="fr"', d, v; if (!h) return; v = h[3]; d = document.createElement('div'); d.className = 'vrai histoire'; d.innerHTML = '<h3>Une histoire vraie</h3>' + (v ? '<p class="devine"' + fr + ' hidden></p><div class="choix n' + v.choix.length + '" hidden>' + v.choix.map(function (m, i) { return carte({ v: X.svg(100, 100, X.mat.d(m, 4, 4, 92)), n: X.lg.nom(m) }, i); }).join('') + '</div><div class="scenette" hidden>' + (v.scene ? X.lg[v.scene]() : '') + '</div>' : '') + '<p class="recit"' + fr + ' hidden></p><a class="btn clair"' + fr + ' hidden href="' + esc(h[1]) + '">' + esc(h[2]) + '</a>';
    ecrire($('.recit', d), h[0]); if (v) ecrire($('.devine', d), v.q);
    function raconter(debut) { $('.recit', d).hidden = $('a', d).hidden = false; if (v) $('.scenette', d).hidden = !v.scene; dire((debut || '') + h[0], 'question'); }
    var b = bouton('Écouter l’histoire', 'clair', function () { b.remove(); if (!v) { raconter(); return; } $('.devine', d).hidden = $('.choix', d).hidden = false; dire(v.q, 'question'); }); d.appendChild(b); $('#scene').appendChild(d);
    if (v) $('.choix', d).addEventListener('click', function (ev) { var c = ev.target.closest('button'); if (!c || c.disabled) return; $$('.choix button', d).forEach(function (x, i) { x.disabled = true; x.classList.toggle('bon', i === v.bon); }); SON.tic(); raconter(+c.dataset.k === v.bon ? 'Bien deviné ! ' : 'Bonne idée, mais écoute. '); });
  }

  /* ---------- les façons de répondre ---------- */
  function toucher(el, f) { el.addEventListener('click', function (ev) { var c = ev.target.closest('[data-k]'); if (c && el.contains(c) && pret && !$('#scene').classList.contains('finie')) f(c.dataset.k, c); }); el.addEventListener('keydown', function (ev) { if ((ev.key === 'Enter' || ev.key === ' ') && ev.target.matches && ev.target.matches('g[data-k]')) { ev.preventDefault(); ev.target.dispatchEvent(new MouseEvent('click', { bubbles: true })); } }); }
  // remettre dans l'ordre : l'escalier monte ou descend comme la consigne le dit ; le reste (une histoire, l'alphabet, des crayons debout) suit une frise ; un mot que l'on épelle a déjà ses cases
  function sensOrdre(q) { return /\bepeler\b/.test(q.classe || '') ? '' : q.debout ? 'frisee' : /\b(du|de la) plus (grande?|longue?|lourde?|chère?|haute?)(?![a-zà-ÿ])/i.test(q.dit) ? 'descend' : /\b(du|de la) (plus (petite?|courte?|léger|légère|étroite?)(?![a-zà-ÿ])|moins )|contient le moins/i.test(q.dit) ? 'monte' : 'frisee'; }
  function carte(o, i, c) { return '<button type="button"' + enFrancais() + ' data-k="' + i + '" class="' + (c || '') + (o.v ? ' img' : '') + '"' + (o.n ? ' aria-label="' + esc(o.n) + '"' : '') + '>' + (o.v || esc(propre(o.t).replace(/\)\u00a0\+\u00a0\(/g, ')\u00a0+ ('))) + '</button>'; }
  function clavier(z, fait) {      // un nombre à écrire, jusqu'à 100 au CP, 1 000 au CE1, 10 000 au CE2
    var v = ''; z.innerHTML = '<p class="ecran"><output id="ecrit"></output>' + (q.u ? '<small>' + q.u + '</small>' : '') + '</p><div class="touches">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 'e', 0].map(function (t) { return '<button type="button" data-t="' + t + '"' + (t === 'e' ? ' aria-label="Effacer">⌫' : '>' + t) + '</button>'; }).join('') + '<button type="button" id="ok" class="valide" aria-label="Vérifier">✓</button></div>';
    var maj = function () { $('#ecrit').textContent = prog.max > 1000 ? X.nombre(v) : v; $('#ok').disabled = !v; }, frappe = function (t) { if (!pret || $('#scene').classList.contains('finie')) return; if (t === 'e') v = v.slice(0, -1); else if (v.length < String(prog.max || 100).length) v = v === '0' ? t : v + t; SON.tic(); maj(); }, valide = function () { if (v && pret) fait(+v); }; maj();
    $('.touches', z).addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b) return; if (b.id === 'ok') valide(); else frappe(b.dataset.t); }); clavier.touche = function (ev) { if (/^\d$/.test(ev.key)) frappe(ev.key); else if (ev.key === 'Backspace') frappe('e'); else if (ev.key === 'Enter' && document.activeElement && !document.activeElement.closest('button')) valide(); };
    return { vider: function () { v = ''; maj(); }, mettre: function (n) { v = String(n); maj(); } };
  }
  // le CE2 : des gros cubes de mille, des plaques, des barres et des petits cubes
  function construireMille(z) {
    var n = [0, 0, 0, 0], R = [['gros cube', 'mille'], ['plaque', 'cent'], ['barre', 'dix'], ['petit cube', 'un']], m = function () { z.innerHTML = '<div class="etabli' + (n.some(Number) ? '' : ' vide') + '">' + (n.some(Number) ? X.cubes1000(n[0], n[1], n[2], n[3]) : X.cubes1000(1, 1, 1, 1)) + '</div><div class="quatre">' + R.map(function (x, i) { return '<div class="outils"><button type="button" data-k="' + i + '-" aria-label="Enlever : ' + x[0] + '">−</button><b>' + n[i] + ' × ' + x[1] + '</b><button type="button" data-k="' + i + '+" aria-label="Ajouter : ' + x[0] + '">+</button></div>'; }).join('') + '</div>'; };
    m(); verifier(function () { juger(n[0] * 1000 + n[1] * 100 + n[2] * 10 + n[3] === q.bon, function () { n = [1000, 100, 10, 1].map(function (p) { return Math.floor(q.bon / p) % 10; }); m(); }); }); toucher(z, function (k) { n[+k[0]] = Math.max(0, Math.min(9, n[+k[0]] + (k[1] === '+' ? 1 : -1))); SON.tic(); m(); });
  }
  // après un glissé vif, Chrome sur téléphone perd le toucher suivant (il croit arrêter un élan) : là où rien ne défile sous le doigt, on lui dit qu'il n'y a pas d'élan
  var tenu = false; document.addEventListener('touchstart', function (ev) { tenu = false; for (var e = ev.target; e && e.nodeType === 1; e = e.parentNode) if (getComputedStyle(e).touchAction === 'none') { tenu = true; break; } }, { passive: true });
  document.addEventListener('touchmove', function (ev) { if (tenu && ev.cancelable) ev.preventDefault(); }, { passive: false });
  // un geste redessine souvent ses boutons : au clavier, on retrouve sa place sur le même bouton
  document.addEventListener('click', function (ev) {
    var b = ev.detail === 0 && ev.target.closest && ev.target.closest('#scene [data-k], #scene [data-t], #scene [data-g]'); if (!b) return;
    var c = ['data-k', 'data-t', 'data-g'].filter(function (a) { return b.hasAttribute(a); })[0], v = b.getAttribute(c), ici = b.closest('.vue') ? '.vue' : '.reponse';
    setTimeout(function () { if (b.isConnected || document.activeElement && document.activeElement !== document.body) return; var n = document.querySelector('#scene ' + ici + ' [' + c + '="' + v + '"]'); if (n && !n.disabled) n.focus({ preventScroll: true }); }, 0);
  }, true);
  document.addEventListener('keydown', function (ev) { if (document.body.dataset.ecran === 'jeu' && q && (q.type === 'nombre' || /^(mesure|tour|virgule|mesurer|schema|decimal|divise|produit|rapporteur|pourcent|table|remplir|arpenter|partager2|roue)$/.test(q.type)) && clavier.touche && !ev.metaKey && !ev.ctrlKey) clavier.touche(ev); });
  var T = {
    choix: function (z) { z.innerHTML = '<div class="choix n' + q.options.length + (q.options.some(function (o) { return !o.v && o.t.length > 14; }) ? ' longs' : '') + '">' + q.options.map(function (o, i) { return carte(o, i); }).join('') + '</div>'; toucher(z, function (i, b) { if (b.disabled) return; if (+i === q.bon) b.classList.add('bon'); else { b.classList.add('faux'); b.disabled = true; } juger(+i === q.bon, function () { $('[data-k="' + q.bon + '"]', z).classList.add('bon'); }); });
      z.ecrit = function (t) { var montrer = function () { $('[data-k="' + q.bon + '"]', z).classList.add('bon'); }, i = q.options.map(function (x) { return x.v ? x.n : x.t; }).indexOf(t), ok = i === q.bon; if (ok) montrer(); else if (i >= 0) { $('[data-k="' + i + '"]', z).classList.add('faux'); $('[data-k="' + i + '"]', z).disabled = true; } juger(ok, montrer); }; },
    nombre: function (z) { var c = clavier(z, function (n) { juger(n === q.bon, function () { c.mettre(q.bon); }, function () { c.vider(); }); }); z.ecrit = function (t) { c.mettre(t); juger(+t === q.bon, function () { c.mettre(q.bon); }, function () { c.vider(); }); }; },
    touche: function (z, vue) { z.hidden = true; toucher(vue, function (i, g) { var ok = i === String(q.bon); g.classList.add(ok ? 'bon' : 'faux'); juger(ok, function () { $('[data-k="' + q.bon + '"]', vue).classList.add('bon'); }); }); },
    ordre: function (z) {
      var pris = [], sens = sensOrdre(q), m = function () { z.innerHTML = '<div class="places' + (q.haut ? ' haut' : q.debout ? ' debout' : '') + (sens ? ' suivi ' + sens : '') + '" style="--n:' + q.items.length + '">' + q.items.map(function (x, i) { return pris[i] === undefined ? '<span class="place">' + (i + 1) + '</span>' : carte(q.items[pris[i]], pris[i], 'pose'); }).join('') + '</div><div class="reserve' + (q.haut ? ' haut' : q.debout ? ' debout' : '') + '">' + q.items.map(function (x, i) { return pris.indexOf(i) < 0 ? carte(x, i) : ''; }).join('') + '</div>'; $('#ok').disabled = pris.length < q.items.length; if (prog.petits && essais) guider(); };
      verifier(function () { juger(pris.join() === q.bon.join(), function () { pris = q.bon.slice(); m(); }, function () { pris = pris.filter(function (x, i) { return q.bon[i] === x && pris.slice(0, i + 1).join() === q.bon.slice(0, i + 1).join(); }); m(); }); }); m(); toucher(z, function (i) { i = +i; var j = pris.indexOf(i); if (j < 0) pris.push(i); else pris.splice(j, 1); SON.tic(); m(); });
    },
    construire: function (z) {
      if (q.mille) { construireMille(z); return; }
      var c = 0, d = 0, u = 0, m = function () { var rien = !(c + d + u), o = rien ? 1 : 0; z.innerHTML = '<div class="etabli' + (rien ? ' vide' : '') + '">' + (q.cent ? X.cubes100(c + o, d + o, u + o) : X.cubes10(d + o, u + o)) + '</div>' + (q.cent ? '<div class="outils"><button type="button" data-k="c-" aria-label="Enlever une plaque">−</button><b>plaque de cent</b><button type="button" data-k="c+" aria-label="Ajouter une plaque">+</button></div>' : '') + '<div class="outils"><button type="button" data-k="d-" aria-label="Enlever une barre">−</button><b>barre de dix</b><button type="button" data-k="d+" aria-label="Ajouter une barre">+</button></div><div class="outils"><button type="button" data-k="u-" aria-label="Enlever un cube">−</button><b>petit cube</b><button type="button" data-k="u+" aria-label="Ajouter un cube">+</button></div>'; };
      m(); verifier(function () { juger(c * 100 + d * 10 + u === q.bon, function () { c = q.cent ? Math.floor(q.bon / 100) : 0; d = Math.floor(q.bon / 10) - c * 10; u = q.bon % 10; m(); }); }); toucher(z, function (a) { var p = a[1] === '+' ? 1 : -1; if (a[0] === 'c') c = Math.max(0, Math.min(9, c + p)); else if (a[0] === 'd') d = Math.max(0, Math.min(9, d + p)); else u = Math.max(0, Math.min(20, u + p)); SON.tic(); m(); });
    },
    monnaie: function (z) {
      var t = [], im = function (v) { return X.svg(v < 3 ? 48 : 78, 48, X.piece(v, 0, 0)); }, m = function () { z.innerHTML = '<div class="comptoir">' + (t.length ? t.map(function (v, i) { return '<button type="button" class="sous" data-k="-' + i + '" aria-label="Reprendre ' + v + ' euros">' + im(v) + '</button>'; }).join('') : '<p>Touche les pièces et les billets.</p>') + '</div><div class="caisse">' + q.pieces.map(function (v) { return '<button type="button" class="sous" data-k="+' + v + '" aria-label="Ajouter ' + v + ' euros">' + im(v) + '</button>'; }).join('') + '</div>'; }, s = function () { return t.reduce(function (a, b) { return a + b; }, 0); };
      m(); verifier(function () { var ok = s() === q.bon && (!q.max || t.length <= q.max); juger(ok, function () { t = X.moins(q.bon, q.pieces); m(); }); if (!ok && essais === 1) aide(s() === q.bon ? 'Le compte est bon, mais on peut utiliser moins de pièces et de billets.' : 'Tu as mis ' + s() + ' euro' + (s() > 1 ? 's' : '') + '. Il en faut ' + q.bon + '.'); }); toucher(z, function (a) { if (a[0] === '+') { if (t.length < 14) t.push(+a.slice(1)); } else t.splice(+a.slice(1), 1); SON.tic(); m(); });
    },
    points: function (z) {
      var s = [], PAS = 48, M = 24, xy = function (i) { return [M + (i % q.l) * PAS, M + Math.floor(i / q.l) * PAS]; }, li = function (a, b, c, w) { a = xy(a); b = xy(b); return '<line x1="' + a[0] + '" y1="' + a[1] + '" x2="' + b[0] + '" y2="' + b[1] + '" stroke="' + c + '" stroke-width="' + (w || 5) + '"/>'; };
      var m = function () {
        var d = '', i, p, suite = q.trace ? s : q.boucle && s.length === q.n ? s.concat(s[0]) : q.ferme && s.length ? [q.ferme[0]].concat(s, [q.ferme[1]]) : []; for (i = 0; i < q.l; i++) d += '<path d="M' + (M + i * PAS) + ' ' + M + 'V' + (M + (q.h - 1) * PAS) + '" stroke="#cfdcec" stroke-width="1.5"/>'; for (i = 0; i < q.h; i++) d += '<path d="M' + M + ' ' + (M + i * PAS) + 'H' + (M + (q.l - 1) * PAS) + '" stroke="#cfdcec" stroke-width="1.5"/>';
        if (q.n === 2 && q.ferme && s.length === 2) { var A = xy(q.ferme[0]), croise = function (o) { return Math.hypot(A[0] - xy(o[0])[0], A[1] - xy(o[0])[1]); }; suite = [q.ferme[0]].concat(croise(s) <= croise([s[1], s[0]]) ? s : [s[1], s[0]], [q.ferme[1]]); }
        if (q.axe) { var g = xy(q.axe[0]), f = xy(q.axe[1]), ux = Math.sign(f[0] - g[0]) * 20, uy = Math.sign(f[1] - g[1]) * 20; d += '<line class="axe" x1="' + (g[0] - ux) + '" y1="' + (g[1] - uy) + '" x2="' + (f[0] + ux) + '" y2="' + (f[1] + uy) + '" stroke="#e2543b" stroke-width="4" stroke-dasharray="12 7"/>'; }
        q.traits.forEach(function (t) { d += li(t[0], t[1], '#2b3358', 6); }); if (q.trace && s.length === 2) { var a = xy(s[0]), b = xy(s[1]), e = Math.hypot(b[0] - a[0], b[1] - a[1]), x = (b[0] - a[0]) / e * 18, y = (b[1] - a[1]) / e * 18; d += '<line x1="' + (a[0] - x) + '" y1="' + (a[1] - y) + '" x2="' + (b[0] + x) + '" y2="' + (b[1] + y) + '" stroke="#e2543b" stroke-width="5"/>'; } else for (i = 1; i < suite.length; i++) d += li(suite[i - 1], suite[i], '#e2543b');
        if (q.cercle && s.length === 2) { var o = xy(s[0]), R = Math.hypot(xy(s[1])[0] - o[0], xy(s[1])[1] - o[1]); d += '<circle cx="' + o[0] + '" cy="' + o[1] + '" r="' + R + '" fill="rgba(226,84,59,.1)" stroke="#e2543b" stroke-width="5"/>'; }
        for (i = 0; i < q.l * q.h; i++) { p = xy(i); var cr = q.croix && q.croix.indexOf(i) >= 0; d += '<g class="cible pt' + (s.indexOf(i) >= 0 ? ' mis' : '') + '" data-k="' + i + '" role="button" tabindex="0" aria-label="point ligne ' + (Math.floor(i / q.l) + 1) + ' colonne ' + (i % q.l + 1) + '"><rect class="fond" x="' + (p[0] - 23) + '" y="' + (p[1] - 23) + '" width="46" height="46" rx="23"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (s.indexOf(i) >= 0 ? 9 : 4) + '"/>' + (cr ? '<path d="M' + (p[0] - 9) + ' ' + (p[1] - 9) + 'l18 18m0-18l-18 18" stroke="#2f8fd0" stroke-width="4"/>' : '') + '</g>'; }
        z.innerHTML = X.svg(M * 2 + (q.l - 1) * PAS, M * 2 + (q.h - 1) * PAS, d); $('#ok').disabled = s.length < q.n;
      };
      verifier(function () { juger(q.juste(s), function () { s = q.sol.slice(); m(); }, function () { s = []; m(); }); }); m(); toucher(z, function (i) { i = +i; var j = s.indexOf(i); if (j >= 0) s.splice(j, 1); else { if (s.length >= q.n) s.shift(); s.push(i); } SON.tic(); m(); });
    },
    robot: function (z) {
      var p = [], enRoute = false, NOM = { a: 'Avancer', g: 'Tourner à gauche', d: 'Tourner à droite' }, IC = { a: 'M12 20V5M5 12l7-7 7 7', g: 'M20 19v-6a5 5 0 0 0-5-5H5M10 3L5 8l5 5', d: 'M4 19v-6a5 5 0 0 1 5-5h10M14 3l5 5-5 5' }, ic = function (c) { return '<svg viewBox="0 0 24 24" class="fleche"><path d="' + IC[c] + '"/></svg>'; };
      z.innerHTML = '<div class="terrain"></div><div class="programme"></div><div class="ordres">' + ['g', 'a', 'd'].map(function (c) { return '<button type="button" data-k="' + c + '" aria-label="' + NOM[c] + '">' + ic(c) + '<span>' + { a: 'Avancer', g: 'Gauche', d: 'Droite' }[c] + '</span></button>'; }).join('') + '<button type="button" data-k="x" aria-label="Effacer le dernier ordre">⌫</button></div>';
      var terrain = $('.terrain', z), m = function () { $('.programme', z).innerHTML = p.length ? p.map(function (c) { return '<i class="' + c + '">' + ic(c) + '</i>'; }).join('') : '<em>Ton programme</em>'; $('#ok').disabled = !p.length; }, place = function (r) { terrain.innerHTML = X.plateau(q.l, q.h, r, q.but); };
      var partir = function (prog, apres) { var r = q.depart.slice(), i = 0; enRoute = true; place(r); (function un() { if (i >= prog.length) { enRoute = false; apres(r); return; } var n = X.pas(r, prog[i]); $$('.programme i', z).forEach(function (e, j) { e.classList.toggle('ici', j === i); }); i++; if (n[0] < 0 || n[1] < 0 || n[0] >= q.l || n[1] >= q.h) { enRoute = false; apres(null); return; } r = n; place(r); plusTard(un, CALME.matches ? 250 : 480); })(); };
      place(q.depart); var b = verifier(function () { if (enRoute) return; b.disabled = true; partir(p, function (r) { var ok = !!r && r[0] === q.but[0] && r[1] === q.but[1]; b.disabled = false; juger(ok, function () { p = q.sol.slice(); m(); partir(p, function () { }); }, function () { plusTard(function () { place(q.depart); }, 700); }); }); }); b.textContent = 'Partir'; m();
      toucher(z, function (c) { if (enRoute) return; if (c === 'x') p.pop(); else if (p.length < 10) p.push(c); SON.tic(); m(); });
    },
    barres: function (z) {
      var h = q.noms.map(function () { return 0; }), MAX = 8, m = function () { z.innerHTML = '<div class="diagramme">' + q.noms.map(function (n, i) { return '<div class="barre c' + i + '"><button type="button" data-k="+' + i + '" aria-label="Monter ' + n + '">+</button><div class="tube" aria-label="' + n + ' : ' + h[i] * (q.pas || 1) + '">' + Array.apply(null, Array(MAX)).map(function (x, j) { return '<i class="' + (MAX - j <= h[i] ? 'ok' : '') + '"></i>'; }).join('') + '</div><b>' + h[i] * (q.pas || 1) + '</b><button type="button" data-k="-' + i + '" aria-label="Baisser ' + n + '">−</button><span>' + n + '</span></div>'; }).join('') + '</div>'; };
      m(); verifier(function () { var but = q.bon.map(function (x) { return x / (q.pas || 1); }); juger(h.join() === but.join(), function () { h = but.slice(); m(); }); if (h.join() !== but.join() && essais === 1) aide('Regarde encore « ' + q.noms.filter(function (n, i) { return h[i] !== but[i]; })[0] + ' » : la barre n’a pas la bonne hauteur.'); }); toucher(z, function (a) { var i = +a[1]; h[i] = Math.max(0, Math.min(MAX, h[i] + (a[0] === '+' ? 1 : -1))); SON.tic(); m(); });
    },
    multi: function (z) {
      var s = []; z.innerHTML = '<div class="modele">' + q.modele + '</div><div class="faces">' + q.options.map(function (o, i) { return carte(o, i); }).join('') + '</div>'; var total = Object.keys(q.bon).reduce(function (a, g) { return a + q.bon[g]; }, 0), m = function () { $$('.faces button', z).forEach(function (b, i) { b.classList.toggle('mis', s.indexOf(i) >= 0); b.setAttribute('aria-pressed', s.indexOf(i) >= 0); }); $('#ok').textContent = 'Vérifier (' + s.length + ')'; $('#ok').disabled = !s.length; };
      verifier(function () { var c = {}; s.forEach(function (i) { var g = q.options[i].g; c[g] = (c[g] || 0) + 1; }); var ok = s.length === total && Object.keys(q.bon).every(function (g) { return c[g] === q.bon[g]; }); juger(ok, function () { var r = {}; s = []; q.options.forEach(function (o, i) { r[o.g] = r[o.g] || 0; if (q.bon[o.g] && r[o.g] < q.bon[o.g]) { r[o.g]++; s.push(i); } }); m(); }); if (!ok && essais === 1) aide(s.length !== total ? 'Tu as pris ' + s.length + ' face' + (s.length > 1 ? 's' : '') + '. Il en faut ' + total + '.' : 'Le nombre de faces est bon. Mais elles ne se ferment pas : regarde leur forme.'); });
      m(); toucher($('.faces', z), function (i) { i = +i; var j = s.indexOf(i); if (j < 0) s.push(i); else s.splice(j, 1); SON.tic(); m(); });
    },
    cubes: function (z) {
      var t = [0, 0, 0, 0, 0, 0, 0, 0, 0]; z.innerHTML = '<figure><figcaption>' + (q.plan ? 'Le plan' : 'Le modèle') + '</figcaption>' + (q.plan || X.cubesIso(q.modele)) + '</figure><figure class="moi"><figcaption>Ta construction</figcaption><div></div></figure><div class="sol"></div>';
      var m = function () { $('.moi div', z).innerHTML = X.cubesIso(t); $('.sol', z).innerHTML = '<div class="grille9">' + t.map(function (n, i) { return '<button type="button" data-k="' + i + '" class="h' + n + '" aria-label="case ' + (i + 1) + ', hauteur ' + n + '"></button>'; }).join('') + '</div>'; }; m();
      verifier(function () { juger(t.join() === q.modele.join(), function () { t = q.modele.slice(); m(); }); }); toucher(z, function (i) { t[+i] = (t[+i] + 1) % 4; SON.tic(); m(); });
    }
  };

  // les gestes du CE1 (gestes.js) : partager, poser une opération, peser, tourner les aiguilles…
  Object.keys(window.Gestes || {}).filter(function (n) { return n !== 'morceaux' && n !== 'quadrillage' && n !== 'outils' && (Gestes.outils || []).indexOf(n) < 0; }).forEach(function (n) {
    T[n] = function (z, vue) { window.Gestes[n](z, vue, q, { X: X, juger: juger, verifier: verifier, toucher: toucher, clavier: clavier, plusTard: plusTard, tic: SON.tic, coup: SON.coup, note: note, muet: function () { return memo.muet; }, ecrire: function (e, t) { if (deFrancais()) ecrire(e, t); else e.textContent = t.replace(/ \?/, '\u00a0?'); }, dire: function (t, table) { dire(t, table || 'gestes'); }, actif: function () { return pret && !$('#scene').classList.contains('finie'); }, conseil: function (t) { if (essais === 1) aide(t); } }); };
  });

  /* ---------- la barre du haut ---------- */
  function muet() { $('#son').setAttribute('aria-pressed', memo.muet); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; if (memo.muet) taire(); garder(); muet(); consigne(); }); muet();
  $('#maison').addEventListener('click', function () { if (C && !confirm('Arrêter le contrôle ? Il ne sera pas noté.')) return; cahier(); }); $('#grand').addEventListener('click', function () { annoncer(-1); }); $('#redire').addEventListener('click', function () { dire(document.body.dataset.ecran === 'cahier' ? presentation() : aRedire || ($('#aide').hidden ? redit($('#dit')) : redit($('#aide')))); });
  $('#suite').addEventListener('click', function () { commencer(this.dataset.cle); }); $('#parties').addEventListener('click', function (ev) { var c = ev.target.closest('.controler'), b = ev.target.closest('.ligne'); if (c) annoncer(+c.dataset.partie); if (b) commencer(b.dataset.cle); });
  $('#parties').addEventListener('click', franchir); $('#scene').addEventListener('click', function (ev) { if (ev.target.closest('.pont')) franchir(ev); });
  $('#sommaire').addEventListener('click', function (ev) { var a = ev.target.closest('[data-partie]'), t; if (!a) return; t = lignes.filter(function (l) { return l.partie === +a.dataset.partie; }); dire(prog.parties[+a.dataset.partie].nom + '. ' + t.filter(function (l) { return memo.faits[l.cle]; }).length + ' sur ' + t.length + '.'); });
  // descendu dans le détail, un bouton ramène à la carte
  function versCarte() { $('#versCarte').hidden = document.body.dataset.ecran !== 'cahier' || $('#sommaire').getBoundingClientRect().bottom > 80; } window.addEventListener('scroll', versCarte, { passive: true });
  $('#prepares').addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (b) preparer(+(b.dataset.preparer || b.dataset.entrainer), !b.dataset.preparer); });
  $('#classes').addEventListener('click', function (ev) { var b = ev.target.closest('[data-classe]'); if (b) choisirClasse(classe(b.dataset.classe)); });
  $('#matieres').addEventListener('click', function (ev) { var b = ev.target.closest('[data-matiere]'); if (b) choisirMatiere(b.dataset.matiere); });
  // un autre pays : la classe du même âge, ou la plus proche
  $('#pays').addEventListener('click', function (ev) { var b = ev.target.closest('[data-pays]'), c = b && PAYS.filter(function (x) { return x.id === b.dataset.pays; })[0], r = rang(prog); if (!c) return; if (c === pays(prog)) { dire(c.ecole + '. ' + presentation()); return; } choisirClasse(deCePays(c).sort(function (x, y) { return Math.abs(rang(x) - r) - Math.abs(rang(y) - r); })[0]); });
  $('#lestextes').addEventListener('toggle', function () { if (this.open) $('#textes').innerHTML = prog.parties.map(function (pa) { return '<h4>' + esc(pa.nom) + '</h4><ul>' + pa.lignes.map(function (l) { return '<li><b>' + esc(l[1]) + '.</b> <span lang="fr">' + esc(l[2]) + '</span></li>'; }).join('') + '</ul>'; }).join(''); });
  $('#couvert').addEventListener('toggle', function () { if (this.open && !$('#tableau').innerHTML) Couverture.poser($('#tableau'), false); });
  window.addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  window.Cahier = { aLaMain: function () { aMain = { des: 0, fait: false }; }, passer: function (n) { if (L) { k = n; poser(); } }, lignes: function () { return lignes; }, question: function () { return q; }, etat: function () { return { k: k, essais: essais, pret: pret, fautes: fautes, ligne: L && L.cle }; }, commencer: commencer, memo: memo, controle: function () { return C; }, annoncer: annoncer, debuter: debuter, conseil: function () { var c = conseil(pays(prog)); return c && c.id; }, programme: function () { return prog.id; }, pays: PAYS };
  cahier(); var voulu = ADRESSE.ligne; if (voulu && lignes.some(function (l) { return l.id === voulu; })) commencer(prog.id + '/' + voulu);
})();
