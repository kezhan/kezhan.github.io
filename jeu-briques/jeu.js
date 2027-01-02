/* « Avec mes briques » : l'accueil (les modèles, les questions), mes briques (on touche, on compte), un modèle à monter en 3D, ses questions (enigmes.js), et la table libre.
 * Les lois des briques : pieces.js ; les modèles : modeles.js ; la 3D : vue.js, chargée seulement quand on ouvre la table ; les dessins plats : dessins.js.
 * « À essayer sur la vraie table » : les essais de joueurs/briques.js, joués par pile.js, balance.js, maison.js, voute.js, part.js, miroir.js, pente.js, robot.js et essais.js (deviner, comprendre, faire en vrai, comparer). ?essai=pile ouvre le sien tout de suite.
 * Gardé sur l'appareil : briques-v1 { faits: { chien: 1, mur: 1… } } (joueurs.js en fait des points) ; briques-v1-journal { muet, sac: { b24: 6… }, creation: [pièces], vrai: { chien: 1 }, table: { pile: { … } } } (un essai commencé, qui attend d'être fait sur la vraie table).
 * Tout est ouvert, même sans avoir compté ses briques. Le niveau (Joueurs.difficulte), jamais affiché, choisit les mots, l'ordre des modèles, une pièce à la fois ou plusieurs, et la taille des questions. */
(function () {
  'use strict';
  var K = window.Briques, M = window.Modeles, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'briques-v1', JOURNAL = 'briques-v1-journal', MAXI = 60, VITE = /[?&]presse/.test(location.search), CALME = VITE || window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and inks follow the age
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, ic = D.icone;
  function insec(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3})/g, '$1\u202f'); }
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var QUESTIONS = ['mur', 'deux', 'pont'], ESSAIS = window.EssaisBriques ? window.EssaisBriques.LISTE : [], enCours = {}, memo = { faits: {} }, lu = lire(CLE).faits || {}, jl = lire(JOURNAL), sac = {}, vrai = {};
  M.liste.map(function (m) { return m.id; }).concat(['q-mur', 'q-deux', 'q-pont', 'cree', 'e-accroche'], ESSAIS.map(function (e) { return 'e-' + e.i; })).forEach(function (k) { if (lu[k] === 1) memo.faits[k] = 1; if (jl.vrai && jl.vrai[k] === 1) vrai[k] = 1; });
  K.ORDRE.forEach(function (t) { var n = jl.sac && Math.round(+jl.sac[t]); if (n > 0) sac[t] = Math.min(MAXI, n); }); S.muet = jl.muet === true;
  ESSAIS.forEach(function (e) { var x = jl.table && jl.table[e.i]; if (x && typeof x === 'object' && !Array.isArray(x)) enCours[e.i] = x; });
  var creation = Array.isArray(jl.creation) ? jl.creation.filter(function (p) { return p && K.T[p.t] && D.C[p.c] && [p.x, p.y, p.z, p.r].every(function (v) { return Number.isInteger(v) && Math.abs(v) < 200; }); }).slice(0, 200) : [];
  if (!creation.every(function (p, i) { return !K.refus(creation.slice(0, i), p); })) creation = [];
  function journal() { ecrire(JOURNAL, { muet: S.muet, sac: sac, creation: creation, vrai: vrai, table: enCours }); }
  function total() { return K.ORDRE.reduce(function (n, t) { return n + (sac[t] || 0); }, 0); }
  function tranche() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === null || n === undefined ? 1 : n < 6.5 ? 0 : n < 9.5 ? 1 : 2; }
  function resultat(v) { try { if (J && J.resultat) J.resultat(v); } catch (e) { /* sans joueur */ } }
  function fait(k) { if (!memo.faits[k]) { memo.faits[k] = 1; ecrire(CLE, memo); } }

  /* ---------- Plot parle ---------- */
  var humeur = '', dernier = '', ecran = 'accueil', tour = 0, niv = 1;
  function dit(t, h) { t = insec(t); h = h || 'content'; $('#bulle').textContent = t; if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.plot(h); } dernier = t; S.dire(t + choixDits()); }
  function fin(x) { return /[.!?…]$/.test(x) ? '' : '.'; }
  function choixDits() { var l = qsa('#outils .gros:not(:disabled)').map(function (b) { return b.getAttribute('aria-label') || b.textContent.trim(); }).filter(Boolean); return ecran === 'accueil' || ecran === 'sac' ? '' : l.length > 1 ? ' Au choix : ' + l.join(' ; ou : ') + fin(l[l.length - 1]) : l.length ? ' ' + l[0] + fin(l[0]) : ''; }
  $('#redire').onclick = function () { S.dire($('#feuille').hidden ? dernier + choixDits() : $('#page').innerText); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.reglerMuet(!S.muet); journal(); boutonSon(); };
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }

  /* ---------- d'un écran à l'autre ---------- */
  var vue = null, attente = null, plat = false, gestes = {}, etatJeu = {};
  function montrer(e, titre) {
    tour++; S.taire(); fermer(); ecran = e; gestes = {}; etatJeu = {}; niv = tranche(); var table = e !== 'accueil' && e !== 'sac'; document.body.className = table ? 'cahier e-stand' : 'cahier'; document.body.dataset.ecran = e; ['accueil', 'sac', 'stand'].forEach(function (s) { $('#' + s).hidden = s !== (table ? 'stand' : e); });
    $('#maison').hidden = e === 'accueil'; $('#retour').hidden = e !== 'accueil'; $('#titre').textContent = insec(titre || 'Avec mes briques'); $('#outils').innerHTML = ''; $('#tapis').hidden = true; $('#tapis').innerHTML = ''; $('#bDessus').setAttribute('aria-pressed', 'false'); scrollTo(0, 0); if (vue) { vue.vider(); vue.plaque(0); vue.ombrePiece(null); vue.evt.touche = vue.evt.saisir = null; vue.bord(null); vue.dezoom(); } if (window.Cordes) window.Cordes.taire();
  }
  // la 3D arrive ; en attendant, ou si l'appareil n'en a pas, le dessin plat de « liste » reste là. suite(vue ou null)
  function table(liste, suite) {
    var ici = tour; platDe(vue ? null : liste); if (vue || plat) return suite(vue);
    attente = attente || import('./vue.js?v=6').then(function (m) { vue = m.creerVue($('#toile'), CALME); }).catch(function (e) { plat = true; $('#toile').hidden = true; $('#coins').hidden = true; if (window.console && !/WebGL/i.test(String(e))) console.warn(e); });
    attente.then(function () { if (ici !== tour) return; if (vue) platDe(null); suite(vue); });
  }
  function platDe(l) { $('#plat').hidden = !l; if (l) $('#plat').innerHTML = D.iso(l); }
  $('#bTourner').innerHTML = ic('tourner'); $('#bDessus').innerHTML = ic('dessus');
  $('#bTourner').onclick = function () { if (vue) vue.cote(vue.lacet() + Math.PI / 4); };
  var penche = 0.42; $('#bDessus').onclick = function () { if (!vue) return; var d = $('#bDessus'), v = d.getAttribute('aria-pressed') !== 'true'; d.setAttribute('aria-pressed', v); if (v) penche = Math.min(1, vue.tangage()); vue.cote(v ? Math.round(vue.lacet() / (Math.PI / 2)) * Math.PI / 2 : vue.lacet() + 0.5, v ? 1.5 : penche); };
  $('#toile').addEventListener('keydown', function (e) {      // au clavier : gauche et droite tournent, haut et bas choisissent une brique, Entrée la touche
    if (!vue) return; if (gestes.clavier && gestes.clavier(e.key)) { e.preventDefault(); return; } var l = vue.liste(), n = l.length;
    if (e.key === 'ArrowLeft' || e.key === 'ArrowRight') vue.cote(vue.lacet() + (e.key === 'ArrowLeft' ? 0.4 : -0.4)); else if (gestes.touche && n && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) { gestes.ici = ((gestes.ici === undefined ? -1 : gestes.ici) + (e.key === 'ArrowUp' ? 1 : n - 1) + n) % n; vue.souligner([gestes.ici]); } else if (gestes.touche && e.key === 'Enter' && gestes.ici !== undefined) gestes.touche({ i: gestes.ici, x: l[gestes.ici].x, z: l[gestes.ici].z }); else return; e.preventDefault();
  });
  function toucher(f) { gestes.touche = f; document.body.classList.toggle('touche', !!f); if (vue) vue.evt.touche = f; $('#toile').setAttribute('aria-label', f ? 'Les briques en 3D. Touche une brique. Au clavier : flèches et Entrée.' : 'Les briques en 3D. Glisse pour tourner.'); }
  function outils(html, actions) { var z = $('#outils'); z.innerHTML = html; qsa('[data-a]', z).forEach(function (b) { b.onclick = function () { S.bruit('pose'); actions[b.dataset.a](b); }; }); z.scrollTop = 0; }
  function gros(a, t, clair) { return '<button type="button" class="gros' + (clair ? ' clair' : '') + '" data-a="' + a + '">' + insec(t) + '</button>'; }
  $('#maison').onclick = function () { accueil(); };

  /* ---------- l'accueil ---------- */
  var FAITS = {};      // ce que chaque modèle donne avec le sac d'aujourd'hui
  function calculer() { FAITS = {}; var n = total(); M.liste.forEach(function (m) { var r = n ? K.adapter(m.l, sac, 260) : null, q = n && !r ? K.manque(m.l, sac) : {}; FAITS[m.id] = { r: r, manque: q, il: Object.keys(q).reduce(function (s, t) { return s + q[t]; }, 0) }; }); return M.liste.filter(function (m) { return FAITS[m.id].r; }).length; }
  var ENTREES = { mur: ['Pourquoi un mur se casse ?', [['b24', 0, 0, 0, 0, 'rouge'], ['b24', 4.3, 0, 0, 0, 'rouge'], ['b24', 0, 0, 3, 0, 'orange'], ['b24', 4.3, 0, 3, 0, 'orange']]], deux: ['Deux briques : combien de façons ?', [['b24', 0, 0, 0, 0, 'rouge'], ['b24', 1, 1, 3, 1, 'jaune']]], pont: ['Quel pont porte une pomme ?', [['b22', 0, 0, 0, 0, 'gris'], ['b22', 6, 0, 0, 0, 'gris'], ['b24', 0, 0, 3, 0, 'bleu'], ['b24', 4, 0, 3, 0, 'bleu'], ['b24', 2, 0, 6, 0, 'jaune']]] };
  function piece(a) { return { t: a[0], x: a[1], z: a[2], y: a[3], r: a[4], c: a[5] }; }
  // treize essais, c'est trop d'un coup : quatre qui vont à l'âge, ceux qui attendent d'être racontés, et les autres d'un toucher
  var AGE = [['maison', 'balance', 'pyramide', 'boulier'], ['balance', 'robot', 'pile', 'maison'], ['pile', 'voute', 'balance', 'robot']], tousEssais = false;
  function choisis() { var a = AGE[niv], n = 0, l = ESSAIS.slice().sort(function (x, y) { return place(x) - place(y); }); function place(e) { var k = a.indexOf(e.i); return (enCours[e.i] ? -100 : 0) + (k < 0 ? 20 : k) + (memo.faits['e-' + e.i] ? 40 : 0) + ESSAIS.indexOf(e) / 100; } return tousEssais ? l : l.filter(function (e) { return enCours[e.i] || n++ < 4; }).slice(0, Math.max(4, l.filter(function (e) { return enCours[e.i]; }).length)); }
  function accueil() {
    montrer('accueil'); var n = total(), pret = calculer(), l = M.liste.slice().sort(function (a, b) { return rang(a) - rang(b); });
    function rang(m) { return (n && !FAITS[m.id].r ? 10 : 0) + Math.abs(m.niv - niv) * 2 + (memo.faits[m.id] ? 1 : 0) + M.liste.indexOf(m) / 100; }
    $('#accueil').innerHTML = '<button type="button" class="monsac" data-va="sac"><span class="pile" aria-hidden="true">' + D.piece('b24') + D.piece('b22') + D.piece('b12') + '</span><span>' + (n ? insec('Mes briques : ' + n) + '<small>' + insec(pret > 1 ? pret + ' modèles possibles avec elles.' : pret ? 'Un modèle possible avec elles.' : 'Encore quelques-unes, et un modèle sera possible.') + '</small>' : 'Quelles briques as-tu ?<small>Touche ici, on les compte.</small>') + '</span>' + ic('avant') + '</button><h2>' + insec('Devine, puis essaie sur la vraie table') + '</h2><div class="questions essais">' + choisis().map(function (e) { return '<button type="button" class="question" data-e="' + e.i + '"><img src="images/essai-' + e.i + '.webp?v=1" alt="" width="264" height="198"><span><small>' + insec(enCours[e.i] ? 'Tu l’as essayé ?' : e.m) + '</small>' + insec(nomEssai(e)) + (memo.faits['e-' + e.i] ? ' <i aria-label="trouvé">★</i>' : '') + '</span></button>'; }).join('') + '</div>' + (tousEssais ? '' : '<button type="button" class="gros clair tous" data-va="tous">' + insec('Tous les essais (' + ESSAIS.length + ')') + ic('avant') + '</button>') + '<h2>' + insec('Avec mes briques, je construis') + '</h2><div class="modeles">' + l.map(function (m) {
      var f = FAITS[m.id], e = !n ? '<span class="etat">' + m.l.length + ' pièces</span>' : f.r ? '<span class="etat oui">' + ic('oui') + 'Tu peux !</span>' : '<span class="etat">manque ' + f.il + '</span>'; return '<button type="button" class="carte' + (memo.faits[m.id] ? ' fait' : '') + '" data-m="' + m.id + '"><img src="images/' + m.id + '.webp?v=1" alt="" width="480" height="360">' + e + '<b>' + insec(m.nom) + '</b></button>';
    }).join('') + '</div><h2>' + insec('Et pourquoi ?') + '</h2><div class="questions">' + QUESTIONS.map(function (q) { return '<button type="button" class="question" data-q="' + q + '">' + D.iso(ENTREES[q][1].map(piece)) + '<span>' + insec(ENTREES[q][0]) + (memo.faits['q-' + q] ? ' <i aria-label="trouvé">★</i>' : '') + '</span></button>'; }).join('') + '<button type="button" class="question creer" data-va="creer">' + D.iso([['b22', 0, 0, 0, 0, 'vert'], ['b12', 0, 0, 3, 0, 'jaune'], ['b11', 0, 0, 6, 0, 'rouge']].map(piece)) + '<span>' + insec('Et toi, qu’inventes-tu ?') + '</span></button></div><button type="button" class="parents" data-va="parents">Pour les parents</button>';
    qsa('[data-m]').forEach(function (b) { b.onclick = function () { modele(b.dataset.m); }; }); qsa('[data-q]').forEach(function (b) { b.onclick = function () { question(b.dataset.q); }; }); qsa('[data-e]').forEach(function (b) { b.onclick = function () { essai(b.dataset.e); }; }); qsa('[data-va]').forEach(function (b) { b.onclick = function () { ({ sac: monSac, creer: creer, parents: parents, tous: function () { var y = scrollY, avant = choisis().length; tousEssais = true; accueil(); scrollTo(0, y); var b = qsa('[data-e]')[avant]; if (b) b.focus({ preventScroll: true }); } })[b.dataset.va](); }; });
    dit(!n ? 'Des briques à la maison ? Dis-moi lesquelles, et je te montre quoi construire. Ou choisis tout de suite !' : pret ? 'Avec tes briques, tu peux déjà construire tout ce qui est en vert.' : 'Il me faut encore quelques briques. Tu peux quand même tout essayer ici.');
  }

  /* ---------- mes briques ---------- */
  var toutes = false; function monSac() {
    montrer('sac', 'Mes briques'); var base = ['b24', 'b22', 'b12', 'b11', 'b14', 'b23'], l = K.ORDRE.filter(function (t) { return niv > 0 || toutes || base.indexOf(t) >= 0 || sac[t]; });
    $('#sac').innerHTML = '<div class="casiers">' + l.map(function (t) { return '<div class="casier" data-t="' + t + '"><button type="button" class="plus">' + D.piece(t) + '</button><span class="nb" aria-hidden="true"></span><button type="button" class="moins">' + ic('moins') + '</button></div>'; }).join('') + '</div><div class="piedsac">' + (l.length < K.ORDRE.length ? '<button type="button" class="gros clair" id="autres">J’en ai d’autres</button>' : '') + '<button type="button" class="gros" id="voir"></button></div><p class="prudence">' + insec('Parents : ces pièces s’avalent. Jamais avant 3 ans, ni à portée d’un tout-petit.') + '</p>';
    function maj(t) { var z = $('.casier[data-t="' + t + '"]'), n = sac[t] || 0; z.classList.toggle('vide', !n); $('.nb', z); z.querySelector('.nb').textContent = n; z.querySelector('.plus').setAttribute('aria-label', K.T[t].n + ' : ' + n + '. En ajouter une'); z.querySelector('.moins').setAttribute('aria-label', 'En enlever une'); }
    var montre = 0; function pied() { var n = calculer(); $('#voir').innerHTML = insec(n ? 'Tu peux construire ' + n + (n > 1 ? ' modèles !' : ' modèle !') : 'Voir les modèles'); return n; } l.forEach(maj); montre = pied();
    qsa('.casier').forEach(function (z) {
      var t = z.dataset.t; function change(d) { var n = Math.max(0, Math.min(MAXI, (sac[t] || 0) + d)); if (n === (sac[t] || 0)) return; if (n) sac[t] = n; else delete sac[t]; S.bruit(d > 0 ? 'pose' : 'roule'); maj(t); journal(); var p = pied(); if (p > montre) { var neuf = M.liste.filter(function (m) { return FAITS[m.id].r; }); dit(n + ' ! Avec tes briques, ' + (p === 1 ? 'tu peux déjà construire : ' + neuf[0].nom.toLowerCase() + ' !' : 'tu as maintenant ' + p + ' modèles possibles !'), 'joie'); S.bruit('juste'); } else if (niv === 0) S.dire(String(n)); montre = p; }
      z.querySelector('.plus').onclick = function () { change(1); }; z.querySelector('.moins').onclick = function () { change(-1); };
    });
    if ($('#autres')) $('#autres').onclick = function () { toutes = true; monSac(); }; $('#voir').onclick = accueil;
    dit(niv === 0 ? 'Prends une brique. Tu la vois ici ? Touche-la. Une fois pour chaque brique !' : 'Trie tes briques en tas, puis touche chaque dessin autant de fois que tu en as. Pas besoin de tout compter !', 'cherche');
  }

  /* ---------- un modèle ---------- */
  var NOMBRES = ['', 'une', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit'];
  function nommer(l) { var n = K.compte(l), t = K.ORDRE.filter(function (x) { return n[x]; }).map(function (x) { var k = n[x], nom = K.T[x].n; return (NOMBRES[k] || k) + ' ' + (k > 1 ? nom.replace(/^(brique|plaque|pièce)/, '$1s') : nom); }); return t.length > 1 ? t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1] : t[0]; }
  function lots(l, manque) { var n = {}, o = []; l.forEach(function (p) { var k = p.t + p.c; if (!n[k]) { n[k] = { t: p.t, c: p.c, n: 0 }; o.push(n[k]); } n[k].n++; }); return '<div class="plateau' + (o.length > 5 ? ' petit' : '') + '">' + o.map(function (x) { return '<span class="lot' + (manque && manque[x.t] ? ' manque' : '') + '" role="img" aria-label="' + x.n + ' ' + K.T[x.t].n + '">' + D.piece(x.t, x.c) + '×' + x.n + '</span>'; }).join('') + '</div>'; }
  function modele(id) {
    var m = M.un(id); if (!m) return accueil(); montrer('modele', m.nom); calculer(); var f = FAITS[id], l = (f.r ? f.r.l : m.l).map(function (p, i) { return { t: p.t, x: p.x, z: p.z, y: p.y, r: p.r, c: p.c, e: niv === 0 ? i : p.e }; }), n = l[l.length - 1].e + 1, k = -1, bonnes = M.bonnes(m, l), pris = {}, essais = 0, occupe = false;
    etatJeu = { id: id, l: l, n: n, get k() { return k; }, get occupe() { return occupe; }, bonnes: bonnes, phase: 'sortir' }; document.body.dataset.modele = id;
    table(l, function (v) { if (v) { v.poser(l); v.cote(m.lace, 0.42); } toucher(null); sortir(); });
    function sortir() {
      etatJeu.phase = 'sortir'; k = -1; if (vue) { vue.etape(n, false); vue.souligner([]); } else platDe(l); var mq = total() && !f.r ? f.manque : null;
      outils(lots(l, mq) + '<div class="marche">' + gros('go', 'On construit !') + '</div>', { go: function () { avancer(1); } });
      dit((f.r && f.r.change ? m.nom + ', avec tes briques à toi.' : m.dit[niv]) + (mq ? ' Il te manque ' + (f.il > 1 ? f.il + ' pièces' : 'une pièce') + ' : construis-le ici, ou invente autre chose à la place.' : f.r && f.r.change ? ' Il te manquait des pièces : je les ai remplacées par de plus petites, et tout tient.' : ' Sors ces pièces.'));
    }
    function avancer(d) {
      k += d; if (k < 0) return sortir(); if (k >= n) return chercher(); etatJeu.phase = 'pas'; var neuves = l.filter(function (p) { return p.e === k; }), ids = l.map(function (p, i) { return p.e === k ? i : -1; }).filter(function (i) { return i >= 0; }), vues = l.filter(function (p) { return p.e <= k; });
      if (vue) { vue.bonCote(vues, ids); vue.etape(k, d > 0, function () { S.bruit('pose'); }); if ($('#bDessus').getAttribute('aria-pressed') === 'true') vue.cote(vue.lacet(), 1.5); } else platDe(vues);
      outils(lots(neuves) + '<div class="marche"><button type="button" class="rond" data-a="retour" aria-label="L’étape d’avant">' + ic('arriere') + '</button><div class="barre" role="img" aria-label="Étape ' + (k + 1) + ' sur ' + n + '"><i style="width:' + Math.round((k + 1) / n * 100) + '%"></i></div>' + gros('suite', k === n - 1 ? 'Fini !' : 'Suivant') + '</div>', { retour: function () { avancer(-1); }, suite: function () { avancer(1); } });
      dit((k ? 'Prends ' : 'D’abord, prends ') + nommer(neuves) + '. ' + (k ? niv === 0 ? 'Tourne la table pour bien voir.' : 'Appuie bien.' : 'Pose sur la table, comme ici.'), 'cherche');
    }
    function chercher() {
      k = n; etatJeu.phase = 'chercher'; if (!vue) { fait(id); return fin('Fini ! ' + m.nom + ' est debout. '); } vue.etape(n, false); vue.souligner([]); outils('', {}); toucher(retirer); dit('Bravo ! ' + m.cherche, 'cherche');
    }
    function retirer(q) {
      if (occupe || etatJeu.phase !== 'chercher') return; if (q.i < 0) { dit('Touche une brique du modèle.', 'cherche'); return; } occupe = true; essais++; var i = q.i, t = K.tombe(l, i), g = K.morceaux(l, i).filter(function (z) { return t.indexOf(z[0]) >= 0; }), bon = bonnes.indexOf(i) >= 0, coupe = !g.length && K.morceaux(l, i).length > 1; pris[i] = 1; S.bruit('roule');
      vue.enlever(i, function () {
        if (g.length) { S.bruit('non'); vue.chute(g, null, voir); } else if (coupe) { var gr = K.morceaux(l, i), a = gr[0], c = gr[1]; vue.chute([], null, null); vue.secouer(l.map(function (_, j) { return j; }).filter(function (j) { return j !== i; }), voir); if (a && c) S.bruit('roule'); } else vue.secouer(l.map(function (_, j) { return j; }).filter(function (j) { return j !== i; }), voir);
      });
      function voir() {
        if (bonnes.length ? bon : Object.keys(pris).length >= 3) { resultat(true); S.bruit('juste'); fait(id); etatJeu.phase = 'fin'; toucher(null); dit(m.trouve, 'joie'); apres(3200, function () { vue.remettre(); occupe = false; fin(m.trouve + ' '); }); return; }
        if (bonnes.length && !g.length) resultat(false);
        dit(g.length ? bonnes.length ? 'Quelque chose est tombé, mais pas ce qu’on cherche. Essaie une autre brique.' : 'Un petit bout est tombé, mais le reste tient. Encore une ?' : coupe ? 'Elle ne tenait qu’un petit bout. Essaie une autre brique.' : bonnes.length ? 'Tout tient encore ! D’autres briques font le travail. Essaie une autre.' : 'Elle tient toujours ! Essaie encore une autre brique.', g.length ? 'oups' : 'cherche');
        apres(1700, function () { vue.remettre(); if (bonnes.length && essais >= 3) vue.souligner([bonnes[bonnes.length - 1]]); occupe = false; });
      }
    }
    function fin(debut) { etatJeu.phase = 'fin'; var a = m.apres; if (vue) { vue.etape(n, false); vue.souligner([]); } outils(gros('apres', a[1]) + gros('vrai', 'Je le fais en vrai', 1) + gros('change', 'Je le change', 1), { apres: function () { question(a[0]); }, vrai: function () { enVrai(id, m.nom, m.vrai); }, change: function () { creer(l); } }); dit(debut + 'Et maintenant ?', 'joie'); }
  }

  /* ---------- les questions ---------- */
  function prete(v, k) {      // tout ce que jeu.js prête à une question ou à un essai
    return { vue: v, K: K, D: D, S: S, niv: niv, etat: etatJeu, dit: dit, outils: outils, gros: gros, ic: ic, apres: apres, toucher: toucher, gestes: gestes, resultat: resultat, insec: insec, lots: lots, calme: CALME, fini: function () { fait(k); }, modele: modele, question: question, creer: creer, essai: essai };
  }
  function question(q) {
    montrer(q, ENTREES[q][0]); table(ENTREES[q][1].map(piece), function (v) {
      if (!v) { outils(gros('retour', 'Voir les modèles'), { retour: accueil }); dit('Cette question se joue en 3D, et cet appareil ne la montre pas. Essaie sur la table, avec de vraies briques : ' + window.Enigmes.vrai[q]); fait('q-' + q); return; }
      var X = prete(v, 'q-' + q); X.vrai = function (nom) { enVrai('q-' + q, nom, window.Enigmes.vrai[q]); }; window.Enigmes[q](X);
    });
  }

  function nomEssai(e) { return niv === 0 && e.p || e.n; }
  /* ---------- les essais : deviner, comprendre, faire sur la vraie table, comparer ---------- */
  function essai(i, frais) {
    var e = ESSAIS.filter(function (x) { return x.i === i; })[0], F = window.Essais && window.Essais[i]; if (!e || !F) return accueil(); if (frais) delete enCours[i];
    montrer(i, nomEssai(e)); if (enCours[i] && [0, 1, 2].indexOf(enCours[i].n) >= 0) niv = enCours[i].n; (F.plat ? function (_, f) { platDe(null); f(null); } : table)([piece(['b24', 0, 0, 0, 0, 'rouge'])], function (v) {
      var X = prete(v, 'e-' + i); X.e = e; X.sac = sac; X.memo = enCours[i] || null; X.marquer = fait;
      if (!v && !F.plat) { outils(gros('retour', 'Voir les modèles'), { retour: accueil }); dit('Cet essai se montre en 3D, et cet appareil ne la montre pas. Mais la vraie table suffit : ' + F.court); return; }
      X.garder = function (o) { if (o) { o.n = niv; enCours[i] = o; } else delete enCours[i]; journal(); };
      // ce que l'enfant a constaté va aux missions : un parent dit oui. constat : 1 deviné, 2 presque, 3 surprise
      X.declarer = function (cle, nom, quoi, constat) { vrai['e-' + cle] = 1; X.garder(null); try { return !!(J && J.possible && J.actif() && window.Missions && window.Missions.essayer(J.actif().id, 'labo/briques/' + cle, nom, quoi, constat)); } catch (x) { return false; } };
      X.refaire = function () { essai(i, true); }; X.accueil = accueil; F(X);
    });
  }

  /* ---------- la table libre ---------- */
  var DEFIS = [
    { t: ['Fais une tour plus haute que six briques.', 'Une tour de six briques, qui tient debout.', 'Une tour de six briques sur un seul pied de 2 sur 2.'], ok: function (l, n) { return K.morceaux(l).length === 1 && K.bornes(l)[4] >= 18 && (n < 2 || appui(l) <= 4); } },
    { t: ['Fais un pont : une souris doit passer dessous.', 'Un pont : on passe dessous, et tout se tient en un seul morceau.', 'Un pont dont le trou est plus large que ta plus longue brique.'], ok: function (l, n) { return K.morceaux(l).length === 1 && trou(l) >= (n === 0 ? 1 : n === 1 ? 2 : 5); } },
    { t: ['Fais un animal. Qui est-ce ?', 'Change trois pièces à ta construction, sans qu’elle tombe.', 'Un seul pied de 2 sur 2, et le plus large possible : au moins dix plots.'], ok: function (l, n, bouge) { var b = K.bornes(l); return K.morceaux(l).length === 1 && (n === 0 ? l.length >= 5 : n === 1 ? bouge >= 3 && l.length >= 6 : appui(l) <= 4 && Math.max(b[3] - b[0], b[5] - b[2]) >= 10); } }
  ];
  function appui(l) { return l.reduce(function (s, p) { return s + (p.y ? 0 : K.cases(p).length); }, 0); }
  // la largeur du plus grand passage au ras de la table, couvert par une pièce et bordé des deux côtés
  function trou(l) { var sol = {}, toit = {}, m = 0; l.forEach(function (p) { K.cases(p).forEach(function (c) { (p.y ? toit : sol)[c] = 1; }); }); Object.keys(toit).forEach(function (k) { if (sol[k]) return; var c = k.split(',').map(Number); [[1, 0], [0, 1]].forEach(function (d) { var n = 0, x = c[0], z = c[1], a = [x - d[0], z - d[1]]; if (!sol[a]) return; while (toit[[x, z]] && !sol[[x, z]]) { n++; x += d[0]; z += d[1]; } if (sol[[x, z]]) m = Math.max(m, n); }); }); return m; }
  function creer(depart) {
    montrer('creer', 'J’invente'); var libre = !total(), l = [], t = 'b24', c = 'rouge', r = 0, histoire = [], bouge = 0, defi = 0, gagne = false, curseur = null, neuf = Array.isArray(depart);
    var debut = (neuf ? depart : creation).map(function (p) { return { t: p.t, x: p.x, z: p.z, y: p.y, r: p.r, c: p.c }; });
    // les dimensions du modèle repris le mettent au milieu de la plaque
    function reste(x) { return libre ? 99 : Math.max(0, (sac[x] || 0) - (K.compte(l)[x] || 0)); }
    etatJeu = { get l() { return l; }, get defi() { return defi; }, get gagne() { return gagne; }, get t() { return t; }, reste: reste, trou: trou, appui: appui };
    table(debut.length ? debut : [piece(['b24', 0, 0, 0, 0, 'rouge'])], function (v) {
      if (!v) { outils(gros('retour', 'Voir les modèles'), { retour: accueil }); dit('La table libre se joue en 3D, et cet appareil ne la montre pas. Invente avec de vraies briques !'); return; }
      l = debut; v.plaque(9); refaire(true); v.cote(0.5, 0.62); toucher(poserIci); gestes.clavier = clavier; barre(); if (l.length) dit(neuf ? 'À toi de le changer ! Ajoute une pièce, ou touche « Enlever » puis une brique.' : 'Ta construction t’attendait. On continue ?'); else dit('La table est à toi ! Touche la table pour poser une brique. ' + DEFIS[0].t[niv], 'content');
    });
    function cadre() { var b = l.length ? K.bornes(l) : [0, 0, 0, 0, 0, 0]; return [Math.min(b[0] - 1, -4), 0, Math.min(b[2] - 1, -3), Math.max(b[3] + 1, 5), Math.max(b[4] + 3, 6), Math.max(b[5] + 1, 4)]; }
    function boite() { var b = cadre(); return [{ t: 'b11', x: b[0], y: 0, z: b[2], r: 0 }, { t: 'b11', x: b[3] - 1, y: b[4] - 3, z: b[5] - 1, r: 0 }]; }
    function refaire(tout) { if (tout) vue.poser(l, boite()); else vue.cadrer(boite()); creation = l.slice(); journal(); }
    function barre() {
      var types = K.ORDRE.filter(function (x) { return libre ? niv > 0 || x.charAt(0) === 'b' : sac[x]; }); if (types.indexOf(t) < 0) t = types[0]; var oteur = etatJeu.oter;
      outils('<div class="defi">' + insec((gagne ? '★ ' : '') + DEFIS[defi].t[niv]) + '</div><div class="palette" role="group" aria-label="Les pièces">' + types.map(function (x) { return '<button type="button" class="outil" data-a="prendre" data-t="' + x + '" aria-pressed="' + (x === t && !oteur) + '" aria-label="' + K.T[x].n + '"' + (reste(x) ? '' : ' disabled') + '>' + D.piece(x, c) + (libre ? '' : '<span>' + reste(x) + '</span>') + '</button>'; }).join('') + '</div><div class="couleurs" role="group" aria-label="La couleur">' + ['rouge', 'jaune', 'bleu', 'vert', 'blanc', 'noir'].map(function (x) { return '<button type="button" class="couleur" data-a="peindre" data-c="' + x + '" aria-pressed="' + (x === c) + '" aria-label="' + x + '"><i style="background:' + D.C[x] + '"></i></button>'; }).join('') + '</div><button type="button" class="rond" data-a="pivoter" aria-label="Tourner la pièce d’un quart de tour">' + ic('tourner') + '</button><button type="button" class="rond" data-a="annuler" aria-label="Annuler"' + (histoire.length ? '' : ' disabled') + '>' + ic('annuler') + '</button><button type="button" class="gros clair" data-a="oter" aria-pressed="' + !!oteur + '">' + (oteur ? 'Poser' : 'Enlever') + '</button>' + gros('defi', 'Autre défi', 1) + gros('vrai', 'En vrai', 1), {
        prendre: function (b) { t = b.dataset.t; etatJeu.oter = false; barre(); }, peindre: function (b) { c = b.dataset.c; barre(); }, pivoter: function () { r = (r + 1) % 4; montrerOmbre(); dit('La prochaine pièce sera tournée d’un quart de tour.', 'cherche'); }, annuler: function () { l = histoire.pop(); bouge = Math.max(0, bouge - 1); refaire(true); barre(); },
        oter: function () { etatJeu.oter = !etatJeu.oter; barre(); if (etatJeu.oter) dit('Touche la brique à enlever.', 'cherche'); }, defi: function () { defi = (defi + 1) % 3; gagne = false; bouge = 0; barre(); dit(DEFIS[defi].t[niv], 'cherche'); }, vrai: function () { enVrai('cree', 'Ma construction', 'Construis-la sur la table, puis montre-la à quelqu’un : saura-t-il dire ce que c’est ?'); }
      });
    }
    function centrer(q) { var s = K.taille({ t: t, r: r }); return { t: t, x: q.fx === undefined ? q.x : Math.round(q.fx - s[0] / 2), z: q.fz === undefined ? q.z : Math.round(q.fz - s[1] / 2), y: 0, r: K.T[t].pente ? r : r % 2, c: c }; }
    function descendre(p) { p.y = l.reduce(function (y, q) { return K.dessus(p, q) ? Math.max(y, K.haut(q)) : y; }, 0); return p; }
    function poserIci(q) {
      if (vue.bougeEncore() && !CALME) vue.finir(); if (etatJeu.oter) return enlever(q.i); if (!t || !reste(t)) { dit('Tu n’as plus cette pièce. Prends-en une autre.', 'oups'); return; } var p = descendre(centrer(q)); if (Math.abs(p.x) > 12 || Math.abs(p.z) > 12) return dit('C’est trop loin du milieu.', 'oups'); if (K.haut(p) > 60) return dit('C’est déjà très, très haut !', 'oups');
      var x = K.refus(l, p); if (x) { S.bruit('non'); return dit(x === 'seul' ? 'Un seul plot ne suffit pas à la tenir : elle dépasse trop.' : 'Ici, aucun plot ne la tient. Essaie un peu à côté.', 'oups'); }
      var f = l.concat([p]), g = K.morceaux(f).filter(function (m) { return K.aplomb(f, m) < 0; }); if (g.length) { vue.ajouter(p, function () { S.bruit('non'); vue.chute(g, null, function () { apres(900, function () { vue.poser(l, boite()); }); }); }); return dit('Patatras ! Trop de poids dans le vide. Mets d’abord un contrepoids de l’autre côté.', 'oups'); }
      histoire.push(l.slice()); if (histoire.length > 60) histoire.shift(); l = f; bouge++; vue.ombrePiece(null); vue.ajouter(p, function () { S.bruit('pose'); }); refaire(); barre(); juger();
    }
    function enlever(i) { if (i === undefined || i < 0) return; var f = l.filter(function (_, j) { return j !== i; }), g = K.tombe(l, i); if (g.length || !f.every(function (p, j) { return !p.y || K.refus(f.slice(0, j), p) !== 'plot'; })) { S.bruit('non'); return dit('Non ! D’autres briques comptent sur elle. Enlève d’abord celles du dessus.', 'oups'); } histoire.push(l.slice()); l = f; bouge++; refaire(true); barre(); juger(); }
    function juger() { if (!gagne && l.length && DEFIS[defi].ok(l, niv, bouge)) { gagne = true; resultat(true); fait('cree'); S.bruit('juste'); barre(); dit('Défi réussi ! Et si tu le construisais en vrai ?', 'joie'); } else if (niv > 0 && l.length > 1) { var n = K.morceaux(l).length; if (n > 1) $('#bulle').textContent = insec('Pour l’instant, ' + n + ' morceaux séparés. Une brique posée à cheval les relierait.'); } }
    function montrerOmbre() { if (!curseur) return; var p = descendre({ t: t, x: curseur[0], z: curseur[1], y: 0, r: K.T[t].pente ? r : r % 2, c: c }); vue.ombrePiece(p, !K.refus(l, p)); }
    function clavier(k) { if (etatJeu.oter) return false; var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[k]; if (d) { curseur = curseur ? [Math.max(-9, Math.min(9, curseur[0] + d[0])), Math.max(-9, Math.min(9, curseur[1] + d[1]))] : [0, 0]; montrerOmbre(); return true; } if (k === 'Enter' && curseur) { poserIci({ i: -1, x: curseur[0], z: curseur[1] }); return true; } return false; }
  }

  /* ---------- pour de vrai, et pour les parents ---------- */
  var retourA = null; function feuille(html, dire) { retourA = document.activeElement; $('#page').innerHTML = html; $('#feuille').hidden = false; $('#page').scrollTop = 0; qsa('[data-ferme]').forEach(function (b) { b.onclick = fermer; }); var b = $('#page [data-focus]'); if (b) b.focus({ preventScroll: true }); if (dire) S.dire(dire); }
  function fermer() { if ($('#feuille').hidden) return; $('#feuille').hidden = true; S.tais(); if (retourA && retourA.isConnected) retourA.focus({ preventScroll: true }); }
  $('#feuille').addEventListener('click', function (e) { if (e.target === e.currentTarget) fermer(); }); document.addEventListener('keydown', function (e) { if (e.key === 'Escape') fermer(); });
  function enVrai(k, nom, quoi) {
    var peut = false; try { peut = !!(J && J.possible && J.actif() && window.Missions); } catch (e) { /* sans joueur */ }
    feuille('<h2>Pour de vrai</h2><p>' + insec(quoi) + '</p><p class="doux">' + insec('À l’écran, le jeu calcule. Sur la table, tu verras s’il a raison ! Ensuite, range les petites pièces loin des tout-petits.') + '</p><div class="rang2"><button type="button" class="gros" id="jaifait" data-focus>' + insec('Je l’ai fait !') + '</button><a class="gros clair" href="../jeu-sorties/">Garder une photo</a><button type="button" class="gros clair" data-ferme>Plus tard</button></div>', quoi);
    $('#jaifait').onclick = function () { vrai[k] = 1; journal(); var ok = false; try { ok = peut && window.Missions.essayer(J.actif().id, 'labo/briques/' + k, nom, quoi, 0); } catch (e) { /* sans joueur */ } S.bruit('juste'); var t = 'Bravo ! Montre-le à quelqu’un, et explique ce qui le fait tenir.' + (ok ? ' Quand un parent dira oui, tu gagneras des points.' : ''); feuille('<h2>Construit pour de vrai !</h2><p>' + insec(t) + '</p><div class="rang2"><button type="button" class="gros" data-ferme data-focus>Continuer</button></div>', t); };
  }
  function parents() { feuille('<h2>Pour les parents</h2><p>' + insec('Les petites pièces s’avalent. Jamais avant 3 ans, ni à portée d’un tout-petit : on trie sur un plateau, et on compte les pièces en rangeant.') + '</p><p>' + insec('Petites ou grosses briques : les modèles sont les mêmes, tant que les pièces ont ces formes. Les grosses vont mieux aux petites mains. Pas besoin de tout compter, une poignée suffit.') + '</p><p>' + insec('Le jeu vérifie par calcul que chaque modèle s’emboîte et tient. Il pèse les briques à peu près : si la vraie table n’est pas d’accord, c’est elle qui a raison, et c’est une belle question à chercher ensemble.') + '</p><div class="rang2"><button type="button" class="gros" data-ferme data-focus>' + insec('D’accord') + '</button></div>'); }

  window.Briquetier = { essai: essai, accueil: accueil, sac: monSac, modele: modele, question: question, creer: creer, etat: function () { return etatJeu; }, ecran: function () { return ecran; }, vue: function () { return vue; }, memo: memo, remplir: function (s) { sac = s; journal(); }, niv: function () { return niv; } };
  var voulu = (/[?&]essai=([a-z]+)/.exec(location.search) || [])[1]; if (voulu && ESSAIS.some(function (e) { return e.i === voulu; })) essai(voulu); else accueil();
})();
