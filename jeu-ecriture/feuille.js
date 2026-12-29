// Mon cahier de belle écriture — « Sur une vraie feuille » : on choisit un mot, on l'écrit avec un vrai crayon, une plume ou un pinceau, on prend la feuille en photo.
// La feuille est redressée et blanchie (jeu-dessin/papier.js), puis posée à côté du modèle : c'est l'enfant qui se relit. Le jeu ne note pas l'écriture, il ne dit que ce
// qu'il peut mesurer : une feuille vide, une photo floue, une ligne qui monte ou qui descend. Les photos restent sur l'appareil ; un parent les retrouve dans sa page.
(function () {
  'use strict';
  var P = window.Papier, F = window.Feuilles, B = window.Belle, W = window.Ecriture, JR = window.Joueurs, $ = function (i) { return document.getElementById(i); }, CLE = 'cahier-ecriture-feuilles', MAXI = 80, PAR_JOUR = 3, GAIN = 4;
  var qui = JR && JR.possible && JR.actif(), moi = qui ? qui.id : 'seul', J = null; try { J = JR && JR.possible ? JR.lire(CLE) : JSON.parse(localStorage.getItem(CLE)); } catch (e) { J = null; } if (!J || typeof J !== 'object' || Array.isArray(J)) J = {}; if (!Array.isArray(J.vus)) J.vus = []; J.vus = J.vus.filter(function (v) { return v && typeof v.e === 'string' && v.m; }); if (!J.faits || typeof J.faits !== 'object' || Array.isArray(J.faits)) J.faits = {};
  var E = { x: null, src: null, q: null, r: null }, dit = [], tab = J.tab && (J.tab === 'art' || B.FEUILLES[J.tab]) ? J.tab : 'fr', cadreur = P.Cadreur(E);
  function noter() { try { if (JR && JR.possible) JR.ecrire(CLE, J); else localStorage.setItem(CLE, JSON.stringify(J)); } catch (e) { /* mémoire pleine */ } }
  function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function ech(t) { return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); }
  function parle(l) { dit = typeof l === 'string' ? [[l, 'fr']] : l; if (J.muet) W.tais(); else W.dis(dit); }
  function chacun(l, f) { Array.prototype.forEach.call(l, f); }
  var ECRANS = ['mots', 'papier', 'cadrage', 'bilan', 'galerie']; function ecran(n) { ECRANS.forEach(function (k) { $(k).hidden = k !== n; }); document.body.dataset.ecran = n; window.scrollTo(0, 0); }

  /* ---------- quoi écrire ---------- */
  var OUTILS = [['crayon', 'Crayon'], ['stylo', 'Stylo'], ['feutre', 'Feutre'], ['plume', 'Plume'], ['pinceau', 'Pinceau']];
  var RELU = {
    lettres: [['ligne', 'Mes lettres sont posées sur la ligne.', 'Trace une ligne à la règle, tout doucement, puis pose tes lettres dessus.'], ['lisible', 'Chaque lettre se lit bien.', 'Choisis une lettre difficile. Écris-la trois fois, puis récris le mot.'], ['place', 'Mes lettres ne se cognent pas.', 'Laisse un peu plus de place entre tes lettres.']],
    traits: [['traits', 'Tous les traits y sont.', 'Compte les traits du modèle, puis compte les tiens.'], ['milieu', 'Il est au milieu de sa case.', 'Dessine une case avec une croix légère : elle montre le milieu.'], ['place', 'Il remplit bien sa case.', 'Écris-le plus grand : il touche presque les bords de sa case.']],
    plume: [['pleins', 'J’ai des traits gros et des traits fins.', 'Garde ta plume toujours penchée pareil : c’est elle qui change le trait.'], ['ligne', 'Mes lettres sont posées sur la ligne.', 'Trace une ligne à la règle, tout doucement, puis pose tes lettres dessus.'], ['lisible', 'Chaque lettre se lit bien.', 'Choisis une lettre difficile. Écris-la trois fois, puis récris le mot.']]
  };
  function styleDe(l) { return l === 'de' || l === 'en' ? 'script' : 'lie'; }
  function choses() {      // { m, l, sens, style, g } : le mot, sa langue, son sens, sa forme, l'outil qui va avec
    if (tab === 'art') return [].concat.apply([], B.PLUMES.map(function (p) { return p.mots.map(function (m) { return { m: m, l: p.langue || 'fr', sens: B.SENS[m] || p.nom, style: p.style, g: p.id, geste: p.geste[0] }; }); }));
    return [].concat.apply([], B.FEUILLES[tab].map(function (f) { return f.mots.map(function (x) { return { m: x[0], l: tab, sens: tab === 'fr' ? '' : x[1], style: styleDe(tab), g: '' }; }); }));
  }
  function modele(x) { return x.l === 'zh' ? '<span class="croix4" lang="zh">' + x.m.split('').map(function (c) { return '<b class="han">' + c + '</b>'; }).join('') + '</span>' : W.modele(x.m, x.style || styleDe(x.l)); }
  function cleDe(x) { return x.l + (x.g ? '-' + x.g : '') + ':' + x.m; }
  function relus(x) { return RELU[x.l === 'zh' ? 'traits' : x.g ? 'plume' : 'lettres']; }
  function mots() {
    ecran('mots'); E.x = null; $('choix').innerHTML = B.LANGUES.concat([['art', 'Calligraphie']]).map(function (l) { return '<button type="button" data-l="' + l[0] + '"' + (l[0] === 'art' ? '' : ' lang="' + l[0] + '"') + ' aria-pressed="' + (l[0] === tab) + '">' + l[1] + '</button>'; }).join('');
    var L = choses(); $('listeMots').innerHTML = L.map(function (x, i) { return '<button type="button" class="carte' + (J.faits[cleDe(x)] ? ' faite' : '') + '" data-i="' + i + '" aria-label="Écrire : ' + ech(x.m) + (x.sens ? ', ' + ech(x.sens) : '') + '"><span class="ecrit" lang="' + x.l + '">' + (x.l === 'zh' ? '<b class="han">' + x.m + '</b>' : modele(x)) + '</span>' + (x.sens ? '<small>' + ech(typo(x.sens)) + '</small>' : '') + '</button>'; }).join('');
    chacun($('choix').children, function (b) { b.onclick = function () { tab = J.tab = b.dataset.l; noter(); mots(); }; }); chacun($('listeMots').children, function (b) { b.onclick = function () { papier(L[+b.dataset.i]); }; });
    parle('Prends une vraie feuille. Que vas-tu écrire ?');
  }
  function papier(x) {
    E.x = x; ecran('papier'); $('pTitre').textContent = typo(x.sens && x.l !== 'fr' ? x.sens.split(' · ')[0] : '« ' + x.m + ' »'); $('modele').innerHTML = modele(x); $('alerte').textContent = '';
    var I = x.l === 'zh' ? ['Dessine une case, avec une croix légère.', x.geste || 'Commence en haut, à gauche.', 'Écris-le trois fois. Garde le plus beau.'] : [x.g ? 'Écris en très grand.' : 'Trace une ligne légère, à la règle.', x.geste || 'Regarde le modèle, lettre par lettre.', 'Écris-le trois fois, puis une dernière fois au propre.'];
    $('idees').innerHTML = I.map(function (t) { return '<li>' + typo(t) + '</li>'; }).join(''); E.o = x.g === 'pinceau' ? 'pinceau' : x.g ? 'plume' : J.outil || 'crayon';
    $('outils').innerHTML = OUTILS.map(function (o) { return '<button type="button" data-o="' + o[0] + '" aria-pressed="' + (o[0] === E.o) + '">' + o[1] + '</button>'; }).join(''); chacun($('outils').children, function (b) { b.onclick = function () { E.o = b.dataset.o; if (!x.g) { J.outil = E.o; noter(); } chacun($('outils').children, function (c) { c.setAttribute('aria-pressed', String(c === b)); }); }; });
    parle([[x.m, x.l]].concat([[I.join(' ') + ' Quand tu as fini, prends ta feuille en photo.', 'fr']]));
  }

  /* ---------- la photo ---------- */
  function alerte(t) { $('alerte').textContent = typo(t); parle(t); }
  function recoit() { var f = this.files && this.files[0]; this.value = ''; if (!f) return; $('alerte').textContent = 'Je regarde ta photo…'; P.ouvre(f, 1900, function (c) { E.src = c; ecran('cadrage'); $('alerte').textContent = ''; cadreur(); parle('Mets les quatre ronds sur les coins de ta feuille.'); }, function () { alerte('Je n’arrive pas à ouvrir cette image. Reprends la photo.'); }); }
  function regarde() {
    var b = $('cadreOk'); b.disabled = true; b.textContent = 'Je regarde…'; setTimeout(function () {
      b.disabled = false; b.textContent = 'C’est bien cadré'; var brut = P.feuille(E, 1500), net = P.blanchit(brut), c = F.cadreEncre(net), p = P.petit(P.toile(brut), 700);
      if (!c) { papier(E.x); alerte('Je ne vois presque pas de trait. Mets ta feuille près d’une fenêtre, ou appuie un peu plus.'); return; }
      if (P.flou(p.d, p.w, p.h) < 26) { papier(E.x); alerte('La photo est un peu floue. Tiens la tablette à deux mains, et reprends-la.'); return; }
      range(brut, net, c);
    }, 60);
  }
  function decoupe(net, c) {      // l'écriture seule, avec un peu de blanc autour
    var m = Math.round(Math.max(c.x1 - c.x0, c.y1 - c.y0) * 0.07) + 8, x = Math.max(0, c.x0 - m), y = Math.max(0, c.y0 - m), w = Math.min(net.w, c.x1 + m) - x, h = Math.min(net.h, c.y1 + m) - y, t = document.createElement('canvas'); t.width = w; t.height = h; t.getContext('2d').drawImage(P.toile(net), -x, -y); return t;
  }
  function range(brut, net, c) {
    var t = decoupe(net, c), x = E.x, k = cleDe(x), jour = new Date().toDateString(), d = t.getContext('2d').getImageData(0, 0, t.width, t.height), e = P.empreinte({ d: d.data, w: t.width, h: t.height });
    var connue = J.vus.some(function (v) { return P.ecart(v.e, e) <= 5; }), redite = J.vus.some(function (v) { return v.j === jour && v.m === k && v.g; }), payes = J.vus.filter(function (v) { return v.j === jour && v.g; }).length, gagne = !connue && !redite && payes < PAR_JOUR ? GAIN : 0;
    J.vus.push({ e: e, m: k, j: jour, g: gagne }); J.vus = J.vus.slice(-200); J.faits[k] = 1; noter();
    if (gagne && qui && JR.mouvement) { var y = JR.mouvement(moi, gagne, 'jeu', 'Écrit sur une vraie feuille : ' + x.m, { j: 'jeu-ecriture' }); if (y && JR.annoncer) JR.annoncer(JR.actif(), y.p, y.habit || 0); } else if (!qui) gagne = 0;
    var n = x.l === 'zh' ? null : F.pente(net), f = { id: Date.now(), qui: moi, m: x.m, l: x.l, g: x.g, style: x.style, sens: x.sens, o: E.o, d: Date.now(), net: t.toDataURL('image/jpeg', 0.88), brut: P.toile(brut).toDataURL('image/jpeg', 0.84), pente: n === null ? null : Math.round(n * 1000) / 1000, soi: {} };
    montre(f, gagne, connue ? 'Je connais déjà cette feuille.' : '');
    F.ecrits(moi).then(function (l) { if (l.length >= MAXI) throw new Error('pleine'); return F.range(f); }).then(null, function (z) { f.perdue = 1; $('garde').textContent = typo(z && z.message === 'pleine' ? 'Il n’y a plus de place. Enlève une feuille, puis reprends la photo.' : 'Cet appareil n’a pas pu garder la photo. Montre ta feuille à quelqu’un.'); });
  }
  function surLaLigne(p) { return p === null || p === undefined ? '' : Math.abs(p) < 0.035 ? 'Ta ligne est bien droite.' : p > 0.07 ? 'Ta ligne monte vers la droite. Trace une ligne à la règle, puis pose tes lettres dessus.' : p < -0.07 ? 'Ta ligne descend vers la droite. Trace une ligne à la règle, puis pose tes lettres dessus.' : ''; }

  /* ---------- se relire ---------- */
  function montre(f, gagne, note) {
    var x = E.x = { m: f.m, l: f.l, g: f.g, sens: f.sens, style: f.style, geste: (B.PLUMES.filter(function (p) { return p.id === f.g; })[0] || { geste: [''] }).geste[0] }, R = relus(x), paire = document.querySelector('.paire'), droite = surLaLigne(f.pente); E.r = f; ecran('bilan');
    $('bTitre').textContent = typo('« ' + f.m + ' »'); $('gagne').textContent = gagne ? '+ ' + gagne : ''; $('gagne').hidden = !gagne; $('bModele').innerHTML = modele(x); $('bFeuille').innerHTML = '<img src="' + f.net + '" alt="Ce que tu as écrit">'; paire.classList.remove('photo');
    $('bien').textContent = typo(droite); $('mot').textContent = f.mot ? typo('Un mot pour toi : ' + f.mot) : ''; $('garde').textContent = typo(note || ''); $('conseil').textContent = '';
    $('relu').innerHTML = R.map(function (r) { return '<button type="button" data-r="' + r[0] + '" aria-pressed="' + !!(f.soi && f.soi[r[0]]) + '">' + typo(r[1]) + '</button>'; }).join('');
    function conseil() { var v = R.filter(function (r) { return !f.soi[r[0]]; })[0]; return v ? 'Pour la prochaine fois : ' + v[2].charAt(0).toLowerCase() + v[2].slice(1) : 'Bravo ! Montre ta feuille à quelqu’un.'; }
    chacun($('relu').children, function (b) { b.onclick = function () { f.soi = f.soi || {}; var o = b.dataset.r; if (f.soi[o]) delete f.soi[o]; else f.soi[o] = 1; b.setAttribute('aria-pressed', String(!!f.soi[o])); var t = conseil(); $('conseil').textContent = typo(t); parle(t); if (!f.perdue) F.range(f).catch(function () { /* la photo reste, sans la relecture */ }); }; });
    $('voir').textContent = 'Voir toute la photo'; $('voir').onclick = function () { var p = !paire.classList.contains('photo'); paire.classList.toggle('photo', p); $('bFeuille').firstChild.src = p ? f.brut : f.net; this.textContent = p ? 'Revoir le modèle à côté' : 'Voir toute la photo'; };
    var o = $('ote'); o.textContent = 'Enlever'; o.classList.remove('sur'); o.onclick = function () { if (!o.classList.contains('sur')) { o.classList.add('sur'); o.textContent = 'Enlever pour toujours ?'; return; } F.ote('ecrit', f.id).then(galerie, galerie); };
    parle((droite ? droite + ' ' : '') + (gagne ? 'Tu gagnes ' + gagne + ' points. ' : '') + (f.mot ? 'Un mot pour toi : ' + f.mot + ' ' : '') + 'Regarde le modèle, puis ta feuille. Qu’est-ce que tu as réussi ?');
  }
  function galerie() {
    ecran('galerie'); $('mur').innerHTML = ''; parle('Voici tes feuilles.');
    F.ecrits(moi).then(function (l) { $('vide').hidden = l.length > 0; $('mur').innerHTML = l.map(function (f) { return '<button type="button" class="tableau"><img alt="" src="' + f.net + '"><b></b></button>'; }).join(''); chacun($('mur').children, function (b, i) { b.lastChild.textContent = (l[i].mot ? '✉ ' : '') + l[i].m; b.onclick = function () { montre(l[i], 0, new Date(l[i].d).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' })); }; }); }, function () { $('vide').hidden = false; $('vide').textContent = typo('Cet appareil ne peut pas garder de photos.'); });
  }

  $('prendre').onchange = recoit; $('choisir').onchange = recoit; $('cadreOk').onclick = regarde; $('reprendre').onclick = function () { papier(E.x); }; $('versMur').onclick = galerie; $('autre').onclick = mots; $('ecrire').onclick = mots; $('encore').onclick = function () { papier(E.x); };
  $('retour').onclick = function (e) { if ($('mots').hidden) { e.preventDefault(); mots(); } };
  function son() { $('son').setAttribute('aria-pressed', String(!!J.muet)); $('son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } $('son').onclick = function () { J.muet = !J.muet; noter(); son(); if (J.muet) W.tais(); }; son(); $('dis').onclick = function () { if (J.muet) $('son').click(); W.dis(dit); }; window.addEventListener('pagehide', W.tais);
  window.FeuilleVraie = { choses: choses, surLaLigne: surLaLigne };
  W.charge('fr').then(mots, function () { $('listeMots').innerHTML = '<p class="sous">Le cahier n’a pas pu s’ouvrir. Recharge la page.</p>'; });
})();
