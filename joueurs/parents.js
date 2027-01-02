/* L'espace des parents : ajouter ou enlever des points, tenir les comptes, sauvegarder. Le code arrête un enfant curieux, pas un adulte décidé. */
(function () {
  'use strict';
  var J = window.Joueurs, M = window.Missions, $ = function (i) { return document.getElementById(i); }, choisi = '', mois = '', combien = 40, sur = null;
  function message(t) { $('message').textContent = t; $('message').hidden = !t; if (t) $('message').scrollIntoView({ block: 'nearest' }); }
  function creer(t, texte, classe) { var e = document.createElement(t); if (texte !== undefined) e.textContent = texte; if (classe) e.className = classe; return e; }
  function bouton(texte, f) { var b = creer('button', texte); b.type = 'button'; b.onclick = f; return b; }
  function pts(n) { return n + (Math.abs(n) > 1 ? ' points' : ' point'); }
  if (!J || !J.possible) { message('Ce navigateur refuse de garder les parties : il n’y a pas de points ici.'); return; }

  /* ---------- la porte ---------- */
  // Seule l'empreinte du code est ici, car ce fichier est public. Pour changer de code : node joueurs/outils/code.js, puis recopier la ligne.
  var EMPREINTE = 'bbfa1411caefffff46eb53a85ee64402e3ddf04f2f6cc30d35c7c72472274452';
  function empreinte(c) {      // rend une promesse
    var o = new TextEncoder(), s = window.crypto && window.crypto.subtle; if (!s) return Promise.reject(new Error('sans crypto'));
    return s.importKey('raw', o.encode(c), 'PBKDF2', false, ['deriveBits']).then(function (k) { return s.deriveBits({ name: 'PBKDF2', hash: 'SHA-256', salt: o.encode('jeux:espace-des-parents'), iterations: 300000 }, k, 256); })
      .then(function (b) { return [].map.call(new Uint8Array(b), function (x) { return ('0' + x.toString(16)).slice(-2); }).join(''); });
  }
  function porte() { $('porte').hidden = false; $('espace').hidden = true; $('code').value = ''; $('code').focus(); }
  function entrer() { $('porte').hidden = true; $('espace').hidden = false; message(''); var a = J.actif() || J.liste()[0]; if (!J.un(choisi)) choisi = a ? a.id : ''; montrer(); }
  $('porte').onsubmit = function (e) {
    e.preventDefault(); var c = $('code').value.trim().toLowerCase(); $('code').value = ''; $('entrer').disabled = true;      // les téléphones mettent souvent une majuscule au début
    empreinte(c).then(function (h) { $('entrer').disabled = false; if (h === EMPREINTE) { donneA = Date.now(); entrer(); } else { message('Ce n’est pas le bon code.'); $('code').focus(); } }, function () { $('entrer').disabled = false; message('Ce navigateur ne sait pas vérifier le code. Il faut ouvrir la page en https.'); });
  };

  // Giving points asks for the code itself: a page left open on the table must not be enough. Typed less than two minutes ago, on this page and in sight, it still holds.
  var donneA = 0, DUREE = 120000;
  document.addEventListener('visibilitychange', function () { if (document.hidden) donneA = 0; });
  function avecCode(quoi, f) {
    if (Date.now() - donneA < DUREE) { f(); return; }
    var d = creer('dialog', undefined, 'carte'), g = creer('form'), i = creer('input'), t = creer('p', '', 'note'), l = creer('label', 'Votre code, pour donner des points'), r = creer('div', undefined, 'rang'), ok = creer('button', 'Donner les points', 'fort'), non = bouton('Annuler', function () { d.close(); });
    d.id = 'redemande'; d.setAttribute('aria-labelledby', 'redemandeTitre'); i.id = 'code2'; i.style.marginTop = '8px'; l.htmlFor = 'code2'; i.type = 'password'; i.autocomplete = 'off'; i.maxLength = 40; i.spellcheck = false; i.setAttribute('autocapitalize', 'none'); ok.type = 'submit'; t.setAttribute('role', 'alert');
    var h = creer('h2', quoi); h.id = 'redemandeTitre'; r.appendChild(ok); r.appendChild(non); [h, l, i, t, r].forEach(function (e) { g.appendChild(e); }); d.appendChild(g); document.body.appendChild(d); d.onclose = function () { d.remove(); };
    g.onsubmit = function (e) {
      e.preventDefault(); var c = i.value.trim().toLowerCase(); i.value = ''; ok.disabled = true;
      empreinte(c).then(function (x) { ok.disabled = false; if (x === EMPREINTE) { donneA = Date.now(); d.close(); f(); } else { t.textContent = 'Ce n’est pas le bon code.'; i.focus(); } }, function () { ok.disabled = false; t.textContent = 'Ce navigateur ne sait pas vérifier le code. Il faut ouvrir la page en https.'; });
    };
    d.showModal(); i.focus();
  }

  /* ---------- les points ---------- */
  var MOTIFS = ['Coup de main à la maison', 'Bien lu, bien écrit', 'Temps d’écran', 'Petit cadeau', 'Règle non respectée'];
  MOTIFS.forEach(function (m) { $('motifs').appendChild(creer('option')).value = m; $('exemples').appendChild(bouton(m, function () { $('motif').value = m; manque(false); })); });
  [5, 10, 20, 50].forEach(function (n) { $('rapides').appendChild(bouton(String(n), function () { $('nombre').value = n; })); });
  function manque(oui) { $('manque').hidden = !oui; $('motif').setAttribute('aria-invalid', String(oui)); if (oui) { message(''); $('motif').focus(); } }
  $('motif').addEventListener('input', function () { manque(false); });
  function operer(signe, achat) {
    manque(false);
    var n = Math.floor(+$('nombre').value), j = J.un(choisi), m = $('motif').value.trim(), avant = J.compte(choisi).solde;
    if (!(n >= 1 && n <= 1000)) { message('Choisissez un nombre de points entre 1 et 1000.'); return; }
    if (signe < 0 && !m) { manque(true); return; }      // Kezhan, 24/12/2026 : une pénalité se commente ; l'enfant lit ce commentaire dans ses comptes
    if (signe < 0 && !avant) { message(j.nom + ' n’a plus de points : il n’y a rien à enlever.'); return; }
    if (achat && avant < n) { message(j.nom + ' a ' + pts(avant) + ' : il en manque ' + (n - avant) + ' pour cet achat.'); return; }
    var x = J.mouvement(choisi, signe * n, signe > 0 ? 'plus' : 'moins', (achat ? 'Achat : ' : '') + (m || 'Ajouté par un parent'), achat ? { u: 'achat' } : null);
    if (!x) { message('L’opération n’a pas pu être enregistrée.'); return; }
    $('motif').value = ''; mois = ''; montrer();
    message(achat ? j.nom + ' a dépensé ' + pts(n) + '. Solde : ' + x.s + '.' : signe > 0 ? pts(n) + ' de plus pour ' + j.nom + '. Solde : ' + x.s + '.' : (-x.p < n ? j.nom + ' n’avait que ' + pts(avant) + ' : tout a été enlevé. ' : pts(n) + ' de moins pour ' + j.nom + '. ') + 'Solde : ' + x.s + '.');
  }
  $('ajouter').onclick = function () { avecCode('Ajouter des points à ' + J.un(choisi).nom, function () { operer(1); }); }; $('enlever').onclick = function () { operer(-1); }; $('acheter').onclick = function () { operer(-1, true); }; $('operation').onsubmit = function (e) { e.preventDefault(); };

  /* ---------- le livre de comptes ---------- */
  function cleMois(t) { var d = new Date(t); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2); }
  function nomMois(k) { var p = k.split('-'); return new Date(+p[0], +p[1] - 1, 1).toLocaleDateString('fr-FR', { month: 'long', year: 'numeric' }); }
  function quand(t) { return new Date(t).toLocaleString('fr-FR', { day: '2-digit', month: '2-digit', year: 'numeric', hour: '2-digit', minute: '2-digit' }); }
  // ce qu'il achète à Curiopolis : le même portrait que dans la ville (jeu-ville/envies.js), avec les questions à poser
  function envies(j) {
    $('envies').hidden = true;
    import('../jeu-ville/envies.js?v=2').then(function (E) {
      var m = J.partieDe(j.id, 'ville-journal') || {}, p = E.portrait(m, m.bourse && m.bourse.n || 0, 2); if (choisi !== j.id || p.manque) return;
      $('eTitre').textContent = 'Achats en ville : ' + j.nom; $('eLignes').textContent = ''; $('eMots').textContent = '';
      p.parts.forEach(function (x) { var l = creer('tr'); l.append(creer('td', E.GENRES[x[0]][0]), creer('td', String(Math.round(x[1] / 100)), 'n'), creer('td', x[2] + ' %', 'n')); $('eLignes').appendChild(l); });
      p.mots.forEach(function (x) { var l = creer('li'), t = E.MOTS[x[0]]; l.append(creer('b', t[1].replace('{n}', x[1].n).replace('{k}', x[1].k ? E.GENRES[x[1].k][0] : '').replace('{j}', x[1].j ? E.GENRES[x[1].j][0] : '')), document.createTextNode(' '), creer('span', t[2])); $('eMots').appendChild(l); });
      $('envies').hidden = false;
    }).catch(function () { /* pas de ville : pas de portrait */ });
  }
  function montrer() {
    var z = $('liste'); z.textContent = '';
    J.liste().forEach(function (j) { var b = bouton('', function () { choisi = j.id; mois = ''; combien = 40; message(''); montrer(); }); b.innerHTML = J.dessin(j, 'tete'); b.appendChild(creer('span', j.nom)); b.appendChild(creer('small', pts(J.compte(j.id).solde))); var nb = M.attente(j.id).length + M.sansPrix(j.id).length; if (nb) b.appendChild(creer('small', nb + ' à vérifier', 'alerte')); b.setAttribute('aria-pressed', String(j.id === choisi)); z.appendChild(b); });
    if (!z.children.length) { var v = creer('a', 'Créer un joueur', 'bouton fort'); v.href = './'; z.appendChild(v); }
    var j = J.un(choisi); $('livre').hidden = !j; if (!j) return; sur = null;
    envies(j);
    var c = J.compte(choisi), t = $('totaux'); $('opTitre').textContent = 'Ajouter ou enlever des points à ' + j.nom; $('cTitre').textContent = 'Les comptes de ' + j.nom; $('supprimer').textContent = 'Supprimer ' + j.nom;
    var achats = c.lignes.reduce(function (s, x) { return x.u === 'achat' && !x.annulee ? s - x.p : s; }, 0), cautions = c.lignes.reduce(function (s, x) { return x.u === 'caution' && !x.annulee ? s - x.p : s; }, 0); niveaux(j); missions(j);
    t.textContent = ''; [['Gagnés en jouant', c.jeu], ['Ajoutés par un parent', c.plus], ['Perdus sur des erreurs', c.faute], ['Dépensés en achats', achats], ['Pénalités', c.moins - achats - cautions]].concat(cautions ? [['Prêtés en caution', cautions]] : [], [['Solde', c.solde]]).forEach(function (x) { var d = creer('div', x[0]); d.appendChild(creer('b', String(x[1]))); t.appendChild(d); });
    $('juste').textContent = c.juste ? 'Compte juste : ' + c.jeu + ' + ' + c.plus + ' − ' + c.faute + ' − ' + c.moins + ' = ' + c.solde + '.' : 'Attention : les lignes ne donnent pas le solde attendu. Une partie du compte a été abîmée.'; $('juste').className = c.juste ? 'note' : 'alerte';
    var tous = {}; c.lignes.forEach(function (x) { tous[cleMois(x.t)] = 1; }); var s = $('mois'); s.textContent = ''; s.appendChild(new Option('Tout', '')); Object.keys(tous).sort().reverse().forEach(function (k) { s.appendChild(new Option(nomMois(k), k)); }); s.value = mois;
    var l = c.lignes.filter(function (x) { return !mois || cleMois(x.t) === mois; }).reverse(), b = $('lignes'); b.textContent = '';
    l.slice(0, combien).forEach(function (x) {
      var r = creer('tr', undefined, x.annulee ? 'annulee' : ''), a = creer('td', undefined, 'b');
      r.appendChild(creer('td', quand(x.t))); r.appendChild(creer('td', x.n + '. ' + x.m, 'm')); r.appendChild(creer('td', x.p > 0 ? '+' + x.p : '', 'n gain' + (x.p > 0 ? '' : ' vide'))); r.appendChild(creer('td', x.p < 0 ? '−' + -x.p : '', 'n perte' + (x.p < 0 ? '' : ' vide'))); r.appendChild(creer('td', String(x.s), 'n s'));
      if (x.q !== 'annule' && !x.annulee) { var y = bouton('Annuler', function () { if (J.annuler(choisi, x.n)) { if (x.v) M.corriger(choisi, x.v); montrer(); message('La ligne ' + x.n + ' est annulée : une ligne inverse a été ajoutée.'); } else message('Impossible d’annuler : le solde passerait sous zéro.'); }); y.setAttribute('aria-label', 'Annuler la ligne ' + x.n); a.appendChild(y); } else a.className += ' vide';
      r.appendChild(a); b.appendChild(r);
    });
    if (!mois && (c.report.jeu || c.report.plus || c.report.moins || c.report.faute) && l.length <= combien) { var r = creer('tr'), rp = c.report.moins + c.report.faute, rs = c.report.jeu + c.report.plus - rp; r.appendChild(creer('td', '')); r.appendChild(creer('td', 'Report des lignes plus anciennes', 'm')); r.appendChild(creer('td', '+' + (c.report.jeu + c.report.plus), 'n gain')); r.appendChild(creer('td', '−' + rp, 'n perte')); r.appendChild(creer('td', String(rs), 'n s')); r.appendChild(creer('td', '')); b.appendChild(r); }
    if (!b.children.length) { var vide = creer('tr'), d = creer('td', 'Aucun mouvement pour le moment.', 'm'); d.colSpan = 6; vide.appendChild(d); b.appendChild(vide); }
    $('encore').hidden = l.length <= combien;
    // ce que l'enfant sait en calcul et en français : c'est ce qui décide des points
    officiel(j); AgendaParents.montrer(j.id); Prepares.parent(j, $('pCorps'), message); NosJouets.parent(j);
    savoirs(j, Calcul, 'savoirs', 's', 'calcul', 'Une réponse juste rapporte jusqu’à 5 points quand le calcul est nouveau, puis de moins en moins, et rien quand il est su. Une erreur ne coûte rien quand on apprend, et jusqu’à 3 points (1 avant 6 ans) sur un calcul déjà su.', 'Rien encore : les calculs du Sentier, des dragons et des potions s’inscriront ici.');
    savoirs(j, Francais, 'francais', 'f', 'français', 'La même règle que pour le calcul. Ici, l’enfant choisit parmi plusieurs réponses : il peut tomber juste par hasard. « Sans doute su » veut dire qu’il n’a encore eu qu’une ou deux questions là-dessus.', 'Rien encore : les réponses de La chasse aux mots, de La fabrique des syllabes et du Cirque des mots s’inscriront ici.');
    reperes(j); papiers(j); maitre(j);
  }
  /* ---------- les vraies feuilles, prises en photo (../ecriture/feuilles.js) ---------- */
  var OUTIL = { crayon: 'au crayon', stylo: 'au stylo', feutre: 'au feutre', plume: 'à la plume', pinceau: 'au pinceau' }, RELU = { ligne: 'sur la ligne', lisible: 'lisible', place: 'bonne place', traits: 'tous les traits', milieu: 'bien au milieu', pleins: 'pleins et déliés' }, vues = 12;
  function emporter(blob, nom) { var a = document.createElement('a'), u = URL.createObjectURL(blob); a.href = u; a.download = nom; document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(u); }, 60000); }
  function partageable(l) { try { return !!(navigator.canShare && navigator.share && navigator.canShare({ files: l })); } catch (e) { return false; } }
  function partager(l) { navigator.share({ files: l }).catch(function (e) { if (e && e.name !== 'AbortError') message('Le partage n’a pas marché. Enregistrez plutôt les photos.'); }); }
  function papiers(j, ouvrir) {
    var F = window.Feuilles, z = $('hListe'), t = $('hTout'); if (!ouvrir) vues = 12; $('hTitre').textContent = 'Les vraies feuilles de ' + j.nom; if (!F) return;
    Promise.all([F.ecrits(j.id), F.dessins(j.id)]).then(function (r) {
      if (choisi !== j.id) return; z.textContent = ''; t.textContent = ''; var l = r[0].map(function (f) { return ['ecrit', f]; }).concat(r[1].map(function (f) { return ['dessin', f]; })).sort(function (a, b) { return b[1].d - a[1].d; });
      if (!l.length) { z.appendChild(creer('p', 'Aucune feuille encore : les photos viendront ici.')); return; }
      t.appendChild(bouton('Tout enregistrer (' + l.length + (l.length > 1 ? ' feuilles)' : ' feuille)'), function () { emporter(F.paquet(l.map(function (x) { return x[1]; }), j.nom), 'feuilles-' + j.nom.normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/\W+/g, '-') + '-' + new Date().toISOString().slice(0, 10) + '.zip'); message('Les photos et leur description sont dans un fichier .zip, dans les téléchargements.'); }));
      l.slice(0, vues).forEach(function (x) { z.appendChild(papier1(j, x[0], x[1])); }); if (l.length > vues) z.appendChild(bouton('Voir plus de feuilles', function () { vues += 12; papiers(j, true); }));
    }, function () { z.textContent = ''; z.appendChild(creer('p', 'Ce navigateur ne peut pas garder de photos.')); });
  }
  function papier1(j, sorte, f) {
    var F = window.Feuilles, e = creer('figure'), im = creer('img'), b, r = Object.keys(f.soi || {}).map(function (k) { return RELU[k]; }).filter(Boolean), mot = creer('input'), rang = creer('div', undefined, 'rang'); im.src = f.net; im.alt = f.m ? 'Écrit à la main : ' + f.m : 'Dessin : ' + f.nom; im.loading = 'lazy'; e.appendChild(im);
    e.appendChild(creer('figcaption', (f.m ? '« ' + f.m + ' »' + (OUTIL[f.o] ? ', ' + OUTIL[f.o] : '') : f.nom) + ', le ' + new Date(f.d).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }).replace(/^1 /, '1er ') + '.' + (r.length ? ' ' + j.nom + ' a coché : ' + r.join(', ') + '.' : '')));
    if (sorte === 'ecrit') { mot.value = f.mot || ''; mot.maxLength = 120; mot.placeholder = 'Un mot pour ' + j.nom; mot.setAttribute('aria-label', 'Un mot pour ' + j.nom); mot.onchange = function () { f.mot = mot.value.trim(); F.note(sorte, f).then(function () { message(f.mot ? j.nom + ' lira ce mot sous sa feuille.' : 'Le mot est enlevé.'); }, function () { message('Le mot n’a pas pu être gardé.'); }); }; e.appendChild(mot); }
    b = bouton('Voir la photo', function () { var p = im.src === f.net; im.src = p ? f.brut : f.net; b.textContent = p ? 'Voir la feuille blanchie' : 'Voir la photo'; }); rang.appendChild(b);
    if (!f.bravo) { var v = bouton('Bravo, + 5 points', function () { avecCode('Une belle feuille : +5', function () { v.disabled = true; f.bravo = 1; F.note(sorte, f).then(function () { if (J.mouvement(j.id, 5, 'plus', 'Une belle feuille : ' + (f.m || f.nom))) { montrer(); message(j.nom + ' gagne 5 points.'); } }, function () { f.bravo = 0; v.disabled = false; message('Les points n’ont pas pu être donnés.'); }); }); }); rang.appendChild(v); }
    rang.appendChild(bouton('Enregistrer', function () { var g = F.image(f, im.src === f.net ? 'net' : 'brut'); emporter(g, g.name); })); if (partageable([F.image(f)])) rang.appendChild(bouton('Partager', function () { partager([F.image(f, im.src === f.net ? 'net' : 'brut')]); }));
    var o = bouton('Enlever', function () { if (!o.dataset.sur) { o.dataset.sur = 1; o.textContent = 'Enlever pour toujours ?'; return; } F.ote(sorte, f.id).then(function () { papiers(j, true); }); }); rang.appendChild(o); e.appendChild(rang); return e;
  }
  // ce que le maître d'écriture a montré à l'enfant (../ecriture/ecriture.js) : le revoir, et dire quand il s'est trompé
  function maitre(j) {
    var K = 'cahier-ecriture-avis', a = J.partieDe(j.id, K) || {}, z = $('wListe'), T = a.tus && typeof a.tus === 'object' && !Array.isArray(a.tus) ? a.tus : {}, vus = (Array.isArray(a.vus) ? a.vus : []).filter(function (x) { return x && Array.isArray(x.tr) && x.tr.length && x.tr.every(function (t) { return Array.isArray(t) && t.length > 1 && t.every(isFinite); }) && x.t; });
    $('wTitre').textContent = 'Les conseils d’écriture de ' + j.nom; z.textContent = ''; if (!vus.length) { z.appendChild(creer('p', 'Rien encore : les conseils donnés sur ses mots écrits à la main viendront ici.')); return; }
    vus.slice().reverse().forEach(function (x) {
      var cle = x.c + '|' + (x.ch || ''), tu = !!T[cle], f = creer('figure', undefined, tu ? 'tu' : ''), d = creer('div', undefined, 'trace'), b, l = String(x.d || '').split('-'); try { d.innerHTML = window.Correction.vignette(x, 'Le mot ' + x.m + ', le modèle en vert, l’endroit montré en orange'); } catch (e) { return; } f.appendChild(d);
      f.appendChild(creer('figcaption', '« ' + x.m + ' »' + (l.length === 3 ? ', le ' + (+l[2] === 1 ? '1er' : +l[2]) + '/' + l[1] : '') + '. ' + x.t)); b = bouton(tu ? 'Il avait raison, en fait' : 'Le maître s’est trompé', function () { var n = J.partieDe(j.id, K) || {}, t = Object.assign({}, n.tus && !Array.isArray(n.tus) ? n.tus : {}), ac = J.actif(); if (tu) delete t[cle]; else t[cle] = 1; n.tus = t; J.ecrire(ac && ac.id === j.id ? K : 'joueurs-sac-' + j.id + ':' + K, n); maitre(j); message(tu ? 'Le maître pourra de nouveau en parler.' : 'Merci. Le maître n’en parlera plus à ' + j.nom + (x.ch ? ' pour la lettre « ' + x.ch + ' ».' : '.')); }); b.setAttribute('aria-pressed', String(tu)); f.appendChild(b); z.appendChild(f);
    });
  }

  /* ---------- les missions de la vraie vie et la boutique (missions.js) ---------- */
  M.FAMILLES.concat([['boutique', 'La boutique (dépenser)']]).forEach(function (f) { $('mFamille').appendChild(new Option(f[1], f[0])); });
  $('mFamille').onchange = function () { missions(J.un(choisi)); };
  function image(d) { var s = creer('span', undefined, 'dessin'); s.innerHTML = M.dessin(d); return s; }
  function ilya(t) { var d = Math.max(0, Date.now() - t), h = Math.round(d / 36e5); return d < 36e5 ? 'il y a moins d’une heure' : h < 24 ? 'il y a ' + h + (h > 1 ? ' heures' : ' heure') : 'le ' + new Date(t).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }); }
  function accordee(m, p) { if (m.f === 'boutique') accorder(m, p); else avecCode(m.n + ' : +' + p, function () { accorder(m, p); }); }
  function accorder(m, p) {
    var j = J.un(choisi), x = M.valider(choisi, m.i, p); montrer();
    message(!x ? (m.f === 'boutique' ? j.nom + ' n’a pas assez de points : ' + pts(J.compte(choisi).solde) + ' pour ' + m.p + '.' : 'L’opération n’a pas pu être enregistrée.') : m.f === 'boutique' ? j.nom + ' a acheté « ' + m.n + ' » pour ' + pts(-x.p) + '. Solde : ' + x.s + '.' : pts(x.p) + ' de plus pour ' + j.nom + ' : ' + m.n + '. Solde : ' + x.s + '.');
  }
  // les vœux de l'enfant : le parent aide à écrire, choisit le symbole, les points et le jour
  function voeux(j) {
    var z = $('sesVoeux'), l = M.voeux(choisi).sort(function (x, y) { return (y.etat === 'prix') - (x.etat === 'prix') || (x.jour < y.jour ? -1 : x.jour > y.jour ? 1 : 0); }); z.textContent = ''; $('vNom').textContent = j.nom; if (!l.length) z.appendChild(creer('p', 'Aucun vœu pour le moment. ' + j.nom + ' peut en faire dans « Mes vœux », ou vous pouvez l’écrire ensemble ici.', 'note'));
    l.forEach(function (m) {
      var r = creer('form', undefined, 'unVoeu' + (m.etat === 'prix' ? ' neuf' : '')), d = m.d, b = creer('div', undefined, 'rang'), o; r.dataset.voeu = m.i;
      r.appendChild(creer('p', m.etat === 'prix' ? 'Nouveau vœu : combien de points faut-il ?' + (m.o === 'anniversaire' ? ' C’est pour son anniversaire : choisissez le jour.' : m.o === 'noel' ? ' C’est pour Noël.' : m.jour ? ' Le jour proposé est noté dessous.' : '') : m.etat === 'attend' ? 'Demandé : répondez plus haut.' : m.manque ? 'Il manque ' + pts(m.manque) + ' sur ' + m.p + (m.jour && m.dodos < 0 ? ', et le jour est passé.' : '.') : 'Objectif atteint' + (m.etat === 'patience' ? ', on attend le jour.' : '.'), 'etat'));
      function champ(nom, type, v) { var x = creer('label', nom), i = creer('input'); i.type = type; i.value = v; x.appendChild(i); r.appendChild(x); return i; }
      if (m.g) {
        var n = champ('Le vœu', 'text', m.n), p = champ('Points', 'number', m.p || (m.g === 'faire' ? 100 : 150)), t = champ('Pour quel jour (facultatif)', 'date', m.jour); n.maxLength = 50; n.className = 'long'; p.min = 1; p.max = 1000; p.inputMode = 'numeric';
        var s = creer('details'), q = creer('summary', 'Son symbole'), g = creer('div', undefined, 'symboles'); q.insertBefore(image(d), q.firstChild); s.appendChild(q); s.appendChild(g); M.SYMBOLES.forEach(function (y, k) { var c = bouton('', function () { d = y; q.replaceChild(image(d), q.firstChild); g.querySelectorAll('button').forEach(function (e) { e.setAttribute('aria-pressed', String(e === c)); }); }); c.appendChild(image(y)); c.setAttribute('aria-label', 'Symbole ' + (k + 1)); c.setAttribute('aria-pressed', String(y === d)); g.appendChild(c); }); r.appendChild(s);
        o = creer('button', 'Enregistrer', 'oui'); b.appendChild(o); b.appendChild(bouton('Pour Noël', function () { t.value = M.noel(); }));
        r.onsubmit = function (e) { e.preventDefault(); var pt = Math.round(+p.value); if (!(pt >= 1 && pt <= 1000)) { message('Écrivez un nombre de points entre 1 et 1000.'); p.focus(); return; } if (!n.value.trim()) { message('Écrivez d’abord le vœu.'); n.focus(); return; } if (M.fixer(choisi, m.i, { p: pt, n: n.value, d: d, jour: t.value })) { montrer(); message('C’est noté. ' + j.nom + ' le verra dans « Mes vœux ».'); } else message('Le vœu n’a pas pu être enregistré.'); };
      } else { r.onsubmit = function (e) { e.preventDefault(); }; r.insertBefore(creer('b', m.n + ' (boutique, ' + pts(m.p) + ')'), r.firstChild); }
      if (m.p && !m.manque && m.etat !== 'attend') { o = bouton('C’est réalisé, −' + m.p, function () { accordee(m, m.p); }); o.className = 'realise'; b.appendChild(o); }
      if (m.g) { o = bouton('Pas possible', function () { if (!confirm('Retirer le vœu « ' + m.n + ' » ? ' + j.nom + ' lira que ce n’est pas possible.')) return; M.impossible(choisi, m.i); montrer(); message('Le vœu est retiré.'); }); o.className = 'non'; b.appendChild(o); }
      r.appendChild(b); z.appendChild(r);
    });
  }
  $('vAjouter').onclick = function () { var i = M.voeu(choisi, 'Mon vœu', 'avoir', 'cadeau'), f; montrer(); if (!i) { message('Il y a déjà ' + M.VOEUX_MAX + ' vœux : retirez-en un d’abord.'); return; } f = $('sesVoeux').querySelector('[data-voeu="' + i + '"] input'); f.focus(); f.select(); };
  function missions(j) {
    voeux(j);
    var a = M.attente(choisi), z = $('aVerifier'), f = $('mFamille').value; $('mTitre').textContent = 'Dans la vraie vie'; $('mNom').textContent = j.nom; z.textContent = '';
    if (!a.length) z.appendChild(creer('p', 'Rien à vérifier pour le moment. ' + j.nom + ' peut demander depuis « Mes points et missions ».', 'note'));
    a.forEach(function (m) {
      var r = creer('div'), q = creer('div', undefined, 'quoi'), achat = m.f === 'boutique', plus = m.p + Math.max(5, Math.round(m.p / 10) * 5); r.dataset.mission = m.i; r.appendChild(image(m.d)); q.appendChild(creer('b', m.n)); q.appendChild(creer('small', (achat ? 'Voudrait l’acheter' : 'Dit l’avoir fait') + ', ' + ilya(m.t))); if (m.f === 'ecole') q.appendChild(creer('small', 'L’essai : ' + m.c + (m.r ? ' ' + j.nom + ['', ' avait deviné juste.', ' avait presque deviné.', ' a eu une surprise. Demandez pourquoi !'][m.r] : ''))); if (m.f === 'raconter') q.appendChild(creer('small', m.c + ['', ' Ils ont ri !', ' Ils ont souri.', ' Personne n’a ri : une belle occasion de réessayer ensemble.'][m.r])); r.appendChild(q);
      var o = bouton(achat ? 'Oui, −' + m.p : 'Oui, +' + m.p, function () { accordee(m, m.p); }); o.className = 'oui'; o.style.background = '#cdeed6'; r.appendChild(o); if (!achat && plus <= 1000) { o = bouton('Très bien fait, +' + plus, function () { accordee(m, plus); }); o.className = 'mieux'; r.appendChild(o); }
      o = bouton(achat ? 'Non' : 'Pas encore', function () { M.refuser(choisi, m.i); montrer(); message(achat ? 'C’est non pour cette fois : aucun point n’est parti.' : 'Pas de points pour l’instant : ' + j.nom + ' pourra redemander.'); }); o.className = 'non'; r.appendChild(o); z.appendChild(r);
    });
    z = $('donner'); z.textContent = ''; M.liste(choisi, f).forEach(function (m) { var b = bouton('', function () { accordee(m, m.p); }); b.dataset.mission = m.i; b.appendChild(image(m.d)); b.appendChild(creer('span', m.n)); b.appendChild(creer('b', (f === 'boutique' ? '−' : '+') + m.p)); z.appendChild(b); });
    z = $('reglages'); z.textContent = ''; M.toutes(choisi).filter(function (m) { return m.f === f && !m.exauce && m.p; }).forEach(function (m) {
      var r = creer('div'), l = creer('label'), c = creer('input'), n = creer('input'); c.type = 'checkbox'; c.checked = m.montree; c.onchange = function () { M.regler(choisi, m.i, { montree: c.checked }); montrer(); }; l.appendChild(c); l.appendChild(creer('span', m.n)); r.appendChild(l);
      n.type = 'number'; n.min = 1; n.max = 1000; n.value = m.p; n.inputMode = 'numeric'; n.setAttribute('aria-label', 'Points : ' + m.n); n.onchange = function () { M.regler(choisi, m.i, { p: n.value }); montrer(); }; r.appendChild(n); if (f !== 'boutique') { var y = creer('select'); y.setAttribute('aria-label', 'Revient : ' + m.n); M.RYTHMES.forEach(function (x) { var o = creer('option', x[1]); o.value = x[0]; y.appendChild(o); }); y.value = m.tous; y.onchange = function () { M.regler(choisi, m.i, { rythme: y.value }); montrer(); }; r.appendChild(y); } if (m.perso) r.appendChild(bouton('Enlever', function () { M.oter(choisi, m.i); montrer(); })); z.appendChild(r);
    });
  }
  $('mAjouter').onclick = function () { var n = $('mNouvelle').value; if (!n.trim()) { $('mNouvelle').focus(); message('Écrivez d’abord le nom.'); return; } if (M.ajouter(choisi, n, $('mFamille').value, $('mPoints').value)) { $('mNouvelle').value = ''; message(''); montrer(); } else message('Cet ajout n’a pas pu être enregistré.'); };

  // où en est l'enfant : son niveau général, et les jeux où il est nettement au-dessus ou au-dessous
  function comme(x) { var a = Math.floor(x + 0.25), d = x + 0.25 - a >= 0.5; return 'à ' + a + ' ans' + (d ? ' et demi' : ''); }
  function nomJeu(d) { return { academia: 'Académia', cartes: 'les cartes', 'ile-aux-mots': 'l’Île aux Mots' }[d] || d.replace(/^jeu-(3d-)?/, '').replace(/-/g, ' '); }
  function niveaux(j) {
    var noms = J.parJeu(j.id), c = J.crans(j.id), f = J.force(j), l = Object.keys(c.g).filter(function (k) { return c.g[k][1] >= 4; }), haut = l.filter(function (k) { return c.g[k][0] > f + 0.5; }), bas = l.filter(function (k) { return c.g[k][0] < f - 0.5; });
    function dire(x) { return x.sort(function (a, b) { return Math.abs(c.g[b][0] - f) - Math.abs(c.g[a][0] - f); }).slice(0, 5).map(function (k) { return (/^jeu-/.test(k) && noms[k] && noms[k].nom.split(' : ')[0] || nomJeu(k)) + ' (' + comme(c.g[k][0]).slice(2) + ')'; }).join(', '); }
    $('nTitre').textContent = 'Le niveau de ' + j.nom;
    $('nTexte').textContent = l.length ? 'En général, comme ' + comme(f) + ' (départ : ' + comme(c.d).slice(2) + ').' + (haut.length ? ' Plus avancé en : ' + dire(haut) + '.' : '') + (bas.length ? ' À travailler : ' + dire(bas) + '.' : '') : 'Départ : comme ' + comme(c.d) + '. Le niveau bougera dès les premiers jeux.';
  }
  function savoirs(j, C, lieu, p, matiere, avec, sans) {
    var sv = $(lieu), vus = C.bilan(j.id).filter(function (x) { return x.vu; }).reverse(); sv.textContent = ''; $(p + 'Titre').textContent = 'Ce que ' + j.nom + ' sait en ' + matiere; $(p + 'Texte').textContent = vus.length ? avec : sans;
    vus.forEach(function (x) { var r = creer('tr'), v = C.gain(x.h), t = creer('td'), g = creer('span', x.m >= 0.8 ? p === 'f' && x.justes + x.erreurs < 3 ? 'Sans doute su' : 'Su' : x.m >= 0.5 ? 'Presque su' : 'En train d’apprendre'); r.appendChild(creer('td', x.nom)); t.appendChild(g); r.appendChild(t); r.appendChild(creer('td', String(x.justes), 'n')); r.appendChild(creer('td', String(x.erreurs), 'n')); r.appendChild(creer('td', v ? '+' + v : '0', 'n')); sv.appendChild(r); });
    sv.parentNode.hidden = !vus.length;
  }

  /* ---------- les repères scolaires (programmes.js) ---------- */
  function liste(l) { var x = l.slice(0, 3).map(petit).join(' ; '); return x + (l.length > 3 ? '…' : '.'); }      // avec sa ponctuation de fin
  function petit(t) { return t.charAt(0).toLowerCase() + t.slice(1); }
  function repere(r) { return r ? r[0] + ' ans, ' + r[1] : 'non vérifié'; }
  function colonnes(tr, x, seul) { (seul ? [seul] : Object.keys(Programmes.PAYS)).forEach(function (p) { var d = creer('td', repere(x[p]), x[p] ? '' : 'rien'); d.setAttribute('data-pays', Programmes.PAYS[p]); if (x[p]) d.title = x[p][3]; tr.appendChild(d); }); }
  // une matière mesurée : la carte de chaque pays, puis le tableau des notions
  function matiere(j, C, id, lieu, table, quoi, rien) {
    var P = window.Programmes, bilan = C.bilan(j.id), r = P.situer(bilan, j.age, id), z = $(lieu), par = {}; bilan.forEach(function (x) { par[x.id] = x; }); z.textContent = '';
    r.pays.forEach(function (v) {
      var d = creer('div', undefined, 'v-' + v.verdict); d.setAttribute('data-pays', v.pays); d.appendChild(creer('h4', v.nom)); d.appendChild(creer('b', P.MOTS[v.verdict].charAt(0).toUpperCase() + P.MOTS[v.verdict].slice(1)));
      d.appendChild(creer('p', v.verdict === 'revoir' ? quoi[0] + ' avant ' + (+j.age + 1) + ' ans ne tiennent pas encore : ' + liste(v.revoir) : v.verdict === 'avance' ? j.nom + ' réussit ' + quoi[1] + ' plus tard : ' + liste(v.avance) : v.verdict === 'repere' ? 'Ses réponses vont avec ce qui est attendu vers ' + j.age + ' ans.' + (v.revoir.length ? ' À reprendre : ' + liste(v.revoir) : v.bientot.length > 1 ? ' Pas encore sus, mais attendus seulement vers ' + (+j.age + 1) + ' ans : ' + liste(v.bientot) : '')
        : v.verdict === 'tot' ? 'Avant 6 ans, les textes trouvés n’attendent encore rien en français.' : r.manque ? 'Il faut au moins ' + P.REPONSES + ' réponses' + quoi[2] + '. Il y en a ' + r.reponses + '.' : rien)); z.appendChild(d);
    });
    var t = $(table); t.textContent = '';
    P.MATIERES.forEach(function (m) { if (m.id === id) m.notions.forEach(function (x) {
      var tr = creer('tr'), v = x.savoirs.map(function (k) { return par[k]; }).filter(function (y) { return y.vu; }), bas = Math.min.apply(null, v.map(function (y) { return y.m; }));
      tr.appendChild(creer('th', x.nom)); colonnes(tr, x, m.seul); var d = creer('td', !v.length ? 'pas encore vu' : bas >= 0.8 ? m.choix && v.some(function (y) { return y.justes + y.erreurs < 3; }) ? 'sans doute su' : 'su' : bas >= 0.5 ? 'presque su' : 'en train d’apprendre'); d.setAttribute('data-pays', 'Ici'); tr.appendChild(d); t.appendChild(tr);
    }); });
  }
  function francais(t) { var s = creer('span'); s.lang = 'fr'; s.textContent = t; return s; }      // un texte officiel reste en français dans toutes les langues
  // le programme officiel, ligne par ligne : ce qui a été réussi dans le cahier, ce qui a été su au contrôle, sans aide
  function officiel(j) {
    var m = J.partieDe(j.id, 'cahier-ecole') || {}, faits = m.faits || {}, su = m.su || {}, z = $('oCorps'), jour = function (t) { return new Date(t).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }); }; $('oTitre').textContent = 'Le programme officiel de ' + j.nom; z.textContent = '';
    var couvre = creer('details', undefined, 'couvre'), ce = creer('div'); couvre.open = true; couvre.appendChild(creer('summary', 'Ce que le cahier couvre, et ce qu’il ne couvre pas encore')); Couverture.poser(ce, true); couvre.appendChild(ce); z.appendChild(couvre);
    window.Cahiers.forEach(function (p) {
      var L = [], h = creer('p'), a = creer('a'); p.parties.forEach(function (x) { x.lignes.forEach(function (l) { L.push(p.id + '/' + l[0]); }); }); function sait(c) { return su[c] && su[c][1]; } function joue(c) { return +faits[c] > 0; } function fait(c) { return joue(c) || sait(c); } var nf = L.filter(fait).length, ns = L.filter(sait).length;
      z.appendChild(creer('h3', p.matiere + ', ' + p.classe + ', ' + p.pays)); h.textContent = nf + ' ligne' + (nf > 1 ? 's' : '') + ' réussie' + (nf > 1 ? 's' : '') + ' sur ' + L.length + ', dont ' + ns + ' sue' + (ns > 1 ? 's' : '') + ' au contrôle, sans aide.'; z.appendChild(h);
      p.parties.forEach(function (x) {
        var d = creer('details'), s = creer('summary'), u = creer('ul', undefined, 'officiel'), c = x.lignes.map(function (l) { return p.id + '/' + l[0]; }), f = c.filter(fait).length, g = creer('span', undefined, 'jauge'), i = creer('i'), k = creer('i', undefined, 'su'); i.style.width = 100 * f / c.length + '%'; k.style.width = 100 * c.filter(sait).length / c.length + '%'; g.appendChild(i); g.appendChild(k);
        s.appendChild(creer('span', x.nom)); s.appendChild(g); s.appendChild(creer('b', f + '/' + c.length)); d.appendChild(s);
        x.lignes.forEach(function (l, n) { var li = creer('li'), v = su[c[n]]; li.appendChild(francais(l[2])); li.appendChild(creer('b', v ? v[1] ? 'Su au contrôle le ' + jour(v[0]) : 'À revoir (contrôle du ' + jour(v[0]) + ')' : joue(c[n]) ? 'Réussi en jouant' : 'Pas encore', v && !v[1] ? 'revoir' : v ? 'su' : joue(c[n]) ? 'joue' : '')); u.appendChild(li); }); d.appendChild(u); z.appendChild(d);
      });
      var t = (Array.isArray(m.controles) ? m.controles : []).filter(function (c) { return c && c.p === p.id; }).slice(-5).reverse(); if (t.length) { z.appendChild(creer('h3', 'Ses derniers contrôles')); var o = creer('ul', undefined, 'officiel'); t.forEach(function (c) { var li = creer('li'); li.appendChild(creer('span', (c.i === -2 ? c.nom || 'Contrôle préparé' : c.i < 0 ? 'Grand contrôle' : (p.parties[c.i] || {}).nom) + ', le ' + jour(c.t) + (c.c ? ', chronométré' : ''))); li.appendChild(creer('b', c.j + ' sur ' + c.n)); o.appendChild(li); }); z.appendChild(o); }
      a.className = 'lien-officiel'; a.lang = 'fr'; a.textContent = p.source.titre; a.href = p.source.url; a.target = '_blank'; a.rel = 'noopener'; var r = creer('p', p.parties.some(function (x) { return x.lignes.some(function (l) { return /^À relire/.test(l[2]); }); }) ? 'Les lignes suivent le programme officiel : ' : 'Chaque ligne est recopiée du texte officiel : ', 'note'); r.appendChild(a); r.appendChild(document.createTextNode((p.parties.some(function (x) { return x.extrait; }) ? '. À partir de « ' + p.parties.filter(function (x) { return x.extrait; })[0].nom + ' », les lignes n’ont été lues que par extraits et restent à relire' : '') + '. Réussir ici ne remplace pas l’avis de l’enseignant.')); z.appendChild(r);
    });
    var b = creer('a', 'Ouvrir le cahier de l’école', 'bouton'); b.href = '../jeu-programme/'; z.appendChild(b); b = creer('a', 'À quoi sert chaque jeu ?', 'bouton'); b.href = '../jeux/programme.html'; b.style.marginLeft = '8px'; z.appendChild(b);
  }
  function reperes(j) {
    var P = window.Programmes; $('rTitre').textContent = 'Repères scolaires pour ' + j.nom; $('rTexte').textContent = Joueurs.vraiAge(j) > Joueurs.AGE_MAX ? 'Ces repères s’arrêtent à 12 ans : comparé à ce que les programmes officiels attendent à cet âge.' : 'Comparé aux programmes officiels, avec l’âge de sa fiche : ' + j.age + ' ans.';
    matiere(j, Calcul, 'calcul', 'rPays', 'rCalcul', ['Ces calculs attendus', 'des calculs prévus', ' à des calculs'], 'Les calculs faits sont encore trop peu variés pour comparer.');
    matiere(j, Francais, 'francais', 'rPaysF', 'rFrancais', ['Ces notions attendues', 'des questions prévues', ' en français'], 'Les questions faites sont encore trop peu variées pour comparer.');
    var a = $('rAutres'), titres = {}; if (a.children.length) return;      // la suite ne dépend pas du joueur
    (window.ILE_DES_JEUX ? window.ILE_DES_JEUX.jeux : []).forEach(function (x) { titres[x.dossier] = x.titre; });
    P.MATIERES.forEach(function (m) { if (m.mesure) return; var b = creer('details'); b.appendChild(creer('summary', m.nom));
      m.notions.forEach(function (x) { var d = creer('div', undefined, 'notion'), u = creer('ul'), g = creer('div', undefined, 'rang'); d.appendChild(creer('h4', x.nom));
        Object.keys(P.PAYS).forEach(function (p) { if (x[p]) u.appendChild(creer('li', P.PAYS[p] + ' : vers ' + x[p][0] + ' ans (' + x[p][1] + '). ' + x[p][3].charAt(0).toUpperCase() + x[p][3].slice(1) + '.')); });
        var sans = Object.keys(P.PAYS).filter(function (p) { return !x[p]; }).map(function (p) { return P.PAYS[p]; }); if (sans.length) u.appendChild(creer('li', sans.join(', ') + ' : non vérifié.', 'rien')); d.appendChild(u);
        x.jeux.forEach(function (k) { var l = creer('a', titres[k] || k, 'bouton jeu'); l.href = '../' + k + '/'; g.appendChild(l); }); d.appendChild(g); b.appendChild(d); }); a.appendChild(b); });
    Object.keys(P.SOURCES).forEach(function (k) { var s = P.SOURCES[k], li = creer('li', P.PAYS[s.pays] + ' : '), l = creer('a', s.titre); l.href = s.url; l.rel = 'noopener'; l.target = '_blank'; li.appendChild(l); li.appendChild(document.createTextNode('. Consulté le ' + s.date.split('-').reverse().join('/') + ', extrait seulement.' + (s.note ? ' ' + s.note : ''))); $('rSources').appendChild(li); });
  }
  $('mois').onchange = function () { mois = this.value; combien = 40; montrer(); }; $('encore').onclick = function () { combien += 100; montrer(); };
  function telecharger(nom, type, texte) { var u = URL.createObjectURL(new Blob([texte], { type: type })), a = creer('a'); a.href = u; a.download = nom; document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(u); }, 5000); }
  function fichier(t) { return t.normalize('NFD').replace(/[^\w-]+/g, '').toLowerCase() || 'joueur'; }
  $('csv').onclick = function () {
    var j = J.un(choisi), c = J.compte(choisi), r = c.report, l = [['Ligne', 'Date', 'Motif', 'Gagné', 'Enlevé', 'Solde']];
    if (!mois && (r.jeu || r.plus || r.moins || r.faute)) l.push([r.n, '', 'Report', r.jeu + r.plus, r.moins + r.faute, r.jeu + r.plus - r.moins - r.faute]);
    c.lignes.forEach(function (x) { if (!mois || cleMois(x.t) === mois) l.push([x.n, quand(x.t), x.m, x.p > 0 ? x.p : '', x.p < 0 ? -x.p : '', x.s]); });
    telecharger('points-' + fichier(j.nom) + (mois ? '-' + mois : '') + '.csv', 'text/csv;charset=utf-8', '\ufeff' + l.map(function (x) { return x.map(function (v) { v = String(v); if (/^[=+@-]/.test(v)) v = '\u2019' + v; return '"' + v.replace(/"/g, '""') + '"'; }).join(';'); }).join('\r\n'));
  };
  $('supprimer').onclick = function () { var j = J.un(choisi); if (sur !== choisi) { sur = choisi; this.textContent = 'Supprimer ' + j.nom + ', ses points et ses parties : toucher encore pour confirmer'; return; } J.supprimer(choisi); choisi = (J.actif() || J.liste()[0] || { id: '' }).id; montrer(); message(j.nom + ' est supprimé de cet appareil.'); };

  /* ---------- la sauvegarde ---------- */
  var V = window.Sauvegarde, EXPORT = 'joueurs-exporte';
  $('duree').textContent = 'Tout est dans un seul fichier : les joueurs, les points et leur historique, les missions, les vœux, et les parties de tous les jeux. Gardez-le ailleurs (courriel, nuage, ordinateur) : certains navigateurs, dont Safari sur iPhone et iPad, peuvent tout effacer après une semaine sans visite. Il sert aussi à passer sur une autre tablette.';
  function nomFichier(date) { return 'sauvegarde-jeux-' + new Date(date).toISOString().slice(0, 10) + '.json'; }
  function exporte() { var t = +localStorage.getItem(EXPORT), n = Math.floor((Date.now() - t) / 864e5); $('exporte').textContent = !t ? 'Aucun fichier exporté pour l’instant depuis cet appareil.' : 'Dernier fichier exporté : ' + (n < 1 ? 'aujourd’hui.' : 'il y a ' + n + (n > 1 ? ' jours.' : ' jour.') + (n > 30 ? ' Il est temps d’en refaire un.' : '')); }
  function fait() { try { localStorage.setItem(EXPORT, Date.now()); } catch (e) { /* mémoire pleine */ } exporte(); }
  $('sauver').onclick = function () { var p = V.paquet(); telecharger(nomFichier(p.date), 'application/json', JSON.stringify(p)); fait(); message('La sauvegarde est téléchargée.'); };
  function fichier() { var p = V.paquet(); return new File([JSON.stringify(p)], nomFichier(p.date), { type: 'application/json' }); }
  try { $('envoyer').hidden = !(navigator.canShare && navigator.canShare({ files: [new File(['{}'], 'a.json', { type: 'application/json' })] })); } catch (e) { /* pas de partage de fichiers */ }
  $('envoyer').onclick = function () { navigator.share({ files: [fichier()], title: 'Sauvegarde des jeux' }).then(fait, function () { /* annulé */ }); };
  function proposer(p) {      // demande avant de remplacer
    $('message').textContent = 'Reprendre la sauvegarde du ' + quand(p.date) + ' (' + p.noms.join(', ') + ') ? Les joueurs et les parties de cet appareil seront remplacés. '; $('message').hidden = false;
    $('message').appendChild(bouton('Remplacer', function () { V.reprendre(p).then(function (ok) { if (!ok) { message('Pas assez de place : rien n’a été changé.'); return; } J.copierTout(); choisi = ''; entrer(); copies(); message('La sauvegarde est reprise.'); }); }));
    $('message').appendChild(document.createTextNode(' ')); $('message').appendChild(bouton('Ne rien changer', function () { message(''); })); $('message').scrollIntoView({ block: 'nearest' });
  }
  $('reprendre').onclick = function () { $('fichier').value = ''; $('fichier').click(); };
  $('fichier').onchange = function () {
    var f = this.files[0]; if (!f) return; var r = new FileReader(); r.onerror = function () { message('Ce fichier ne se lit pas.'); };
    r.onload = function () { var p = V.lire(r.result); if (p) proposer(p); else message('Ce fichier n’est pas une sauvegarde des jeux.'); }; r.readAsText(f);
  };
  function solde(d, i) { try { var id = JSON.parse(d['joueurs-v1']).liste[i].id, c = JSON.parse(d['joueurs-compte-' + id]), r = c.report || {}; return c.lignes.reduce(function (s, x) { return s + (+x.p || 0); }, (r.jeu || 0) + (r.plus || 0) - (r.moins || 0) - (r.faute || 0)); } catch (e) { return 0; } }
  function copies() { V.historique().then(function (l) { var z = $('copies'); z.textContent = ''; $('passe').hidden = !l.length; l.forEach(function (x) {
    var r = creer('tr'), c = creer('td'), p = V.lire(x); if (!p) return; r.appendChild(creer('td', quand(x.date) + (x.quoi === 'jour' ? '' : ' (avant une reprise)'))); r.appendChild(creer('td', p.noms.map(function (n, i) { return n + ' : ' + pts(solde(x.donnees, i)); }).join(', ')));
    c.appendChild(bouton('Revenir à ce jour', function () { proposer(p); })); c.appendChild(document.createTextNode(' ')); c.appendChild(bouton('Télécharger', function () { telecharger(nomFichier(x.date), 'application/json', JSON.stringify({ sorte: x.sorte, version: 2, date: x.date, donnees: x.donnees })); })); r.appendChild(c); z.appendChild(r);
  }); }, function () { $('passe').hidden = true; }); }
  exporte(); copies();
  J.retrouver(); porte();
})();
