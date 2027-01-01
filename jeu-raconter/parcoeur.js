/* Une phrase célèbre, à savoir par cœur : la vivre, la dire avec ses mots, la voir s'effacer, la remettre dans l'ordre, la finir de tête ; puis aller la réciter à quelqu'un (jeu.js, « raconter »). Les phrases sont dans ../joueurs/phrases.js et citations.js.
 * Elle revient après 1, 4, 14 et 45 jours (../joueurs/citations.js, « noter ») : d'abord un moment, et trois phrases ; puis on la dit sans la voir. L'enfant dit lui-même s'il la savait : jamais de note, et « pas encore » la fait seulement revenir plus tôt.
 * Gardé : raconter-v1 { faits: { 'phrase-rat': 1 } } une fois apprise (des points, une seule fois) ; la mémoire du rappel est au joueur, dans joueurs-citations-ID.
 * « Qui l'a vraiment dit ? » : des phrases célèbres mises dans la mauvaise bouche ; ni points ni note.
 * B : la boîte à outils prêtée par jeu.js. */
window.ParCoeur = function (B) {
  'use strict';
  var T = window.Theatre, S = window.Son, P = window.Phrases, C = window.Citations, J = window.Joueurs, insec = T.insec, tour = 0, e = {}, ETAPES = ['vivre', 'sens', 'efface', 'ordre', 'finir'];
  function joueur() { try { return J && J.actif && J.actif(); } catch (x) { return null; } }
  function su(p) { return !!B.faits()['phrase-' + p.id]; }
  function mem(p) { var j = joueur(); return j && C ? C.memoire(j.id, p.id) : null; }
  function attend() { return P.L.filter(function (p) { var m = mem(p); return m && m.attend; }); }
  function el(t, cl, x, lg) { var n = document.createElement(t); if (cl) n.className = cl; if (lg) n.lang = lg; if (x) n.textContent = insec(x); return n; }
  function guil(t) { return '« ' + t + ' »'; }
  // la phrase se coupe en mots et se recolle morceau par morceau : dans une autre langue, on coupe et on recolle sa traduction, marquée de sa langue pour que personne ne la retraduise
  function autre() { var L = window.Langues; return L && L.active ? L.langue : ''; }
  function traduit(t) { return autre() ? Langues.t(t) : t; }
  function source(p) { var f = P.fiche(p); return f.qui + ', ' + f.ou + '.'; }
  function apres(ms, f) { var ici = tour; B.apres(ms, function () { if (ici === tour) f(); }); }
  function entrer(nom, titre) { B.quitter(); tour++; e = { e: nom }; B.ecran('phrase', titre, true); document.body.style.setProperty('--ton', '#c0762a'); }
  // la phrase écrite en grand, et qui l'a dite
  function grande(p, avecQui) { var d = el('div', 'dite'); d.appendChild(el('p', 'cite', guil(P.texte(p)))); if (avecQui) d.appendChild(el('p', 'par', source(p))); return d; }
  function points(k) { B.points(k, ETAPES.length); }

  /* ---------- la collection ---------- */
  function vignette(p) {
    var m = mem(p), n = m ? Math.min(3, m.n) : 0, s = su(p), t = !s ? 'À apprendre' : m && m.attend ? 'Elle revient aujourd’hui !' : m && m.coeur ? 'Je la sais par cœur' : 'Je l’apprends';
    return '<button type="button" class="fiche citee' + (m && m.coeur ? ' coeur' : '') + '" data-phrase="' + p.id + '">' + T.image(p.im[0]) + '<span><b>' + insec(P.texte(p)) + '</b><small>' + insec(P.fiche(p).qui) + '</small><span class="etat">' + (s ? '<i class="pousse" aria-hidden="true">' + [1, 2, 3].map(function (i) { return '<u class="' + (i <= n ? 'oui' : '') + '"></u>'; }).join('') + '</i>' : '') + t + '</span></span></button>';
  }
  function collection() {
    B.quitter(); tour++; e = { e: 'collection' }; B.ecran('phrases', 'Phrases célèbres', false); B.adresse('phrases'); var v = B.niveau(), R = attend(), z = document.querySelector('#accueil'), L = P.L.filter(function (p) { return !p.prov; });
    var ici = L.filter(function (p) { return p.niv <= v + 1 && p.niv >= v - 3; }), simples = L.filter(function (p) { return p.niv < v - 3; }), loin = L.filter(function (p) { return p.niv > v + 1; }), prov = P.L.filter(function (p) { return p.prov; });
    if (!ici.length) { ici = simples.concat(loin); simples = loin = []; }
    function bloc(t, l) { return l.length ? '<h2>' + insec(t) + '</h2><div class="fiches">' + l.map(vignette).join('') + '</div>' : ''; }
    z.innerHTML = (R.length ? '<button type="button" class="attente" id="revient">' + T.image(R[0].im[0]) + '<span><b>' + insec(R.length > 1 ? R.length + ' phrases reviennent !' : 'Une phrase revient !') + '</b>' + insec('T’en souviens-tu ?') + '</span></button>' : '')
      + '<div class="page citations">' + bloc('Des phrases pour toi', ici) + bloc('Les proverbes', prov) + '<p class="note">' + insec('Un proverbe n’a pas d’auteur : on se le répète depuis longtemps.') + '</p><button type="button" class="large" id="vrai">' + T.image('chasseur') + '<span><b>Qui l’a vraiment dit ?</b>' + insec('Des phrases mises dans la mauvaise bouche') + '</span></button>' + bloc('Pour aller plus loin', loin) + bloc('Toutes courtes', simples) + '</div>';
    [].forEach.call(z.querySelectorAll('[data-phrase]'), function (b) { b.onclick = function () { S.bruit('pose'); var p = P.un(b.dataset.phrase); if (su(p)) fiche(p, b); else ouvrir(p.id); }; });
    if (R.length) document.querySelector('#revient').onclick = function () { S.bruit('pose'); rappel(R[0].id); }; document.querySelector('#vrai').onclick = function () { S.bruit('pose'); vraiment(0); };
    var c = ici.filter(function (p) { return !su(p); })[0]; if (c) z.querySelector('[data-phrase="' + c.id + '"]').classList.add('ici');
    B.dit(R.length ? 'Une phrase que tu connais revient. T’en souviens-tu ?' : 'Des phrases que les grands répètent depuis longtemps ! Touches-en une : on va la vivre, puis l’apprendre.', 'content', c && !R.length ? 'Celle qui brille dit : ' + P.texte(c) : '');
  }
  function fiche(p, b) {
    var f = P.fiche(p), m = mem(p), k = P.un(p.echo[0]), html = '<div class="haut gauche">' + T.image(p.im[0]) + '<h2>' + insec(p.t) + '</h2></div><p class="cite">' + insec(guil(P.texte(p))) + '</p><p class="par">' + insec(source(p)) + '</p>' + (p.note ? '<p class="points">' + insec(p.note) + '</p>' : '') + (m && m.coeur ? '<p class="points or">' + insec('Tu la sais par cœur !') + '</p>' : '');
    var z = B.feuille(html, p.t); B.pied(z, [B.bouton('La réciter', 'un', function () { B.raconter('phrase-' + p.id); }), B.bouton(m && m.attend ? 'T’en souviens-tu ?' : 'La rejouer', '', function () { if (m && m.attend) rappel(p.id); else ouvrir(p.id); }), fermer(b)]); liens(z, p, k, f); B.parler(P.texte(p) + ' ' + source(p) + (p.note ? ' ' + p.note : ''));
  }
  function fermer(b) { var f = B.bouton('Fermer', '', function () { S.taire(); var F = document.querySelector('#feuille'); F.hidden = true; F.innerHTML = ''; if (b && b.isConnected) b.focus({ preventScroll: true }); }); f.id = 'fermer'; return f; }
  // la phrase cousine, le jeu où continuer, la source
  function liens(z, p, k, f) {
    var d = el('div', 'liens'), b = el('button', 'cousine'), a = el('a', '', p.jeu[1]), s = el('a', '', 'La source'); b.type = 'button'; b.innerHTML = '<small></small><b></b>'; b.firstChild.textContent = insec(p.echo[1]); b.lastChild.textContent = insec(guil(P.texte(k))); b.onclick = function () { S.bruit('pose'); ouvrir(k.id); }; a.href = p.jeu[0]; s.href = f.src; s.target = '_blank'; s.rel = 'noopener'; d.appendChild(b); d.appendChild(a); d.appendChild(s); z.insertAdjacentElement('afterend', d);
  }

  /* ---------- l'apprendre, en cinq temps ---------- */
  function ouvrir(id) { var p = P.un(id); if (!p) return collection(); entrer('vivre', p.t); B.adresse('phrase-' + id); e.p = p; vivre(p); }
  function passer(nom) { tour++; e = { e: nom, p: e.p }; }
  // 1. la vivre : les deux gestes vont, puis vient la phrase
  function vivre(p) {
    points(0); B.scene(T.numero(p.im[0], 'parle'), p.t); B.outils.apply(null, p.vivre[1].map(function (o) { var b = B.ligne(o[0], o[1], function () { S.bruit('juste'); suite(o); }); b.dataset.geste = 1; return b; })).className = 'lignes';
    B.dit(p.vivre[0], 'parle', B.au(p.vivre[1].map(function (o) { return o[1]; })));
    function suite(o) { tour++; B.scene(T.numero(o[0], 'content', [p.im[0]]), p.t); B.outils(B.rang(B.bouton('Et la phrase ?', 'un', montre))); B.dit(o[2] + ' ' + p.vivre[2], 'content'); }
    function montre() { tour++; S.bruit('chapeau'); B.scene(T.numero(p.im[2], 'bravo', p.im.slice(0, 2)), p.t); B.outils(grande(p, true), B.rang(B.bouton('Continuer', 'un', function () { S.bruit('pose'); passer('sens'); sens(p); }))); B.dit('Voilà la phrase célèbre !', 'bravo', P.texte(p) + ' ' + source(p)); }
  }
  // 2. avec ses mots
  function sens(p) {
    points(1); B.scene(T.numero(p.im[1], 'pense'), p.t); var o = B.melange([0, 1, 2]), z = B.outils.apply(null, o.map(function (i) { var b = B.ligne('', p.sens[i], function () {
      if (e.verrou || b.disabled) return; if (i) { b.disabled = true; b.classList.add('faux'); S.bruit('non'); return B.dit('Pas tout à fait. Repense à la petite scène.', 'pense'); }
      e.verrou = true; b.classList.add('bon'); S.bruit('juste'); [].forEach.call(document.querySelectorAll('#outils .ligne'), function (y) { if (y !== b) y.hidden = true; }); document.querySelector('#outils').appendChild(B.rang(B.bouton('Je l’ai dit !', 'un', function () { S.bruit('pose'); passer('efface'); efface(p, 0); }))); B.dit('C’est ça ! Et toi, comment le dirais-tu ? Dis-le tout haut, avec tes mots.', 'bravo');
    }); b.dataset.juste = i ? 0 : 1; return b; })); z.className = 'lignes'; B.dit('Que veut dire cette phrase ?', 'pense', P.texte(p) + ' ' + B.au(o.map(function (i) { return p.sens[i]; })));
  }
  // 3. les mots s'effacent : un sur trois, deux sur trois, puis tous. Un mot effacé se touche pour le revoir
  function mots(p) { return traduit(P.texte(p)).split(' ').reduce(function (l, m) { if (/^[;:!?»]$/.test(m) && l.length) l[l.length - 1] += ' ' + m; else l.push(m); return l; }, []); }
  var EFFACE = ['Des mots se cachent ! Dis la phrase entière, tout haut.', 'Encore moins de mots ! Dis-la tout haut.', 'Plus un seul mot ! Et pourtant, tu la sais. Dis-la !'];
  function efface(p, i) {
    var l = mots(p), r = B.melange(l.map(function (_, k) { return k; })), n = i === 2 ? l.length : Math.max(1, Math.round(l.length * (i + 1) / 3)), part = r.slice(0, n), d = el('div', 'dite'), c = el('p', 'cite trous'), lg = autre(); if (lg) c.lang = lg; e.i = i; points(2); B.scene(T.numero(p.im[i], i === 2 ? 'chut' : 'parle'), p.t);
    l.forEach(function (m, k) { if (part.indexOf(k) < 0) c.appendChild(el('span', '', m, lg)); else { var b = el('button', 'trou', m, lg); b.type = 'button'; b.setAttribute('aria-label', traduit('Mot caché ' + (k + 1) + ' : le montrer')); b.onclick = function () { b.classList.add('vu'); b.setAttribute('aria-label', m); S.dire(m, lg ? { lg: lg } : null); }; c.appendChild(b); } c.appendChild(document.createTextNode(' ')); }); d.appendChild(c);
    B.outils(d, B.rang(B.bouton('Je l’ai dite !', 'un', function () { S.perle(i + 1); if (i < 2) { tour++; efface(p, i + 1); } else { passer('ordre'); ordre(p); } }), B.bouton('Souffle-moi', '', function () { S.dire(P.texte(p)); }))); B.dit(EFFACE[i], i === 2 ? 'chut' : 'parle', i ? '' : 'Touche un mot caché pour le revoir.');
  }
  // 4. remettre les morceaux dans l'ordre. Très courte, une phrase se coupe plus fin
  function morceaux(p) { return p.m.length > 2 ? p.m : p.id === 'king' ? ['Je', 'fais', 'un', 'rêve.'] : p.id === 'tous' ? ['Tous', 'pour un,', 'un pour', 'tous.'] : ['Tomber', 'sept fois,', 'se relever', 'huit.']; }
  function ordre(p) {
    var l = morceaux(p), o = B.melange(l.map(function (_, i) { return i; })), k = 0, d = el('div', 'dite'), c = el('p', 'cite', '…'), z = el('div', 'puces'); if (autre()) c.lang = autre(); if (o.every(function (v, i) { return v === i; })) o.push(o.shift()); points(3); B.scene(T.trois(p.im, 0, 0), p.t); d.appendChild(c);
    o.forEach(function (v) { var b = el('button', 'puce', l[v]); b.type = 'button'; b.dataset.v = v; b.onclick = function () {
      if (e.verrou || b.disabled) return; if (l[v] !== l[k]) { S.bruit('non'); b.classList.add('bouge'); B.apres(500, function () { b.classList.remove('bouge'); }); return B.dit(k ? 'Pas encore celui-là. Qu’est-ce qui vient après ?' : 'Par quoi commence la phrase ?', 'pense', l[v]); }
      b.disabled = true; k++; e.i = k; c.textContent = insec(l.slice(0, k).map(traduit).join(' ') + (k < l.length ? ' …' : '')); S.perle(k); B.scene(T.trois(p.im, Math.ceil(3 * k / l.length), 0), p.t); if (k < l.length) return S.dire(l[v]);
      e.verrou = true; z.hidden = true; B.dit('La voilà, tout entière !', 'bravo', P.texte(p)); document.querySelector('#outils').appendChild(B.rang(B.bouton('Continuer', 'un', function () { S.bruit('pose'); passer('finir'); finir(p); })));
    }; z.appendChild(b); }); B.outils(d, z); B.dit('Tout s’est mélangé ! Remets la phrase dans l’ordre.', 'pense', B.au(o.map(function (v) { return l[v].replace(/[,;.]$/, ''); })));
  }
  // 5. finir de tête : le début est là, la suite se dit, puis on vérifie soi-même
  function debut(p) { return p.m[0].replace(/[ ,;]+$/, '') + '…'; }
  function finir(p) {
    points(4); B.scene(T.salle('ecoute'), 'Le public écoute'); var d = el('div', 'dite'); d.appendChild(el('p', 'cite', debut(p))); B.outils(d, B.rang(B.bouton('Je l’ai dite !', 'un', voir))); B.dit('Le public t’attend. Dis la phrase entière, tout haut !', 'content', 'Elle commence par : ' + debut(p));
    function voir() { tour++; e.vu = true; B.scene(T.salle('bravo'), 'Le public applaudit'); S.bruit('bravo'); B.outils(grande(p), B.rang(B.bouton('Je la savais !', 'un', function () { gagne(p); }), B.bouton('Encore une fois', '', function () { S.bruit('pose'); passer('efface'); efface(p, 1); }))); B.dit('Était-ce bien celle-là ?', 'content', P.texte(p)); }
  }
  function gagne(p) {
    var j = joueur(), k = P.un(p.echo[0]); if (j && C && !mem(p)) C.noter(j, { id: p.id, cle: 'c' }, null); B.gagner('phrase-' + p.id); e = { e: 'fin', p: p }; S.bruit('bravo'); var t = (j ? 'Elle reviendra demain, pour voir si tu t’en souviens. ' : '') + 'Maintenant, va la réciter à quelqu’un !';
    var z = B.feuille('<div class="haut">' + T.toucan('bravo') + '<h2>' + insec('Elle est dans ta tête !') + '</h2></div><p class="cite">' + insec(guil(P.texte(p))) + '</p><p class="idee">' + insec(t) + '</p>', 'Phrase apprise'); B.pied(z, [B.bouton('Je vais la réciter', 'un', function () { B.raconter('phrase-' + p.id); }), B.bouton('Mes phrases', '', collection)]); liens(z, p, k, P.fiche(p)); B.parler('Elle est dans ta tête ! ' + t);
  }

  /* ---------- elle revient : un moment, trois phrases, puis on la dit ---------- */
  function rappel(id) {
    var p = P.un(id); if (!p) return collection(); var m = mem(p), n = m ? m.n : 0, sit = p.sit[n % p.sit.length], cousine = p.echo[0], v = B.niveau(), a = P.L.filter(function (q) { return q.id !== id && q.id !== cousine && q.echo[0] !== id; }), sues = B.melange(a.filter(su)), reste = B.melange(a.filter(function (q) { return !su(q) && q.niv <= Math.max(5, v + 1); })), o = B.melange([p].concat(sues.concat(reste).slice(0, 2))); entrer('rappel', 'T’en souviens-tu ?'); e.p = p; e.essais = 0;
    B.scene(T.salle('attend'), 'Le public attend'); var s = el('p', 'recit', sit), z = B.outils.apply(null, [s].concat(o.map(function (q) { var b = B.ligne(q.im[0], debut(q), function () {
      if (e.verrou || b.disabled) return; e.essais++; if (q !== p) { b.disabled = true; b.classList.add('faux'); S.bruit('non'); return B.dit('Elle est belle aussi, mais une autre va mieux ici.', 'pense', sit); } e.verrou = true; b.classList.add('bon'); S.bruit('juste'); apres(500, dire);
    }); b.dataset.juste = q === p ? 1 : 0; return b; }))); z.className = 'lignes'; B.dit('Quelle phrase célèbre va bien ici ?', 'pense', sit + ' ' + B.au(o.map(debut)));
    function dire() { tour++; e.e = 'dire'; B.scene(T.trois(p.im, 3, 0), p.t); var d = el('div', 'dite'); d.appendChild(el('p', 'cite', debut(p))); B.outils(d, B.rang(B.bouton('Je l’ai dite !', 'un', voir))); B.dit('Oui ! Et la suite ? Dis-la tout haut.', 'bravo'); }
    function voir() { tour++; e.e = 'voir'; B.outils(grande(p, true), B.rang(B.bouton('Je la savais !', 'un', function () { noter(true); }), B.bouton('Pas encore', '', function () { noter(false); }))); B.dit('La voici. La savais-tu ?', 'content', P.texte(p)); }
    function noter(bien) {
      var j = joueur(), x, t, r = attend().filter(function (q) { return q.id !== id; }); if (j && C) C.noter(j, { id: id, cle: 'c' }, bien); x = mem(p); e = { e: 'revenue', p: p }; S.bruit(bien ? 'bravo' : 'juste'); t = !bien ? 'Pas de souci : elle reviendra demain. Plus on se retrouve, mieux on se connaît !' : x && x.coeur ? 'Tu la sais par cœur. Elle est à toi pour longtemps !' : 'Elle s’installe dans ta mémoire. Elle reviendra dans quelques jours.';
      var z = B.feuille('<div class="haut">' + T.toucan(bien ? 'bravo' : 'content') + '<h2>' + insec(bien ? 'Bien retrouvée !' : 'On la revoit bientôt') + '</h2></div><p class="cite">' + insec(guil(P.texte(p))) + '</p><p class="idee">' + insec(t) + '</p>', 'Phrase revenue'); B.pied(z, [r.length ? B.bouton('Une autre revient', 'un', function () { rappel(r[0].id); }) : bien ? B.bouton('Je vais la réciter', 'un', function () { B.raconter('phrase-' + id); }) : B.bouton('Je la rejoue', 'un', function () { ouvrir(id); }), B.bouton('Mes phrases', '', collection)]); B.parler(t);
    }
  }

  /* ---------- qui l'a vraiment dit ? ---------- */
  function vraiment(i) {
    var x = P.V[i], o = B.melange([0, 1, 2]); entrer('vraiment', 'Qui l’a vraiment dit ?'); B.adresse('vraiment'); e.i = i; B.scene(T.numero(x[6], 'pense'), 'Enquête'); var d = el('div', 'dite'); d.appendChild(el('p', 'cite' + (x[1].length > 60 ? ' long' : ''), guil(x[1])));
    B.outils.apply(null, [d].concat(o.map(function (k) { var b = B.ligne('', x[3][k], function () { if (e.verrou) return; e.verrou = true; S.bruit(k ? 'oh' : 'juste'); reponse(k); }); b.dataset.juste = k ? 0 : 1; return b; }))).className = 'lignes'; B.dit('On la donne à ' + x[2] + '. Mais qui l’a vraiment dite ?', 'pense', x[1] + ' ' + B.au(o.map(function (k) { return x[3][k]; })));
    function reponse(k) { tour++; e.e = 'reponse'; B.scene(T.numero(x[6], 'bravo'), 'Enquête'); var p = el('p', 'recit', x[4]), a = el('a', 'gros', 'La source'), der = i === P.V.length - 1; a.href = x[5]; a.target = '_blank'; a.rel = 'noopener'; B.outils(p, B.rang(B.bouton(der ? 'Mes phrases' : 'Une autre', 'un', function () { S.bruit('pose'); if (der) collection(); else vraiment(i + 1); }), a)); B.dit((k ? 'Surprise ! ' : 'Bien vu ! ') + x[3][0] + '.', 'bravo', x[4]); }
  }

  return { collection: collection, ouvrir: ouvrir, rappel: rappel, vraiment: vraiment, attend: attend, su: su, mots: mots, morceaux: morceaux, debut: debut, etat: function () { return { e: e.e || '', id: e.p ? e.p.id : '', i: e.i || 0, verrou: !!e.verrou }; } };
};
