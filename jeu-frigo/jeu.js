/* Le gardien du frigo: real shopping, real dates, real recipes. Everything stays on the device.
 * « frigo-v1 »: { muet, sans: [allergies], n: how many people, quiz: { 0: 1 } }. « frigo-v1-liste » (one fridge for the whole family): [{ k: food, j: day bought, t: 'jusqu' | 'avant' | '', d: 'YYYY-MM-DD' | '' }]. */
(function () {
  'use strict';
  var F = window.Frigo, D = window.Dessins, JR = window.Joueurs, A = F.ALIMENTS, CLE = 'frigo-v1', $ = function (s) { return document.querySelector(s); }, P = $('#page'), retour = null, objet = function (o) { return o && typeof o === 'object' && !Array.isArray(o); };
  var memo = { muet: false, sans: [], n: 4, quiz: {} }, liste = [], j = JR && JR.possible ? JR.actif() : null, age = j && j.age || 8, brouillon = '';
  try { var l = JSON.parse(localStorage.getItem(CLE)); if (objet(l)) { memo.muet = !!l.muet; if (Array.isArray(l.sans)) memo.sans = l.sans.filter(function (x) { return F.ALLERGIES.some(function (a) { return a[0] === x; }); }); if (l.n >= 1 && l.n <= 12) memo.n = Math.round(l.n); if (objet(l.quiz)) memo.quiz = l.quiz; } } catch (e) { /* new */ }
  try { l = JSON.parse(localStorage.getItem(CLE + '-liste')); if (Array.isArray(l)) liste = l.filter(function (x) { return objet(x) && A[x.k]; }).map(function (x) { return { k: x.k, j: +x.j || Date.now(), t: x.t === 'jusqu' || x.t === 'avant' ? x.t : '', d: /^\d{4}-\d\d-\d\d$/.test(x.d) ? x.d : '' }; }); } catch (e) { /* new */ }
  window.Cahier.habiller(document.body, age, 'F', 'vivre');      // the common style: letters, sizes and paper follow the age
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); localStorage.setItem(CLE + '-liste', JSON.stringify(liste)); } catch (e) { /* never mind */ } }
  function esc(t) { return String(t == null ? '' : t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function propre(h) { return h.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var EN = window.Langues && Langues.active ? Langues.langue : '', voix = null, dernier = '';
  function choisirVoix() { try { voix = speechSynthesis.getVoices().filter(function (v) { return v.lang.slice(0, 2).toLowerCase() === (EN || 'fr'); })[0] || null; } catch (e) { /* no voice */ } } choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* old browser */ }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* nothing */ } }
  function dire(t) { taire(); dernier = t; if (memo.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.93; speechSynthesis.speak(u); } catch (e) { /* one can read */ } }
  window.addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  function page(nom, titre, html, avant) { taire(); retour = avant || null; document.body.dataset.ecran = nom; P.innerHTML = propre(html); P.scrollTop = 0; $('#titre').textContent = titre; $('#maison').hidden = !avant; $('#retour').hidden = !!avant; P.focus({ preventScroll: true }); }
  function clic(s, f) { [].forEach.call(P.querySelectorAll(s), function (b) { b.addEventListener('click', function () { f(b); }); }); }
  function image(k) { var a = A[k]; return a[4] && D.a(a[4]) ? D.svg(a[4]) : '<i class="rond ' + a[2] + '" aria-hidden="true" translate="no">' + a[0].slice(0, 1) + '</i>'; }
  function quand(d) { return new Date(d + 'T12:00').toLocaleDateString(EN === 'en' ? 'en-GB' : EN || 'fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }); }
  function reste(d) { var a = new Date(); return Math.round((new Date(d + 'T12:00') - new Date(a.getFullYear(), a.getMonth(), a.getDate(), 12)) / 864e5); }

  /* what we know, and nothing more: no date typed = go and look */
  function etat(x) {
    var a = A[x.k], n = x.d ? reste(x.d) : null, frais = typeof a[3] === 'number', age = Math.floor((Date.now() - x.j) / 864e5);
    if (x.d && x.t === 'jusqu') return n < 0 ? { c: 'non', o: -100 + n, t: 'Date dépassée. Ne le mange pas : montre-le à un grand.' } : { c: n <= 2 ? 'vite' : 'bien', o: n, presse: n <= 3, t: n === 0 ? 'À manger aujourd’hui.' : n === 1 ? 'À manger avant demain soir.' : 'Encore {n} jours.'.replace('{n}', n) };
    if (x.d) return n < 0 ? { c: 'vite', o: 1, presse: 1, t: 'La date est passée, mais c’était pour le goût. Regarde et sens, avec un grand.' } : { c: n <= 7 ? 'vite' : 'bien', o: 3 + n, presse: n <= 7, t: n <= 7 ? 'Meilleur si on le mange cette semaine.' : 'Il a le temps.' };
    if (frais) return { c: a[3] === 1 || age >= a[3] * 3 ? 'vite' : 'bien', o: a[3] * 2 - age * .5, presse: a[3] === 1 || age >= a[3] * 3, t: a[3] === 1 ? 'Il n’attend pas : va voir comment il va.' : age >= a[3] * 3 ? 'Il est là depuis {n} jours : va le regarder.'.replace('{n}', age) : 'Pas de date. Regarde-le de temps en temps.' };
    return { c: a[3] === 'jusqu' ? 'vite' : 'attend', o: a[3] === 'jusqu' ? 2 : 40, presse: a[3] === 'jusqu', t: 'Va lire la date sur le paquet.' };
  }
  function trie() { return liste.map(function (x) { return { x: x, e: etat(x) }; }).sort(function (a, b) { return a.e.o - b.e.o; }); }

  var DESSIN = {
    ticket: '<path d="M26 10h48v78l-8-6-8 6-8-6-8 6-8-6-8 6z" fill="#fff"/><path d="M36 28h28M36 42h28M36 56h16" fill="none"/>',
    frigo: '<rect x="24" y="8" width="52" height="82" rx="9" fill="#cfeaf3"/><path d="M24 38h52M34 20v9M34 48v16" fill="none"/>',
    recette: '<path d="M18 48h64c0 24-12 36-32 36S18 72 18 48z" fill="#f3b63f"/><path d="M36 36c-6-8 6-12 0-22M52 36c-6-8 6-12 0-22M68 36c-6-8 6-12 0-22" fill="none"/>',
    date: '<rect x="14" y="20" width="72" height="66" rx="10" fill="#fff"/><path d="M14 40h72M32 10v18M68 10v18" fill="none"/><path d="M36 62l10 10 20-20" fill="none"/>'
  };
  function trait(k) { return '<svg viewBox="0 0 100 100" aria-hidden="true"><g stroke="#1d2c38" stroke-width="4" stroke-linejoin="round" stroke-linecap="round">' + DESSIN[k] + '</g></svg>'; }

  function accueil() {
    var t = trie().filter(function (o) { return o.e.c === 'non' || o.e.presse; })[0], m = liste.length ? 'Dans le frigo et les placards : {n} aliments.'.replace('{n}', liste.length) : 'Colle ton ticket de caisse ou ta liste.';
    page('accueil', 'Le gardien du frigo', (t ? '<div class="dabord">' + image(t.x.k) + '<span><b>' + A[t.x.k][0] + '</b><br>' + t.e.t + '</span></div>' : '<p class="phrase">De vraies courses, de vraies recettes. Qu’est-ce qu’on mange ce soir ?</p>') + '<div class="portes">' +
      '<button type="button" id="courses">' + trait('ticket') + '<span><b>Mes courses</b><span>' + m + '</span></span></button><button type="button" id="frigo">' + trait('frigo') + '<span><b>Mon frigo</b><span>Que faut-il manger d’abord ?</span></span></button>' +
      '<button type="button" id="recettes">' + trait('recette') + '<span><b>Mes recettes</b><span>Avec ce que l’on a déjà.</span></span></button><button type="button" id="dates">' + trait('date') + '<span><b>Les deux dates</b><span>« Jusqu’au » ou « de préférence » ?</span></span></button></div>');
    clic('#courses', courses); clic('#frigo', frigo); clic('#recettes', recettes); clic('#dates', function () { quiz(0); });
    dire(t ? A[t.x.k][0] + '. ' + t.e.t : 'De vraies courses, de vraies recettes. Qu’est-ce qu’on mange ce soir ?');
  }

  function courses() {
    page('courses', 'Mes courses', '<h1>Qu’avez-vous acheté ?</h1><textarea id="texte" aria-label="Ma liste de courses" placeholder="tomates, œufs, pâtes…">' + esc(brouillon) + '</textarea><div class="boutons"><button type="button" class="gros un" id="lire">Lire ma liste</button><button type="button" class="gros" id="main">Choisir dans les images</button></div>' +
      '<p class="astuce">Tu as le ticket de caisse ? Avec un grand, prends-le en photo. Sur beaucoup de téléphones, on peut toucher le texte de la photo, le copier, puis le coller ici.</p><p>Rien ne quitte ton appareil.</p>', accueil);
    clic('#lire', function () { brouillon = $('#texte').value.slice(0, 8000); var r = F.lire(brouillon); verifier(r.vus, r.inconnus, 1); }); clic('#main', function () { verifier([], [], 0); }); dire('Qu’avez-vous acheté ? Écris ta liste, ou colle ton ticket.');
  }
  function verifier(vus, inconnus, lu) {
    var choisis = {}; vus.forEach(function (k) { choisis[k] = 1; });
    function puce(k) { return '<button type="button" data-k="' + k + '" aria-pressed="' + !!choisis[k] + '">' + image(k) + '<span>' + A[k][0] + '</span></button>'; }
    var autres = Object.keys(A).filter(function (k) { return !choisis[k]; });
    page('verifier', 'Mes courses', '<h1>' + (vus.length ? 'J’ai lu ceci. Est-ce juste ?' : lu ? 'Je n’ai rien reconnu. Choisis dans les images.' : 'Touche ce que vous avez.') + '</h1>' + (vus.length ? '<p>Je peux me tromper : touche une image pour l’enlever.</p><div class="puces">' + vus.map(puce).join('') + '</div>' : '') +
      (inconnus.length ? '<details><summary>Lignes que je n’ai pas comprises : ' + inconnus.length + '</summary><p translate="no">' + inconnus.map(esc).join('<br>') + '</p></details>' : '') +
      '<div class="boutons"><button type="button" class="gros un" id="ranger">Ranger tout ça</button></div>' + (vus.length ? '<h2>Il manque quelque chose ?</h2>' : '') + '<div class="puces">' + autres.map(puce).join('') + '</div>' + (vus.length ? '' : '<div class="boutons"><button type="button" class="gros un" id="ranger2">Ranger tout ça</button></div>'), courses);
    clic('[data-k]', function (b) { var k = b.dataset.k; choisis[k] = !choisis[k]; b.setAttribute('aria-pressed', !!choisis[k]); });
    function ranger() { var n = 0; Object.keys(choisis).forEach(function (k) { if (choisis[k]) { n++; if (!liste.some(function (x) { return x.k === k; })) liste.push({ k: k, j: Date.now(), t: '', d: '' }); } }); if (n) { brouillon = ''; garder(); frigo(); } else { dire('Touche d’abord une image.'); } }
    clic('#ranger, #ranger2', ranger); dire(vus.length ? 'J’ai lu ceci. Est-ce juste ?' : lu ? 'Je n’ai rien reconnu. Choisis dans les images.' : 'Touche ce que vous avez.');
  }

  function frigo() {
    var L = trie();
    page('frigo', 'Mon frigo', !L.length ? '<h1>Ton frigo est vide ici.</h1><p>Commence par tes courses.</p><div class="boutons"><button type="button" class="gros un" id="courses">Mes courses</button></div>' :
      '<h1>À manger d’abord : en haut</h1><div class="boutons"><button type="button" class="gros un" id="recettes">Que cuisiner ?</button><button type="button" class="gros" id="courses">Ajouter</button></div><div class="liste">' + L.map(function (o) { var a = A[o.x.k]; return '<div class="ligne ' + o.e.c + '"><div class="haut">' + image(o.x.k) + '<span><b>' + a[0] + '</b><span>' + o.e.t + '</span></span></div><div class="actes">' + (typeof a[3] === 'number' ? '' : '<button type="button" data-date="' + o.x.k + '">' + (o.x.d ? 'Changer la date' : 'Écrire la date') + '</button>') + (o.e.c === 'non' ? '<button type="button" data-fini="' + o.x.k + '"><span>Un grand l’a jeté</span></button>' : '<button type="button" data-fini="' + o.x.k + '"><span>C’est mangé</span></button>') + '</div></div>'; }).join('') + '</div>', accueil);
    clic('#courses', courses); clic('#recettes', recettes); clic('[data-date]', function (b) { date(b.dataset.date); }); clic('[data-fini]', function (b) { liste = liste.filter(function (x) { return x.k !== b.dataset.fini; }); garder(); var h = P.scrollTop; frigo(); P.scrollTop = h; });
    dire(L.length ? 'À manger d’abord : ' + A[L[0].x.k][0] + '. ' + L[0].e.t : 'Ton frigo est vide ici. Commence par tes courses.');
  }
  function date(k) {
    var x = liste.filter(function (y) { return y.k === k; })[0]; if (!x) { frigo(); return; } var t = x.t;
    page('date', A[k][0], '<h1>Cherche la date sur le paquet</h1><p>Quels mots vois-tu à côté ?</p><div class="reps"><button type="button" data-t="jusqu">« À consommer jusqu’au… »</button><button type="button" data-t="avant">« À consommer de préférence avant… »</button></div><div class="dates"><label><span>La date écrite</span><input type="date" id="jour" value="' + x.d + '"></label></div><p class="garde" id="mot" hidden></p><div class="boutons"><button type="button" class="gros un" id="garder">Garder cette date</button></div>', frigo);
    function voir() { clicable(); $('#mot').hidden = !t; $('#mot').textContent = propre(t === 'jusqu' ? 'C’est pour la santé : après cette date, on ne le mange plus.' : 'C’est pour le goût : après cette date, il est peut-être un peu moins bon.'); }
    function clicable() { [].forEach.call(P.querySelectorAll('[data-t]'), function (b) { b.setAttribute('aria-pressed', b.dataset.t === t); }); } if (t) voir(); else clicable();
    clic('[data-t]', function (b) { t = b.dataset.t; voir(); dire($('#mot').textContent); });
    clic('#garder', function () { var v = $('#jour').value; if (!t || !v) { $('#mot').hidden = false; $('#mot').textContent = !t ? 'Touche d’abord les mots du paquet.' : 'Choisis d’abord la date.'; dire($('#mot').textContent); return; } x.t = t; x.d = v; garder(); frigo(); });
    dire('Cherche la date sur le paquet. Quels mots vois-tu à côté ?');
  }

  function recettes() {
    var L = trie(), ai = L.filter(function (o) { return o.e.c !== 'non'; }).map(function (o) { return o.x.k; }), pr = L.filter(function (o) { return o.e.presse && o.e.c !== 'non'; }).map(function (o) { return o.x.k; }), R = F.recettes(ai, pr, memo.sans, true).slice(0, 12);
    page('recettes', 'Mes recettes', '<h1>' + (R.length ? 'Voici ce que tu peux cuisiner' : 'Il me faut un peu plus de choses') + '</h1>' + (R.length ? '' : '<p>Ajoute vos courses, et je cherche des recettes.</p><div class="boutons"><button type="button" class="gros un" id="courses">Mes courses</button></div>') +
      '<div class="recettes">' + R.map(function (o, n) { var s = o.prend.filter(function (p) { return pr.indexOf(p[0]) >= 0; }).map(function (p) { return A[p[0]][0]; }); return '<button type="button" data-n="' + n + '"><b>' + o.r.n + '</b><span>' + (o.r.feu ? 'Avec un grand, {n} minutes' : 'Sans feu, {n} minutes').replace('{n}', o.r.t) + '</span>' + (s.length ? '<em class="sauve">À manger vite : ' + s.map(function (y) { return '<span>' + y + '</span>'; }).join(', ') + '</em>' : '') + (o.manque.length ? '<em class="manque">Il manque : <span>' + A[o.manque[0][0]][0] + '</span></em>' : '') + '</button>'; }).join('') + '</div>' +
      '<h2>Une allergie dans la famille ?</h2><div class="puces">' + F.ALLERGIES.map(function (a) { return '<button type="button" data-al="' + a[0] + '" aria-pressed="' + (memo.sans.indexOf(a[0]) >= 0) + '"><span>' + a[1] + '</span></button>'; }).join('') + '</div><p>J’enlève les recettes qui en contiennent. Un grand relit toujours les paquets : je ne connais pas tout ce qu’il y a dedans.</p>', accueil);
    clic('#courses', courses); clic('[data-n]', function (b) { recette(R[+b.dataset.n], pr); }); clic('[data-al]', function (b) { var a = b.dataset.al, i = memo.sans.indexOf(a); if (i < 0) memo.sans.push(a); else memo.sans.splice(i, 1); garder(); var h = P.scrollTop; recettes(); P.scrollTop = h; });
    dire(R.length ? 'Voici ce que tu peux cuisiner. ' + R[0].r.n + ' ?' : 'Il me faut un peu plus de choses. Ajoute vos courses.');
  }
  function nombre(v) { v = Math.round(v * 100) / 100; var e = Math.floor(v), f = Math.round((v - e) * 100), s = { 25: '¼', 50: '½', 75: '¾' }[f]; return s ? (e || '') + s : String(Math.ceil(v)); }
  function recette(o, pr) {
    var r = o.r, tout = o.prend.concat(o.manque);
    function doses() { return tout.map(function (p) { var a = p[1], q = a[1], u = a[2], un = u && !/^(g|ml)$/.test(u); return '<li>' + image(p[0]) + '<span>' + A[p[0]][0] + (o.manque.indexOf(p) >= 0 ? '<br><small>à acheter</small>' : '') + (q && age >= 7 && memo.n > 1 && !un ? '<br><small translate="no">' + nombre(q) + (u ? ' ' + u : '') + ' × ' + memo.n + '</small>' : '') + '</span><strong>' + (q ? '<span translate="no">' + nombre(q * memo.n) + (un ? '' : u ? ' ' + u : '') + '</span>' + (un ? ' <span>' + u + '</span>' : '') : 'un peu') + '</strong></li>'; }).join(''); }
    page('recette', r.n, '<div class="combien"><span>Pour combien ?</span><button type="button" id="moins" aria-label="Une personne de moins">−</button><output id="n">' + memo.n + '</output><button type="button" id="plus" aria-label="Une personne de plus">+</button></div><ul class="doses" id="doses">' + doses() + '</ul><p class="garde">Lave tes mains.' + (r.feu ? ' Le feu, le four et le couteau, c’est avec un grand.' : ' Le couteau et le mixeur, c’est avec un grand.') + '</p><h2>On cuisine !</h2><ol class="etapes">' + r.e.map(function (e) { return '<li><span>' + e + '</span></li>'; }).join('') + '</ol><h2>Pourquoi ça marche ?</h2><p>' + r.w + '</p><div class="boutons"><button type="button" class="gros un" id="fait">On l’a mangé !</button></div>', recettes);
    function change(d) { memo.n = Math.max(1, Math.min(12, memo.n + d)); garder(); $('#n').textContent = memo.n; $('#doses').innerHTML = propre(doses()); } clic('#moins', function () { change(-1); }); clic('#plus', function () { change(1); });
    clic('#fait', function () { fini(o); }); dire(r.n + '. Pour combien de personnes ?');
  }
  function fini(o) {
    var L = o.prend.map(function (p) { return p[0]; }), parti = {};
    page('fini', 'Bon appétit !', '<h1>Qu’avez-vous fini ?</h1><p>Touche ce qu’il ne reste plus.</p><div class="puces">' + L.map(function (k) { return '<button type="button" data-k="' + k + '" aria-pressed="false">' + image(k) + '<span>' + A[k][0] + '</span></button>'; }).join('') + '</div><p class="astuce">Il reste du plat ? Au frigo avant 2 heures, et on le mange dans les 3 jours.</p><div class="boutons"><button type="button" class="gros un" id="ok">C’est noté</button></div>', frigo);
    clic('[data-k]', function (b) { parti[b.dataset.k] = !parti[b.dataset.k]; b.setAttribute('aria-pressed', parti[b.dataset.k]); }); clic('#ok', function () { liste = liste.filter(function (x) { return !parti[x.k]; }); garder(); accueil(); }); dire('Bon appétit ! Touche ce qu’il ne reste plus.');
  }

  function quiz(n) {
    var q = F.QUESTIONS[n], ordre = [0, 1, 2].map(function (k) { return (k + n) % 3; }), rate = 0;
    page('quiz', 'Les deux dates', '<p class="phrase">' + q.q + '</p><div class="reps">' + ordre.map(function (k) { return '<button type="button" data-r="' + k + '">' + q.r[k] + '</button>'; }).join('') + '</div><div id="suite" hidden><p class="garde">' + q.e + '</p><div class="boutons"><button type="button" class="gros un" id="apres">' + (n + 1 < F.QUESTIONS.length ? 'La suite' : 'Voir mon frigo') + '</button></div></div>', accueil);
    clic('[data-r]', function (b) { if (!$('#suite').hidden) return; if (+b.dataset.r) { if (!rate && JR && JR.resultat) JR.resultat(false); rate++; b.classList.add('rate'); b.disabled = true; dire('Pas tout à fait. Essaie encore.'); return; } b.classList.add('juste'); $('#suite').hidden = false; if (!rate && !memo.quiz[n] && JR && JR.resultat) JR.resultat(true); memo.quiz[n] = 1; garder(); $('#suite').scrollIntoView({ block: 'nearest' }); dire('Oui ! ' + q.e); });
    clic('#apres', function () { if (n + 1 < F.QUESTIONS.length) quiz(n + 1); else frigo(); }); dire(q.q);
  }

  $('#maison').addEventListener('click', function () { if (retour) retour(); }); $('#reecouter').addEventListener('click', function () { var m = memo.muet; memo.muet = false; dire(dernier); memo.muet = m; });
  function son() { $('#son').setAttribute('aria-pressed', memo.muet); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre la voix' : 'Couper la voix'); } $('#son').addEventListener('click', function () { memo.muet = !memo.muet; garder(); son(); if (memo.muet) taire(); else dire(dernier); }); son();
  window.Gardien = { etat: etat, liste: function () { return liste; } }; accueil();
})();
