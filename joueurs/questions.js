/* « J'ai une question ! » : l'enfant écrit ou dessine ce qu'il se demande ; un jeu du site en parle peut-être, sinon on le dit et on cherche ensemble ; quand il a trouvé, il le note. */
(function () {
  'use strict';
  var J = window.Joueurs, C = window.Carnet, $ = function (i) { return document.getElementById(i); }, m = /[?&]jeu=(jeu-[\w-]+)\b/.exec(location.search), jeu = m ? m[1] : '', dit = '', aLui = false, vue = 'cherche', traits = [], trait = null, couleur = 0, ouvert = false;
  function creer(t, x, c) { var e = document.createElement(t); if (x) e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, f, c) { var b = creer('button', x, c); b.type = 'button'; b.onclick = f; return b; }
  function typo(t) { return t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function dire(t, sien) { dit = t; aLui = sien; try { var s = window.speechSynthesis; if (!s) return; s.cancel(); var u = new SpeechSynthesisUtterance(t), l = sien ? VOIX : 'fr-FR', v = s.getVoices().filter(function (x) { return x.lang.slice(0, 2) === l.slice(0, 2); }); u.lang = l; u.rate = .95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ } }
  /* ce que l'enfant écrit est dans sa langue : les débuts de question et la dictée aussi. Le reste de la page est en français, traduit par langues.js. */
  var LG = J && J.langue ? J.langue() : 'fr', VOIX = LG === 'en' ? 'en-GB' : LG === 'fr' ? 'fr-FR' : LG, DEBUTS = ['Pourquoi', 'Comment', 'Qu’est-ce que', 'Qui', 'Où', 'Quand', 'Combien'], LEURS = /^(Pourquoi|Comment|Qu’est-ce que|Qui|Où|Quand|Combien|Why|How many|How|What is|Who|Where|When)(?=[\s?…]|$)[\s?…]*/;
  function enLangue(t) { return window.Langues && Langues.t ? Langues.t(t) : t; }
  function fin(t) { return t + (LG === 'fr' ? ' ?' : '?'); }
  function deLui(e) { e.setAttribute('translate', 'no'); return e; }
  function nomJeu(j) { var n = window.LiensJeux && LiensJeux.noms[j]; return n || j.replace(/^jeu-/, ''); }
  window.addEventListener('pagehide', function () { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } });
  if (jeu) { $('retour').href = '../' + jeu + '/'; $('retour').textContent = '← Le jeu'; }
  $('ecoute').onclick = function () { dire(dit || $('invite').textContent, aLui); };
  if (!J || !J.possible) { $('message').textContent = 'Ce navigateur refuse de garder les parties : le carnet ne peut rien retenir ici.'; $('message').hidden = false; return; }
  if (!J.actif()) { $('message').textContent = 'Le carnet est à toi : choisis d’abord qui joue. '; var a = creer('a', 'Qui joue ?', 'bouton fort'); a.href = './'; $('message').appendChild(a); $('message').hidden = false; return; }
  $('carnet').hidden = false; var INVITE = $('invite').textContent;

  /* poser */
  DEBUTS.forEach(function (d) { $('debuts').appendChild(bouton(d, function () { var t = $('texte'), r = t.value.replace(LEURS, ''); t.value = enLangue(d) + ' ' + r; t.focus(); t.setSelectionRange(t.value.length, t.value.length); dire(d + '…'); })); });
  var cv = $('dessin'), c = cv.getContext('2d');
  function refaire() { c.clearRect(0, 0, 800, 600); c.lineCap = c.lineJoin = 'round'; c.lineWidth = 18; traits.concat(trait ? [trait] : []).forEach(function (t) { c.strokeStyle = C.COULEURS[t[0]]; c.beginPath(); c.moveTo(t[1] * 2, t[2] * 2); for (var i = 3; i < t.length; i += 2) c.lineTo(t[i] * 2, t[i + 1] * 2); if (t.length < 5) c.lineTo(t[1] * 2 + .1, t[2] * 2); c.stroke(); }); }
  function point(e) { var r = cv.getBoundingClientRect(), b = 3; return [Math.round((e.clientX - r.left - b) / (r.width - 2 * b) * 400), Math.round((e.clientY - r.top - b) / (r.height - 2 * b) * 300)].map(function (v, i) { return Math.max(0, Math.min(i ? 300 : 400, v)); }); }
  function reste() { return C.POINTS - traits.reduce(function (s, t) { return s + t.length; }, 0) - (trait ? trait.length : 0); }
  cv.onpointerdown = function (e) { if (trait || reste() < 10) return; cv.setPointerCapture(e.pointerId); trait = [couleur].concat(point(e)); trait.p = e.pointerId; refaire(); };
  cv.onpointermove = function (e) { if (!trait || trait.p !== e.pointerId || reste() < 3) return; var q = point(e), n = trait.length; if (Math.hypot(q[0] - trait[n - 2], q[1] - trait[n - 1]) < 4) return; trait.push(q[0], q[1]); refaire(); };
  cv.onpointerup = cv.onpointercancel = function (e) { if (!trait || trait.p !== e.pointerId) return; traits.push(trait.slice()); trait = null; refaire(); };
  var NOMS = ['bleu nuit', 'rouge', 'bleu', 'vert', 'jaune', 'marron']; C.COULEURS.forEach(function (x, i) { var b = bouton('', function () { couleur = i; [].forEach.call(document.querySelectorAll('.couleur'), function (y, k) { y.setAttribute('aria-pressed', String(k === i)); }); }, 'couleur'); b.style.background = x; b.setAttribute('aria-label', 'Crayon ' + NOMS[i]); b.setAttribute('aria-pressed', String(!i)); $('crayons').appendChild(b); });
  $('crayons').appendChild(bouton('Annuler', function () { traits.pop(); refaire(); }));
  $('dessiner').onclick = function () { ouvert = !ouvert; $('feuille').hidden = !ouvert; this.textContent = ouvert ? 'Fermer le dessin' : 'La dessiner'; if (!ouvert) traits = []; refaire(); if (ouvert) cv.scrollIntoView({ block: 'center' }); };
  /* la dictée du navigateur peut passer par un service extérieur : seulement si un parent l'a permise */
  var R = window.SpeechRecognition || window.webkitSpeechRecognition, rec = null;
  if (R && C.dictee()) { INVITE = $('invite').textContent = 'Dis-la, écris-la ou dessine-la. Il n’y a pas de mauvaise question.'; $('dicter').hidden = false; $('dicter').onclick = function () {
    if (rec) { rec.stop(); return; } try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } rec = new R(); rec.lang = VOIX; $('dicter').classList.add('la'); var avant = $('texte').value;
    rec.onresult = function (e) { $('texte').value = ((avant ? avant + ' ' : '') + e.results[0][0].transcript).slice(0, 240); }; rec.onerror = function () { $('invite').textContent = 'Je n’ai pas entendu. Essaie encore, ou écris-la.'; }; rec.onend = function () { rec = null; $('dicter').classList.remove('la'); }; try { rec.start(); } catch (e) { rec = null; $('dicter').classList.remove('la'); }
  }; }
  function liens(z, t) { var l = C.pistes(t).filter(function (p) { return !p.a.indexOf(jeu + '/') && jeu ? /\.html/.test(p.a) : true; }); if (!l.length) return 0; var r = creer('div', '', 'rang'); l.forEach(function (p) { var b = creer('a', p.n, 'bouton'); b.href = '../' + p.a; r.appendChild(b); }); z.appendChild(r); return l.length; }
  $('poser').onsubmit = function (e) {
    e.preventDefault(); var t = $('texte').value.trim(); if (t && !t.replace(LEURS, '')) t = traits.length ? fin(t) : ''; if (t && !/[?!.…]$/.test(t)) t = fin(t);
    if (!t && !traits.length) { var i = 'Écris ta question, ou dessine-la.'; $('invite').textContent = i; dire(i); return; }
    var q = C.poser({ t: t, d: traits, j: jeu }), z = $('note'); z.textContent = ''; z.hidden = false; if (!q) { z.textContent = 'Il n’y a plus de place sur cet appareil : la question n’est pas gardée.'; return; }
    z.appendChild(creer('h2', typo('Belle question ! Elle est dans ton carnet.'))); var p = creer('p'); z.appendChild(p); var n = liens(z, q.t); p.textContent = n ? 'On en parle peut-être ici :' : 'Je ne sais pas encore. Cherchons ! Demande à un grand, regarde dans un livre, ou essaie pour voir. Quand tu as trouvé, note-le ici.'; dire('Belle question ! ' + p.textContent);
    $('texte').value = ''; $('invite').textContent = INVITE; traits = []; ouvert = false; $('feuille').hidden = true; $('dessiner').textContent = 'La dessiner'; refaire(); vue = 'cherche'; montrer(); z.scrollIntoView({ block: 'nearest' });
  };

  /* le carnet */
  function jour(t) { return t ? new Date(t).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }) : ''; }
  function montrer() {
    var l = C.liste(), a = l.filter(function (q) { return !q.tr; }), b = l.filter(function (q) { return q.tr; }), o = $('onglets'), z = $('liste'); o.textContent = z.textContent = ''; o.hidden = !l.length;
    [['cherche', 'Je me demande', a], ['trouve', 'J’ai trouvé', b]].forEach(function (x) { var k = bouton(x[1] + ' (' + x[2].length + ')', function () { vue = x[0]; $('note').hidden = true; montrer(); }); k.dataset.vue = x[0]; k.setAttribute('aria-pressed', String(vue === x[0])); o.appendChild(k); });
    (vue === 'cherche' ? a : b).forEach(function (q) { z.appendChild(une(q)); }); if (l.length && !z.childNodes.length) z.appendChild(creer('p', vue === 'cherche' ? 'Tu as trouvé toutes tes réponses. Une nouvelle question ?' : 'Quand tu trouves une réponse, elle vient ici.', 'carte'));
  }
  function une(q) {
    var z = creer('article', '', 'uneQ'), r = creer('div', '', 'rang'); if (q.t) z.appendChild(deLui(creer('h2', typo(q.t)))); if (q.d.length) { var s = creer('div', '', 'dess'); s.innerHTML = C.svg(q.d); z.appendChild(s); }
    z.appendChild(creer('small', 'Le ' + jour(q.le) + (q.j ? ', dans « ' + nomJeu(q.j) + ' »' : '').replace(/« /, '«\u00a0').replace(/ »/, '\u00a0»'))); if (q.tr) { var ou = q.ou ? ' (' + C.OU[q.ou] + ')' : '', rep = creer('p', q.r ? '' : 'J’ai trouvé' + ou, 'reponse'); if (q.r) { rep.appendChild(deLui(creer('span', typo(q.r)))); if (ou) rep.appendChild(document.createTextNode(ou)); } z.appendChild(rep); }
    if (!q.tr) liens(z, q.t); if (z.lastChild.className === 'rang') z.lastChild.style.marginBottom = '10px';
    if (q.t) r.appendChild(bouton('Écouter', function () { dire(q.t + (q.r ? ' ' + q.r : ''), true); })); r.appendChild(bouton(q.tr ? 'Changer ma réponse' : 'J’ai trouvé !', function () { z.replaceChild(repondre(q), r); }, q.tr ? '' : 'trouve'));
    r.appendChild(bouton('Enlever', function () { if (!C.oter(q.i)) return; montrer(); var n = $('note'); n.textContent = 'La question est enlevée. '; n.hidden = false; n.appendChild(bouton('La remettre', function () { C.remettre(q); n.hidden = true; montrer(); })); n.scrollIntoView({ block: 'nearest' }); }, 'leger')); z.appendChild(r); return z;
  }
  function repondre(q) {
    var f = creer('form'), t = creer('textarea'), o = creer('div', '', 'ou'), ou = q.ou; t.rows = 2; t.maxLength = 400; t.value = q.r; t.placeholder = 'Ce que j’ai trouvé…'; t.setAttribute('aria-label', 'Ma réponse');
    Object.keys(C.OU).forEach(function (k) { var b = bouton(C.OU[k].replace(/^./, function (x) { return x.toUpperCase(); }), function () { ou = k; [].forEach.call(o.children, function (x) { x.setAttribute('aria-pressed', String(x === b)); }); }); b.setAttribute('aria-pressed', String(k === ou)); o.appendChild(b); });
    f.appendChild(t); f.appendChild(creer('span', 'Comment as-tu trouvé ?'.replace(' ?', '\u00a0?'))); f.appendChild(o); var r = creer('div', '', 'rang'), g = creer('button', 'Je garde ma réponse', 'fort'); r.appendChild(g); r.appendChild(bouton('Pas encore', montrer)); f.appendChild(r);
    f.onsubmit = function (e) { e.preventDefault(); if (!C.trouver(q.i, t.value, ou)) { t.focus(); dire('Écris ce que tu as trouvé, ou touche comment.'); return; } vue = 'trouve'; $('note').hidden = true; montrer(); dire('Bravo, tu as cherché et tu as trouvé !'); }; return f;
  }
  montrer(); dit = $('invite').textContent; if (J.difficulte && J.difficulte() < 6.5) dire(dit);
})();
