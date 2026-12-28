/* La carte des idées : la carte (les cases et leurs liens) et l'écran d'une case (dessin à manipuler, idée, question, avant, après, texte officiel, jeux).
 * Gardé dans « notions-v1 » : { vus: { case: 1 }, muet }. Une case de l'université n'est pas un exercice : une erreur ici ne change pas le niveau de l'enfant. */
(function () {
  'use strict';
  var CLE = 'notions-v1', N = window.Notions, $ = function (s) { return document.querySelector(s); }, NIV = {}, CASES = {}, ici = null, memo = { vus: {}, muet: false };
  N.niveaux.forEach(function (n, i) { NIV[n[0]] = { nom: n[1], ton: n[2], rang: i }; }); var notion = N.notions[0]; N.notions.forEach(function (n) { n.cases.forEach(function (c) { CASES[c.id] = c; c.apres = []; c.cousines = []; c.notion = n; }); }); N.notions.forEach(function (n) { n.cases.forEach(function (c) { (c.pareil || []).forEach(function (q) { c.cousines.push(q); CASES[q[0]].cousines.push([c.id, q[1]]); }); }); }); N.notions.forEach(function (n) { n.cases.forEach(function (c) { c.avant.forEach(function (a) { CASES[a].apres.push(c.id); }); }); });
  try { var lu = JSON.parse(localStorage.getItem(CLE)); if (lu && lu.vus && typeof lu.vus === 'object') Object.keys(lu.vus).forEach(function (k) { if (CASES[k]) memo.vus[k] = 1; }); if (lu) { memo.muet = !!lu.muet; memo.balades = Entree.relire(lu.balades); if (/^[012]$/.test(lu.monde)) memo.monde = String(lu.monde); N.notions.forEach(function (n) { if (n.id === lu.notion) { memo.notion = n.id; notion = n; } }); } } catch (e) { /* mémoire refusée ou abîmée */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }
  function el(t, x, c) { var e = document.createElement(t); if (x !== undefined) e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, c, f) { var b = el('button', x, c); b.type = 'button'; b.onclick = f; return b; }
  function propre(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/ ([+−=×]) /g, '\u00a0$1 ').replace(/(\d) (?=\d{3}|Hz|%|cm|m\b)/g, '$1\u00a0'); }
  function dire(t) { if (!memo.muet) Planche.dire(t); }

  // pour les petits, le résultat se dit aussi ; la découverte passe avant (essaie, ou une balade)
  var trouvee = false; Planche.fini = function (t, parle) { if (trouvee) { trouvee = false; return; } if (ici ? !NIV[ici.niv].ton : parle && E.cherche()) dire(t); };

  /* ---------- la carte ---------- */
  function presenter() { if (!$('#monde').hidden || !$('#balade').hidden) { E.redire(); return; } dire(notion.nom + '. ' + notion.intro + ' Touche une idée.'); }      // qui ne lit pas encore entend ce qu'il a touché
  // « du CE1 au lycée » : du premier au dernier niveau de l'idée
  function etendue(n) { var r = n.cases.map(function (c) { return NIV[c.niv].rang; }), k = Object.keys(NIV), a = k.filter(function (x) { return NIV[x].rang === Math.min.apply(null, r); })[0], b = k.filter(function (x) { return NIV[x].rang === Math.max.apply(null, r); })[0]; return { mat: 'de la maternelle', cp: 'du CP', ce: 'du CE1', cm: 'du CM1', col: 'du collège', lyc: 'du lycée', sup: 'de l’université' }[a] + ' ' + { mat: 'à la maternelle', cp: 'au CP', ce: 'au CE2', cm: 'au CM2', col: 'au collège', lyc: 'au lycée', sup: 'à l’université' }[b]; }
  var retour = 0, C = window.CarteIdees({ N: N, cases: CASES, vu: function (id) { return memo.vus[id] === 1; }, ouvrir: ouvrir, propre: propre, etendue: etendue, choisir: function (n) { notion = n; memo.notion = n.id; garder(); retour = 0; carte(); presenter(); } });
  // l'entrée : trois mondes de questions et leurs balades (entree.js) ; la grande carte est derrière un bouton, et par l'adresse #carte
  function montrer(q) { ['monde', 'balade', 'carte', 'case'].forEach(function (x) { $('#' + x).hidden = x !== q; }); $('#plan').hidden = q === 'monde'; $('#plan span').textContent = q === 'carte' ? 'Les questions' : 'La carte'; $('#retour').hidden = q === 'balade'; }
  var E = window.Entree({ N: N, cases: CASES, memo: memo, garder: garder, dire: dire, propre: propre, astre: C.astre, montrer: montrer, ouvrir: ouvrir, grande: function () { retour = 0; carte(); presenter(); } });
  function monde() { Planche.arreter(); ici = null; if (location.hash) history.replaceState(null, '', location.pathname + location.search); E.monde(); }
  function carte() {
    var de = ici; Planche.arreter(); ici = null; document.body.dataset.ton = 'carte'; montrer('carte'); history.replaceState(null, '', '#carte');
    C.peindre(notion); window.scrollTo(0, retour); if (de) C.montrer(de.id);
  }

  /* ---------- une case ---------- */
  // la carte se montre avant que les grands dessins soient tous arrivés : une idée touchée très tôt les attend
  function pret(c) { return document.readyState !== 'loading' || !!(window.NotionsParents && window.DessinsNotions && DessinsNotions[c.dessin]); }
  function ouvrir(id) {
    var c = CASES[id]; if (!c) return; if (!pret(c)) { document.addEventListener('DOMContentLoaded', function () { ouvrir(id); }, { once: true }); return; } if (!ici) retour = window.scrollY; Planche.arreter(); ici = c; notion = c.notion; var v = NIV[c.niv]; document.body.dataset.ton = v.ton; E.quitter(); montrer('case'); history.replaceState(null, '', '#' + id); $('#niveau').textContent = notion.nom + ' · ' + v.nom; $('#nom').textContent = propre(c.nom); $('#embleme').innerHTML = C.astre(id).innerHTML; C.etapes(c); $('#idee').textContent = propre(c.idee); $('#plus').textContent = propre(c.plus); trouvee = false; Planche.bouge = null; $('#sais').textContent = propre(window.NotionsParents[id][0]); $('#parents p').textContent = propre(window.NotionsParents[id][1]); $('#parents').open = false;
    Planche.poser(c.dessin); quiz(c, 0); maison(c); histoire(c); vrai(c); liens('#avant', c.avant, 'L’idée vient de là'); liens('#apres', c.apres, 'On la revoit plus loin'); pareil(c);
    var o = $('#officiel'); o.textContent = ''; if (c.officiel) { o.appendChild(el('b', 'Au programme : ')); o.appendChild(document.createTextNode('« ' + c.officiel[0].replace(/^- /, '').replace(/\.$/, '') + ' ». ' + c.officiel[1] + '.' + (c.officiel[2] ? ' En français : ' + c.officiel[2] + '.' : '') + (c.extrait ? ' Ces mots viennent d’un extrait : le texte entier reste à relire.' : ''))); } else if (c.relire) { o.appendChild(el('b', 'Au programme, à relire dans le texte officiel : ')); o.appendChild(document.createTextNode(c.relire)); } else if (c.audela) o.textContent = 'Une idée pour la culture : nous n’avons pas cherché sa ligne dans les programmes.'; else o.textContent = v.rang <= NIV.cm.rang ? 'Cette étape n’est pas une ligne du programme : elle prépare les suivantes.' : 'Le texte officiel de cette étape n’a pas encore été relu ligne par ligne.';
    var j = $('#jeux'); j.innerHTML = ''; if (c.jeux.length) { j.appendChild(el('h3', 'Jouer avec cette idée')); c.jeux.forEach(function (g) { var a = el('a', g[1], 'btn clair'); a.href = '../' + g[0]; j.appendChild(a); }); } window.scrollTo(0, 0); essayer(c); redire();
  }
  // d'abord les mains : une question et un geste ; l'idée et le reste de la page viennent avec la découverte, ou avec le bouton (rien n'est fermé)
  function essayer(c) {
    var z = $('#essai'), vu = {}, oui = !!c.essaie && !memo.vus[c.id]; $('#case').classList.toggle('cherche', oui); z.hidden = !oui; if (!oui) return; z.querySelector('p').innerHTML = propre(c.essaie[0]).replace(/\S+-\S+/g, '<span>$&</span>'); z.querySelector('p + p').textContent = propre(c.essaie[1]);
    function montrerIdee(seul) { Planche.bouge = null; z.hidden = true; $('#case').classList.remove('cherche'); var d = document.querySelector('.planche'); if (window.innerHeight > window.innerWidth) window.scrollTo(0, Math.max(0, d.getBoundingClientRect().top + window.scrollY - 76)); else if (d.getBoundingClientRect().top < 0) d.scrollIntoView(); trouvee = seul; dire(c.idee); }
    z.querySelector('button').onclick = function () { montrerIdee(false); }; c.essaie[2](Planche.etat(), '', vu); Planche.bouge = function (e, dit) { if (c.essaie[2](e, dit, vu)) montrerIdee(true); };
  }
  function redire() { dire($('#case').classList.contains('cherche') ? ici.essaie[0] + ' ' + ici.essaie[1] : ici.idee); }
  /* l'histoire derrière une idée, courte ou longue selon le niveau du joueur (sans joueur : selon l'étape) ; et l'essai à faire pour de vrai */
  function longue(c) { var d = null; try { d = window.Joueurs && Joueurs.difficulte(); } catch (e) { /* pas de joueur */ } return d ? d >= 8.5 : NIV[c.niv].rang >= NIV.cm.rang; }
  // si l'histoire a une question (devine), elle se pose d'abord : toutes les réponses ouvrent le récit, aucune n'est une faute
  function histoire(c) {
    var z = $('#histoire'), h = c.histoire, d = h && h.devine, q = $('#devine'), r = $('#recit'), w = $('#doute'), b = z.querySelector('button'); z.hidden = !h; z.open = false; if (!h) return; var t = h[longue(c) ? 'long' : 'court'], doute = h.doute ? 'Ce que l’on ne sait pas bien : ' + h.doute : '';
    z.querySelector('summary').textContent = (h.legende ? 'Une légende : ' : 'Une histoire vraie : ') + propre(h.titre.charAt(0).toLowerCase() + h.titre.slice(1)); r.textContent = propre(t); w.textContent = propre(doute);
    function montrer(oui) { q.hidden = oui; r.hidden = w.hidden = !oui; b.textContent = oui ? '🔊 Écouter l’histoire' : '🔊 Écouter la question'; b.onclick = function () { Planche.dire(oui ? h.titre + '. ' + t + ' ' + doute : d[0] + ' ' + d[1].join(' ? Ou : ') + ' ?'); }; }
    if (d) { var g = q.querySelector('.choix'); q.querySelector('p').textContent = propre(d[0]); g.innerHTML = ''; d[1].forEach(function (x) { g.appendChild(bouton(propre(x), 'btn clair', function () { montrer(true); r.tabIndex = -1; r.focus({ preventScroll: true }); if (!NIV[c.niv].ton) dire(t); })); }); } montrer(!d);
  }
  // une chose de la vraie vie, puis l'essai à faire à la maison et ce que l'on raconte aux parents
  function maison(c) { var v = $('#vie'), z = $('#maison'), m = c.maison; v.hidden = !c.vie; v.textContent = c.vie ? propre('Dans la vraie vie. ' + c.vie) : ''; z.hidden = !m; if (!m) return; $('#faire').textContent = propre(m[0]); $('#raconter').textContent = propre('À raconter ce soir : « ' + m[1] + ' »'); z.querySelector('button').onclick = function () { Planche.dire('À faire à la maison. ' + m[0] + ' À raconter ce soir : ' + m[1]); }; }
  function vrai(c) { var z = $('#vrai'); z.innerHTML = ''; z.hidden = !c.vrai; if (!c.vrai) return; z.appendChild(el('h3', 'À faire en vrai')); c.vrai.forEach(function (g) { var a = el('a', propre(g[1]), 'btn'); a.href = '../' + g[0]; z.appendChild(a); }); }
  // une idée d'ailleurs qui marche de la même façon : la raison est écrite sous son nom
  function pareil(c) { liens('#pareil', c.cousines.map(function (q) { return q[0]; }), 'Ça ressemble à'); $('#pareil').querySelectorAll('.saut').forEach(function (b, i) { b.appendChild(el('span', propre(c.cousines[i][1]), 'raison')); }); }
  function liens(ou, l, titre) { var z = $(ou); z.innerHTML = ''; z.hidden = !l.length; if (!l.length) return; z.appendChild(el('h3', titre)); l.forEach(function (i) { var b = bouton('', 'saut', function () { ouvrir(i); }); b.dataset.vers = i; if (memo.vus[i]) b.classList.add('vu'); b.appendChild(C.astre(i)); b.appendChild(el('small', (CASES[i].notion === notion ? '' : CASES[i].notion.nom + ' · ') + NIV[CASES[i].niv].nom)); b.appendChild(el('b', propre(CASES[i].nom))); z.appendChild(b); }); }
  // la première question compte (l'idée est « trouvée ») ; les autres viennent après elle, pour réfléchir encore, sans rien rapporter de plus
  function quiz(c, rang) {
    var z = $('#quiz'), q = rang ? c.encore[rang - 1] : c.quiz, suite = (c.encore || []).length > rang, o = [1, 2, 3].sort(function () { return Math.random() - 0.5; }), r = el('p', '', 'explique'); z.innerHTML = ''; z.className = ''; z.appendChild(el('h3', rang ? 'Pour réfléchir encore' : memo.vus[c.id] ? 'Trouvé ✓' : 'À toi')); z.appendChild(el('p', propre(q[0]))); if (!NIV[c.niv].ton) { var lire = bouton('🔊 Écouter la question', 'btn lire', function () { Planche.dire(propre(q[0] + ' ' + o.map(function (i) { return q[i]; }).join(' ? Ou : ') + ' ?')); }); z.appendChild(lire); } var g = el('div', undefined, 'choix'); r.setAttribute('aria-live', 'polite'); r.hidden = true;
    o.forEach(function (i) { var b = bouton(propre(q[i]), 'rep', function () { if (i === 1) { b.classList.add('bon'); g.querySelectorAll('button').forEach(function (x) { x.disabled = true; }); if (!memo.vus[c.id] && !rang) { memo.vus[c.id] = 1; garder(); C.etapes(c); } z.firstChild.textContent = 'Trouvé ✓'; r.textContent = propre(q[4]); if (suite) { var plus = bouton('Une autre question', 'btn encore', function () { quiz(c, rang + 1); z.querySelector('.rep').focus({ preventScroll: true }); if (!NIV[c.niv].ton) dire(propre(c.encore[rang][0])); }); z.appendChild(plus); } } else { b.classList.add('faux'); b.disabled = true; r.textContent = q[5] === 'piege' ? 'Pas encore : beaucoup de gens s’y trompent. Reprends le dessin, puis essaie une autre réponse.' : 'Pas encore. Reprends le dessin, puis essaie une autre réponse.'; } r.hidden = false; if (!NIV[c.niv].ton) dire(r.textContent); }); if (i === 1) b.dataset.bon = 1; g.appendChild(b); }); z.appendChild(g); z.appendChild(r);
  }

  function muet() { $('#son').setAttribute('aria-pressed', memo.muet); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre la voix' : 'Couper la voix'); }
  $('#son').onclick = function () { memo.muet = !memo.muet; if (memo.muet) Planche.taire(); garder(); muet(); }; muet(); $('#plan').onclick = function () { if (!ici) monde(); else if (E.retour()) ici = null; else carte(); }; $('#redire').onclick = function () { if (ici && $('#case').classList.contains('cherche')) redire(); else if (ici) dire(ici.idee + ' ' + ici.plus); else presenter(); };
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (CASES[h]) ouvrir(h); else if (h === 'carte') carte(); });
  window.Carte = { ouvrir: ouvrir, carte: carte, monde: monde, entree: E, etat: function () { return Planche.etat(); }, memo: memo }; if (CASES[location.hash.slice(1)]) ouvrir(location.hash.slice(1)); else if (location.hash === '#carte') carte(); else monde();
})();
