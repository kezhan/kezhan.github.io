/* Le carrefour des questions : l'accueil (cinq routes et la frise des penseurs) et une question à la fois. Les fiches sont dans questions.js, les penseurs dans penseurs.js, les dessins dans dessins.js, la voix dans voix.js. Même mécanique que jeu-enquetes.
 * Gardé sur l'appareil : philo-v1 { faits: { question: 1 } } (joueurs.js en fait des points) ; philo-v1-journal { muet }. Les avis de l'enfant ne sont gardés nulle part, et ne sortent jamais de la page.
 * Un avis n'est ni juste ni faux : ni point, ni couleur, ni reproche ; « Je ne sais pas » est toujours possible, et l'on peut changer d'avis à la fin. Seules les questions sur un argument (choix) se corrigent ; une question ratée revient avant le dernier avis.
 * Tout est ouvert, rien n'est à finir avant. La carte qui brille suit le niveau (Joueurs.difficulte), jamais affiché. La voix lit la bulle, puis ce qui est écrit dans le dessin et les réponses proposées. */
(function () {
  'use strict';
  var D = window.Dessins, S = window.Son, X = window.Questions, T = window.Penseurs, J = window.Joueurs, CLE = 'philo-v1', JOURNAL = 'philo-v1-journal', SAIS = 'Je ne sais pas', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  if (graine) (function (a) { X.Q.source = function () { a = (a * 16807) % 2147483647; return a / 2147483647; }; })(+graine[1] + 1);      // pour les essais : mêmes tirages à chaque fois
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits; X.liste.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  var insec = D.insec;
  function dire(v, e) { return typeof v === 'function' ? v(e) : v; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());

  /* ---------- Pourquoi, le hérisson, parle ---------- */
  var dernier = '', humeur = '', aide = false;      // aide : la bulle montre un conseil, pas la consigne
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.pourquoi(h); } }
  function dit(t, h, plus) { dernier = t + (plus ? ' ' + plus : ''); aide = false; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(dernier); }
  $('#redire').onclick = function () { if (aide && x && !verrou && etape()) dit(consigne(), etape().si ? 'content' : 'cherche', aussi()); else S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- l'accueil : cinq routes, puis la frise des penseurs ---------- */
  function conseil() {
    var n = null, l = X.liste.filter(function (x) { return !memo.faits[x.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) return l[0] || null;
    return l.filter(function (x) { return x.niv >= n - 2; }).sort(function (a, b) { return a.niv - b.niv; })[0] || l[l.length - 1] || null;
  }
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'vivre');      // the common style: letters, sizes and paper follow the age
  function accueil() {
    quitter(); var fait = Object.keys(memo.faits).length, ici = conseil(); document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Le carrefour des questions'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    D.fige = true; $('#accueil').innerHTML = D.enseigne() + X.ST.map(function (nom, i) { return '<div class="route" style="--ton:' + D.TONS[i] + '"><h2>' + insec(nom) + '</h2><div class="cartes">' + X.liste.filter(function (x) { return x.st === i; }).map(function (x) { return '<button type="button" class="carte' + (x === ici ? ' ici' : '') + (memo.faits[x.id] ? ' faite' : '') + '" data-va="' + x.id + '">' + D.icone(x.id) + '<b>' + insec(x.titre) + '</b>' + (memo.faits[x.id] ? '<span class="etoile" role="img" aria-label="Explorée"></span>' : '') + '</button>'; }).join('') + '</div></div>'; }).join('')
      + '<div class="frise"><h2>Ils ont pris ces questions au sérieux</h2><p>Touche un rond. Du plus ancien au plus récent.</p><div class="visages">' + T.ordre.map(function (k) { return '<button type="button" class="visage" data-qui="' + k + '">' + tete(k) + '<b>' + T.court(k) + '</b></button>'; }).join('') + '</div></div>';
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); qsa('[data-qui]').forEach(function (b) { b.onclick = function () { fiche(b.dataset.qui, b); }; }); scrollTo(0, 0);
    dit(!ici ? 'Tu as exploré toutes les questions ! Reviens en voir une : as-tu toujours le même avis ?' : fait ? 'Te revoilà ! La question qui brille est pour toi, mais tu peux prendre la route que tu veux.' : 'Bonjour, je m’appelle Pourquoi ! Ici, on essaie, on donne son avis, et on a le droit d’en changer. Touche la question qui brille, ou celle que tu veux.');
  }
  function tete(k) { return D.svg('-56 -56 112 114', D.portrait(0, 0, 46, k, '#e0a52e')); }
  // la fiche d'un penseur : qui, où, quand, son idée, d'où vient l'image
  function fiche(k, b) {
    var q = T.tous[k], F = $('#feuille'), l = X.liste.filter(function (x) { return x.etapes.some(function (y) { return y.qui && y.qui[0] === k; }); }), note = q.img ? q.img[3] : q.sans; F.hidden = false; F.setAttribute('aria-label', q.nom);
    F.innerHTML = '<div class="carton fiche"><div class="haut">' + tete(k) + '<div><h2>' + q.nom + '</h2><p>' + insec(q.ou) + '<br>' + insec(q.quand) + '</p></div></div><p class="idee">' + insec(q.idee) + '</p><p class="credit">' + insec(note) + (q.img ? ' <a href="' + T.page(k) + '" target="_blank" rel="noopener">' + insec('Image : ' + q.img[1] + ', ' + q.img[2] + ', Wikimedia Commons') + '</a>' : '') + '</p><div class="rang" id="fbs"></div></div>';
    var z = $('#fbs'); l.forEach(function (x) { z.appendChild(bouton(x.titre, 'un', function () { ouvrir(x.id); })); }); z.appendChild(bouton('Réécouter', '', function () { S.dire(dernier); })); var f = bouton('Fermer', '', function () { S.taire(); F.hidden = true; F.innerHTML = ''; if (b) b.focus({ preventScroll: true }); }); f.id = 'fermer'; z.appendChild(f); f.focus({ preventScroll: true });
    dernier = q.nom + ', ' + q.ou + ', ' + q.quand + '. Son idée, en deux mots : ' + q.idee + ' ' + note; S.dire(dernier);
  }
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && $('#fermer')) $('#fermer').click(); });
  $('#maison').onclick = accueil;

  /* ---------- une question ---------- */
  var x = null, e = null, ordre = [], k = 0, essais = 0, posees = {}, tour = 0, verrou = false, occupe = false, stable = 0, avis = {};      // avis : le temps de la question seulement
  function quitter() { tour++; clearTimeout(stable); S.taire(); x = null; avis = {}; occupe = false; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = {
    dire: function (t) { dit(t, 'cherche'); aide = true; }, bruit: S.bruit, suivi: null,
    // les résultats sont déjà tirés : on ne fait que les montrer, l'un après l'autre
    anime: function (ms, f) {
      Z.suivi = f; occupe = true; $('#outils').classList.add('occupe'); qsa('#outils button, #outils input').forEach(function (b) { b.setAttribute('aria-disabled', true); }); var ici = tour, t0 = 0, duree = VITE ? 60 : CALME ? 1 : ms;
      requestAnimationFrame(function image(t) { if (ici !== tour) return; t0 = t0 || t; var q = Math.min(1, (t - t0) / duree); Z.suivi(q); scene(); if (q < 1) return requestAnimationFrame(image); occupe = false; $('#outils').classList.remove('occupe'); if (ms > 1000) S.bruit('droit'); agir(); });
    }
  };
  function etape() { return x && x.etapes[ordre[k]]; }
  // une question se fige la première fois qu'on la pose : si elle revient, c'est bien la même
  function posee() { var i = ordre[k], q = etape(); if (posees[i]) return posees[i]; posees[i] = { e: JSON.stringify(e), dit: q.dit, choix: q.choix, oui: q.oui, non: q.non }; return posees[i]; }
  // ce que la voix ajoute : les mots écrits dans le dessin, puis les réponses, dans l'ordre où on les voit
  function aussi() { var q = etape(), t = '', l = q.avis || q.choix ? qsa('#outils .gros').map(function (b) { return b.dataset.dit; }) : []; if (q.qui) { var z = T.tous[q.qui[0]]; t = 'C’était ' + z.nom + ', ' + z.ou + ', ' + z.quand + '.'; } return (t + (l.length ? 'Au choix : ' + l.join(' ; ou : ') + (/[.?!»]$/.test(l[l.length - 1]) ? '' : '.') : '')).trim(); }
  // qui l'on a déjà rencontré : pour une question sur leurs idées, on les revoit
  function rencontres() { var i, l = null; for (i = 0; i < ordre[k]; i++) if (x.etapes[i].qui) l = x.etapes[i].qui; return l; }
  function consigne() { return dire(etape().dit, e); }
  function ouvrir(id) {
    var y = X.liste.filter(function (q) { return q.id === id; })[0]; if (!y) return accueil(); quitter(); x = y; e = x.init(); e.o = e.o || {}; ordre = x.etapes.map(function (_, i) { return i; }); k = 0; essais = 0; posees = {}; verrou = false; document.body.className = 'cahier e-stand'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', D.TONS[x.st]);
    $('#accueil').hidden = true; $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(X.ST[x.st]); history.replaceState(null, '', '#' + id); entrer(); tout(); scrollTo(0, 0); dit(consigne(), etape().si ? 'content' : 'cherche', aussi());
  }
  function entrer() { var q = etape(); essais = 0; if (posees[ordre[k]]) { e = JSON.parse(posees[ordre[k]].e); return; } if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, ordre.length) + ' sur ' + ordre.length); z.innerHTML = ordre.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function place(l) {
    var a = T.tous[l[0]], b = l[1], ton = D.TONS[x.st], im = function (k) { return T.tous[k].img && /imaginé/.test(T.tous[k].img[3]); }, X0 = b ? 222 : 180, parle = !!etape().qui;
    return D.place(ton) + (b ? D.t('M106 104H140', 4, ton, ' stroke-dasharray="1 9"') + D.portrait(60, 104, 38, b, '#cbb98e') + D.r(8, 154, 104, 24, 12, 'url(#pPapier)', D.S2) + D.x(60, 171, 13.5, T.court(b)) : '') + D.portrait(X0, 86, 70, l[0], ton) + D.r(X0 - 124, 172, 248, 34, 17, 'url(#pPapier)', D.S2) + D.x(X0, 196, a.nom.length > 20 ? 19 : 22, a.nom) + D.x(180, 226, 15, a.ou) + D.x(180, 246, 15, a.quand) + D.etiquette(!parle ? 'Que disaient-ils ?' : im(l[0]) ? 'Résumé par nous, visage imaginé' : 'Son idée, résumée par nous');
  }
  function scene() {
    var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.dataset.g, q = etape(), l = q && (q.qui || (q.choix && !q.vue && rencontres())); D.fige = !q || !q.si; z.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + insec(l ? T.tous[l[0]].nom : x.titre) + '">' + (l ? place(l) : x.scene(e)) + '</svg>'; if (f) { f = z.querySelector('[data-g="' + f + '"]'); if (f) f.focus({ preventScroll: true }); }
  }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'c-bouton gros ' + (/\bun\b/.test(cl || '') ? '' : 'second ') + (cl || ''); b.textContent = insec(t); b.dataset.dit = t; b.onclick = f; return b; }
  function outils() {
    var z = $('#outils'), q = etape(), a = document.activeElement, ici = a && z.contains(a) ? a.dataset.k || a.textContent : '', i, j, w; z.innerHTML = ''; z.className = ''; if (!q) return;
    if (q.avis) { z.className = 'question avis'; q.avis.concat(q.pari ? [] : [SAIS]).forEach(function (t, i) { var b = bouton(t, 'parier', function () { penser(i, b); }); b.dataset.n = i; z.appendChild(b); }); return; }
    if (q.qui) { z.className = 'suite'; z.appendChild(bouton('Continuer', 'un', function () { if (verrou) return; S.bruit('pose'); suivre('', true); })); return; }
    if (q.choix) { z.className = 'question' + (posee().choix.some(function (t) { return t.length > 22; }) ? ' longues' : ''); var l = posee().choix, o = l.map(function (_, i) { return i; }); for (i = o.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); w = o[i]; o[i] = o[j]; o[j] = w; } o.forEach(function (n) { var b = bouton(l[n], 'reponse', function () { repondre(n, b); }); b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) {
      if (q.k) {
        var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + insec(q.nom) + '</span><small>' + q.bouts[0] + '</small><input type="range" data-k="' + q.k + '" min="' + q.min + '" max="' + q.max + '" step="' + q.pas + '"><small>' + q.bouts[1] + '</small>'; var r = l.querySelector('input'); r.value = e[q.k]; r.setAttribute('aria-label', q.nom);
        r.oninput = function () { if (verrou || occupe) { r.value = e[q.k]; return; } e[q.k] = +r.value; e['bouge_' + q.k] = 1; if (x.change) x.change(e); scene(); x.outils(e).forEach(function (y) { if (y.k === q.k) l.firstChild.textContent = insec(y.nom); }); plusTard(); }; z.appendChild(l);
      } else rang.appendChild(bouton(q.nom, q.cl || '', function () { if (verrou || occupe) return; q.f(e, Z); if (!occupe) agir(); }));
    }); if (rang.firstChild) z.appendChild(rang); if (ici) qsa('button, input', z).some(function (b) { if ((b.dataset.k || b.textContent) === ici) { b.focus({ preventScroll: true }); return true; } });
  }
  function tout() { scene(); outils(); points(); }
  function plusTard() { clearTimeout(stable); var ici = tour; stable = setTimeout(function () { if (ici === tour) verifier(); }, VITE ? 90 : 600); }      // on attend que le doigt se pose : passer sur la bonne réponse ne suffit pas
  function agir() { if (!x) return; scene(); outils(); if (x.stable) plusTard(); else verifier(); }
  function verifier() { if (verrou || occupe || !etape() || !etape().si || !etape().si(e)) return; suivre(dire(etape().oui, e), true); }
  // un avis : on le note pour cette partie, et l'on compare avec le premier, sans jamais juger
  function penser(i, b) {
    if (verrou) return; var q = etape(), nom = q.avis.join('|'), t = 'C’est noté.'; b.classList.add('mis'); S.bruit('pose');
    if (!q.pari) { t = i === q.avis.length ? 'Ne pas savoir, c’est un très bon début.' : 'C’est ton avis, pour le moment.'; if (ordre[k] === x.etapes.length - 1) t = i === q.avis.length ? 'Tu cherches encore ? Les philosophes aussi !' : !(nom in avis) ? 'C’est ton avis, et il pourra encore changer.' : avis[nom] !== i ? 'Tu as changé d’avis : c’est ce qui arrive quand on réfléchit !' : 'Tu gardes ton avis, et tu connais maintenant d’autres raisons.'; avis[nom] = i; }
    suivre(t, true);
  }
  function repondre(n, b) {
    if (verrou) return; var q = posee(); essais++; if (essais === 1 && J && J.resultat && ordre.indexOf(ordre[k]) === k) try { J.resultat(n === 0); } catch (z) { /* sans joueur */ }
    if (n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); S.bruit('juste'); suivre(q.oui); return; }
    b.classList.add('faux'); b.disabled = true; S.bruit('non'); if (ordre.indexOf(ordre[k], k + 1) < 0) { ordre.splice(ordre.length - 1, 0, ordre[k]); points(); }      // elle revient juste avant le dernier avis
     dit(q.non, 'cherche');
  }
  function suivre(oui, vite) {
    verrou = true; k++; points(); visage('bravo');
    if (k < ordre.length) { if (vite) avancer(oui); else apres(750, function () { avancer(oui); }); return; }
    var neuve = !memo.faits[x.id]; memo.faits[x.id] = 1; if (neuve) garder(CLE, memo); outils(); scene(); if (k >= ordre.length) $('#outils').className = ''; dit(oui, 'bravo'); apres(Math.max(1800, 900 + oui.length * 70), fin);
  }
  function avancer(oui) { verrou = false; var revient = !!posees[ordre[k]]; entrer(); tout(); dit((oui ? oui + ' ' : '') + (revient ? 'Reprenons une question. ' : '') + consigne(), etape().si ? 'bravo' : etape().qui ? 'content' : 'cherche', aussi()); }
  function fin() {
    var y = x, i = X.liste.indexOf(x), suite = X.liste.slice(i + 1).concat(X.liste.slice(0, i)).filter(function (q) { return !memo.faits[q.id]; })[0], F = $('#feuille'), l = x.etapes.filter(function (q) { return q.qui; }).map(function (q) { return q.qui[0]; }), nom = function (i) { return l[i] ? T.tous[l[i]].nom : x.voix[i]; }, creuser = x.plus && X.liste.filter(function (q) { return q.id === y.plus; })[0], voix = function (i, t) { return '<div class="voix">' + (l[i] ? tete(l[i]) : D.svg('-34 -82 68 86', D.enfant(0, 0, i ? 0 : 1, 'content', 1))) + '<p><b>' + nom(i) + '</b>' + insec(t) + '</p></div>'; }; F.hidden = false; F.setAttribute('aria-label', 'Question explorée');
    F.innerHTML = '<div class="carton"><div class="haut">' + D.pourquoi('bravo') + '<h2>Une question à emporter</h2></div><p class="idee">' + insec(x.retiens) + '</p><div class="balance">' + voix(0, x.dit1) + voix(1, x.dit2) + '</div>' + (l.length ? '<p class="credit">Leurs idées sont résumées par nous.</p>' : '') + (x.vrai ? '<p class="vrai"><b>À faire en vrai. </b>' + insec(x.vrai) + '</p>' : '') + '<p class="loin" hidden>' + insec(x.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + x.liens.map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '<a href="../univers/#p:' + x.id + '">' + insec('À quoi ça ressemble ?') + '</a></div></div>';
    var z = $('#fbs'), a = bouton(suite ? 'Autre question' : 'Le carrefour', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; S.dire(y.loin); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), r = bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; var g = creuser && bouton('Creuser : ' + creuser.titre, 'creuser', function () { ouvrir(creuser.id); }); if (g) g.id = 'creuser'; [a, g, b, c, r].forEach(function (q) { if (q) z.appendChild(q); }); a.focus({ preventScroll: true });
    S.bruit('juste'); dernier = 'Une question à emporter. ' + x.retiens + ' ' + nom(0) + ' : ' + x.dit1 + ' ' + nom(1) + ' : ' + x.dit2 + (x.vrai ? ' À faire en vrai. ' + x.vrai : '') + ' Touche ' + (suite ? 'Autre question.' : 'Le carrefour.'); S.dire(dernier);
  }

  /* ---------- les gestes dans le dessin ---------- */
  var zone = $('#scene');
  function libre() { return x && !verrou && !occupe && etape() && !!etape().si; }
  function toucher(g) { if (!libre() || !x.toucher || !x.toucher[g.dataset.g]) return; x.toucher[g.dataset.g](e, Z); agir(); }
  zone.addEventListener('click', function (ev) { var g = ev.target.closest('[data-g]'); if (g) toucher(g); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g); } });

  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); });
  window.Philo = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: x && x.id, k: k, n: ordre.length, i: ordre[k], e: e, verrou: verrou, occupe: occupe, faits: memo.faits, fin: !$('#feuille').hidden }; } };
  if (X.liste.some(function (q) { return q.id === location.hash.slice(1); })) ouvrir(location.hash.slice(1)); else accueil();
})();
