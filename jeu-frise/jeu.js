/* La grande frise du monde : la frise à cinq bandes, les cinq fils, et chaque étape. Les fiches sont dans etapes.js, « ailleurs » dans ailleurs.js, les calculs dans calculs.js, les dessins dans dessins.js, les vraies images dans images.js, la voix dans voix.js.
 * Gardé sur l'appareil : frise-v1 { faits: { étape: 1 }, petits: { étape faite en ★ : 1 } } (joueurs.js en fait des points) ; frise-v1-journal { muet }.
 * Tout est ouvert, rien n'est à finir avant. La carte qui brille suit le niveau (Joueurs.difficulte), jamais affiché. La bulle et la voix sont le même texte.
 * Un pari ne donne ni tort ni point. Une question ratée revient avant « ailleurs ». */
(function () {
  'use strict';
  var P = window.Calculs, D = window.Dessins, S = window.Son, X = window.Etapes, I = window.Images, A = window.Ailleurs, Q = window.Petits, J = window.Joueurs, CLE = 'frise-v1', JOURNAL = 'frise-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  if (graine) P.source = P.alea(+graine[1]);      // pour les essais : mêmes tirages à chaque fois
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {}, petits: {} }, lu = lire(CLE); X.liste.forEach(function (x) { if (lu.faits && lu.faits[x.id] === 1) memo.faits[x.id] = 1; if (Q.liste[x.id] && lu.petits && lu.petits[x.id] === 1) memo.petits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  function dire(v, e) { return typeof v === 'function' ? v(e) : v; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'monde');      // the common style: letters, sizes and inks follow the age

  /* ---------- Pelote parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.pelote(h); } }
  function dit(t, h) { dernier = t; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- la frise : cinq bandes, dix-huit moments ---------- */
  // la marche ★ : sans lire, sans nombre ; le niveau la propose, un bouton la met et l'enlève
  var petit = (function () { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n !== null && n !== undefined && (n < 5 || n < 6 && Object.keys(memo.petits).length < Object.keys(Q.liste).length); })();
  function petits() { return X.chemin.filter(function (x) { return Q.liste[x.id]; }); }
  $('#etoile').onclick = function () { petit = !petit; S.bruit('pose'); accueil(); };
  function conseil() {
    if (petit) return petits().filter(function (x) { return !memo.petits[x.id]; })[0] || null;
    var n = null, l = X.chemin.filter(function (x) { return !memo.faits[x.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) return l[0] || null;
    return l.filter(function (x) { return x.niv >= n - 2; }).sort(function (a, b) { return a.niv - b.niv; })[0] || l[l.length - 1] || null;
  }
  var fil = -1, derniere = null, CO = 150, LI = 116, HAUT = 54, GAUCHE = 40;      // une colonne, une ligne, l'en-tête des dates, l'étiquette des bandes (les mêmes que dans style.css)
  function ans(a) { return a >= 1000 ? Math.round(a / 1000) + ' 000' : String(a); }
  function centre(i) { return [GAUCHE + i * CO + CO / 2, HAUT + X.liste[i].ou * LI + LI / 2]; }
  // un fil de laine passe par toutes ses étapes
  function laine(f) { var l = [], d; X.liste.forEach(function (x, i) { if (x.fil === f) l.push(centre(i)); }); d = 'M' + (l[0][0] - CO * 0.7) + ' ' + l[0][1] + 'L' + l[0].join(' '); l.slice(1).forEach(function (q, i) { var p = l[i], m = (q[0] - p[0]) / 2; d += 'C' + (p[0] + m) + ' ' + p[1] + ' ' + (q[0] - m) + ' ' + q[1] + ' ' + q.join(' '); }); return '<path class="ombre" d="' + d + '"/><path class="laine" data-fil="' + f + '" d="' + d + '" style="stroke:' + D.FILS[f] + '"/>'; }
  function frise() {
    var ici = conseil(), h = '', L = GAUCHE + X.liste.length * CO + 10, H = HAUT + 5 * LI;
    h += X.BANDES.map(function (b, i) { return '<div class="bande" style="top:' + (HAUT + i * LI) + 'px;background:' + D.BANDES[i] + '"></div>'; }).join('') + '<svg class="fils" viewBox="0 0 ' + L + ' ' + H + '" width="' + L + '" height="' + H + '" aria-hidden="true">' + X.FILS.map(function (_, f) { return laine(f); }).join('') + '</svg>';
    h += X.liste.map(function (x, i) {
      var s = X.liste[i + 1], g = GAUCHE + i * CO, e = s ? s.an - x.an : 0;
      return '<div class="date" style="left:' + g + 'px"><b>' + insec(x.quand) + '</b>' + (s ? '<small>' + insec('puis ' + (e >= 1000 ? ans(e) : e >= 200 ? Math.round(e / 100) * 100 : e) + (e > 1 ? ' ans' : ' an')) + ' ›</small>' : '<small>…et la suite est à toi</small>') + '</div>'
        + X.BANDES.map(function (b, k) { var st = 'left:' + g + 'px;top:' + (HAUT + k * LI) + 'px'; if (k !== x.ou) { var q = A[x.id][k]; return '<button type="button" class="case" data-a="' + x.id + '/' + k + '" style="' + st + '">' + D.petit(q[0]) + '<span>' + insec(q[1]) + '</span></button>'; }
          return '<button type="button" class="carte' + (x === ici ? ' ici' : '') + ((petit ? memo.petits : memo.faits)[x.id] ? ' faite' : '') + (petit && !Q.liste[x.id] ? ' plustard' : '') + '" data-va="' + x.id + '" data-fil="' + x.fil + '" style="' + st + ';--t:' + D.FILS[x.fil] + '">' + D.icone(x.id) + '<b>' + insec(x.titre) + '</b>' + ((petit ? memo.petits : memo.faits)[x.id] ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : '') + '</button>'; }).join('');
    }).join('');
    $('#frise').innerHTML = '<div class="cadre"><div class="noms">' + X.BANDES.map(function (b, i) { return '<b style="background:' + D.BANDES[i] + '"><span>' + b + '</span></b>'; }).join('') + '</div><div class="large" style="width:' + L + 'px;height:' + H + 'px">' + h + '</div></div>';
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; });
    qsa('.case').forEach(function (b) { b.onclick = function () { var q = b.dataset.a.split('/'); qsa('.case.lue').forEach(function (y) { y.classList.remove('lue'); }); b.classList.add('lue'); S.bruit('tac'); dit(A[q[0]][+q[1]][2], 'content'); }; });
    suivreFil();
  }
  function montrer(id, doux) { var b = $('[data-va="' + id + '"]'), z = $('#frise'); if (b) z.scrollTo({ left: Math.round((b.offsetLeft - Math.max(GAUCHE + 8, (z.clientWidth - CO) / 2)) / CO) * CO, behavior: doux && !CALME && !VITE ? 'smooth' : 'auto' }); }
  function suivreFil() { $('#frise').dataset.fil = fil; qsa('#fils button').forEach(function (b) { b.setAttribute('aria-pressed', +b.dataset.f === fil); }); qsa('.carte').forEach(function (b) { b.classList.toggle('loinfil', fil >= 0 && +b.dataset.fil !== fil); }); qsa('.laine').forEach(function (b) { var ok = fil < 0 || +b.dataset.fil === fil; b.classList.toggle('loinfil', !ok); b.previousSibling.classList.toggle('loinfil', !ok); b.classList.toggle('seul', fil >= 0 && ok); }); }
  var PAROLES = ['Le fil vert : se nourrir. Suis-le de carte en carte !', 'Le fil violet : se gouverner. Qui décide, et pour qui ?', 'Le fil orange : échanger des objets, de l’or et des idées.', 'Le fil bleu : inventer. Chaque idée en réveille une autre.', 'Le fil rouge : se battre, et faire la paix.'];
  $('#fils').innerHTML = X.FILS.map(function (f, i) { return '<button type="button" data-f="' + i + '" style="--t:' + D.FILS[i] + '"><i></i>' + insec(f.nom) + '</button>'; }).join('');
  qsa('#fils button').forEach(function (b) { b.onclick = function () { var f = +b.dataset.f; fil = fil === f ? -1 : f; S.bruit('pose'); suivreFil(); if (fil < 0) return dit('Voilà tous les fils ensemble.'); var l = X.liste.filter(function (q) { return q.fil === fil; }), z = l.filter(function (q) { return !memo.faits[q.id]; })[0] || l[0]; montrer(z.id, true); dit(PAROLES[fil]); }; });
  function accueil() {
    var avant = x && x.id; quitter(); var fait = Object.keys(memo.faits).length, ici = conseil(); derniere = avant || derniere; document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'La grande frise du monde'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    frise(); montrer(ici ? ici.id : derniere || X.liste[0].id); scrollTo(0, 0);
    $('#etoile').setAttribute('aria-pressed', petit);
    dit(petit ? ici ? 'Touche la carte qui brille !' : 'Bravo ! Touche une carte pour rejouer.' : !ici ? 'Tu as parcouru toute la frise ! Rejoue ce que tu veux, ou touche les petites images.' : fait ? 'Te revoilà ! La carte qui brille est pour toi, mais tu peux choisir celle que tu veux.' : 'Bonjour, je suis Pelote ! Je déroule le fil du temps. Chaque ligne est un morceau du monde, et tous avancent ensemble. Touche la carte qui brille !');
  }
  $('#maison').onclick = accueil;

  /* ---------- une expérience ---------- */
  var x = null, e = null, ordre = [], k = 0, essais = 0, posees = {}, tour = 0, verrou = false, occupe = false, stable = 0, prise = null, fige = false;
  function quitter() { tour++; clearTimeout(stable); S.taire(); x = null; occupe = false; prise = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = {
    dire: function (t) { dit(t, 'cherche'); }, bruit: S.bruit, suivi: null,
    // tout est déjà calculé pas à pas : on ne fait que le montrer, au bon rythme
    anime: function (ms, f) {
      Z.suivi = f; occupe = true; $('#outils').classList.add('occupe'); qsa('#outils button, #outils input').forEach(function (b) { b.setAttribute('aria-disabled', true); }); var ici = tour, t0 = 0, duree = VITE ? 60 : CALME ? 1 : ms;
      requestAnimationFrame(function image(t) { if (ici !== tour) return; t0 = t0 || t; var q = Math.min(1, (t - t0) / duree); Z.suivi(q); scene(); if (q < 1) return requestAnimationFrame(image); occupe = false; $('#outils').classList.remove('occupe'); agir(); });
    }
  };
  function etape() { return x && x.etapes[ordre[k]]; }
  // une question se fige la première fois qu'on la pose : si elle revient, c'est bien la même
  function posee() { var i = ordre[k], q = etape(); if (!posees[i]) posees[i] = { dit: dire(q.dit, e), choix: dire(q.choix, e), oui: dire(q.oui, e), non: dire(q.non, e) }; return posees[i]; }
  function consigne() { return etape().ailleurs ? 'Et au même moment, ailleurs dans le monde ? Touche au moins deux images.' : etape().choix ? posee().dit : dire(etape().dit, e); }
  function ouvrir(id) {
    var y = X.liste.filter(function (q) { return q.id === id; })[0]; if (!y) return accueil(); quitter(); $('#outils').classList.remove('occupe'); x = petit && Q.liste[id] ? Q.etape(y) : y; e = x.init(); e.o = e.o || {}; ordre = x.etapes.map(function (_, i) { return i; }); k = 0; essais = 0; posees = {}; verrou = false; document.body.className = 'cahier e-stand'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', D.FILS[x.fil]);
    $('#accueil').hidden = true; $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); entrer(); tout(); scrollTo(0, 0); dit(consigne(), 'cherche');
  }
  function entrer() { var q = etape(); essais = 0; if (posees[ordre[k]]) return; if (q.ailleurs) { e.vues = {}; e.lue = -1; } if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, ordre.length) + ' sur ' + ordre.length); z.innerHTML = ordre.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() {
    var z = $('#dessin'), a = document.activeElement, f = a && z.contains(a) && a.dataset.g, q = etape(), m; if (q && q.ailleurs || !q && e.vues) { monde(z); return; } if (q && q.photo) { photo(z, q.photo); return; } m = !x.petit && x.lire(e); $('#scene').className = ''; z.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + insec(x.titre) + '">' + x.scene(e) + (m ? D.mot(180, 24, insec(m), { s: 15, t: 1 }) : '') + '</svg>'; if (f) { f = z.querySelector('[data-g="' + f + '"]'); if (f) f.focus({ preventScroll: true }); }
  }
  // une vraie image, avec son auteur et sa licence à côté
  function photo(z, k) { var i = I[k]; $('#scene').className = 'photo'; if (z.dataset.vue === k && z.querySelector('img')) return; z.dataset.vue = k; z.innerHTML = '<figure><img src="images/' + k + '.webp" width="' + i.l + '" height="' + i.h + '" alt="' + i.alt + '"><figcaption><b>' + insec(i.titre) + '</b> <small>' + insec(i.credit) + '</small></figcaption></figure>'; }
  function monde(z) {
    var f = document.activeElement && z.contains(document.activeElement) ? document.activeElement.dataset.b : null; $('#scene').className = 'monde'; z.dataset.vue = '';
    z.innerHTML = '<div class="ailleurs"><p>' + insec(x.quand) + '</p>' + X.BANDES.map(function (b, k) { var q = A[x.id][k]; return q ? '<button type="button" data-b="' + k + '" class="' + (e.vues[k] ? 'vue' : '') + (e.lue === k ? ' lue' : '') + '" style="background:' + D.BANDES[k] + '">' + D.petit(q[0]) + '<span><small>' + b + '</small><b>' + insec(q[1]) + '</b></span></button>' : ''; }).join('') + '</div>';
    qsa('[data-b]', z).forEach(function (b) { b.onclick = function () { if (!etape() || verrou) return; var k = +b.dataset.b; e.vues[k] = 1; e.lue = k; S.bruit('tac'); scene(); outils(); dit(A[x.id][k][2], 'content'); }; if (b.dataset.b === f) b.focus({ preventScroll: true }); });
  }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function outils() {
    var z = $('#outils'), q = etape(), a = document.activeElement, ici = a && z.contains(a) ? a.dataset.k || a.textContent : '', i, j, w; z.innerHTML = ''; z.className = ''; if (!q) return;
    if (q.ailleurs) { var vu = Object.keys(e.vues).length; if (vu < 2) { z.innerHTML = '<p class="reste">' + (vu ? 'Encore une, au choix.' : 'Touche deux images, ou les quatre.') + '</p>'; return; } var ok = bouton('Continuer', 'un', function () { if (!verrou) suivre('Et voilà : pendant ce temps, partout, des gens vivaient leur propre histoire.', true); }); ok.id = 'assez'; z.appendChild(ok); return; }
    if (q.pari) { z.className = 'question pari' + (q.pari.length > 3 ? ' beaucoup' : ''); q.pari.forEach(function (t, i) { var b = bouton(t, 'parier', function () { parier(i, b); }); b.dataset.n = i; z.appendChild(b); }); return; }
    if (q.choix) { z.className = 'question'; var l = posee().choix, o = l.map(function (_, i) { return i; }); for (i = o.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); w = o[i]; o[i] = o[j]; o[j] = w; } o.forEach(function (n) { var b = bouton(l[n], 'reponse' + (q.duo ? ' image' : ''), function () { repondre(n, b); }); if (q.duo) { b.innerHTML = q.duo[n]; b.setAttribute('aria-label', l[n]); } b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) {
      if (q.k) {
        var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + insec(q.nom) + '</span><small>' + q.bouts[0] + '</small><input type="range" data-k="' + q.k + '" min="' + q.min + '" max="' + q.max + '" step="' + q.pas + '"><small>' + q.bouts[1] + '</small>'; var r = l.querySelector('input'); r.value = e[q.k]; r.setAttribute('aria-label', q.nom);
        r.oninput = function () { if (verrou || occupe) { r.value = e[q.k]; return; } e[q.k] = +r.value; e['bouge_' + q.k] = 1; if (x.change) x.change(e); scene(); x.outils(e).forEach(function (y) { if (y.k === q.k) l.firstChild.textContent = insec(y.nom); }); plusTard(); }; z.appendChild(l);
      } else rang.appendChild(bouton(q.nom, q.cl || '', function () { if (verrou || occupe) return; q.f(e, Z); if (!occupe) agir(); }));
    }); if (rang.firstChild) z.appendChild(rang); if (ici) qsa('button, input', z).some(function (b) { if ((b.dataset.k || b.textContent) === ici) { b.focus({ preventScroll: true }); return true; } });
  }
  function tout() { scene(); outils(); points(); }
  function plusTard() { clearTimeout(stable); var ici = tour; stable = setTimeout(function () { if (ici === tour) verifier(true); }, VITE ? 90 : etape() && etape().attend || 600); }      // on attend que le doigt se pose : passer sur la bonne réponse ne suffit pas
  function agir() { if (!x) return; scene(); outils(); if (x.stable || etape() && etape().attend) plusTard(); else verifier(true); }
  function verifier(tard) { if (verrou || occupe || !etape() || !etape().si) return; if (!etape().si(e)) { var q = tard && etape().aide && etape().aide(e); if (q && q !== dernier) dit(q, 'cherche'); return; } suivre(dire(etape().oui, e) || 'Oui !', true); }
  function parier(i, b) { if (verrou) return; e.pari = i; b.classList.add('mis'); S.bruit('pose'); suivre('Pari noté !', true); }
  function repondre(n, b) {
    if (verrou) return; var q = posee(); essais++; if (essais === 1 && J && J.resultat && ordre.indexOf(ordre[k]) === k) try { J.resultat(n === 0); } catch (z) { /* sans joueur */ }
    if (n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); S.bruit('juste'); suivre(q.oui); return; }
    b.classList.add('faux'); b.disabled = true; S.bruit('non'); if (!x.petit && ordre.indexOf(ordre[k], k + 1) < 0) { ordre.splice(ordre.length - 1, 0, ordre[k]); points(); } dit(q.non, 'cherche');
  }
  function suivre(oui, vite) {
    verrou = true; k++; points(); visage('bravo');
    if (k < ordre.length) { if (vite) avancer(oui); else apres(750, function () { avancer(oui); }); return; }
    var m = x.petit ? memo.petits : memo.faits, neuve = !m[x.id]; m[x.id] = 1; if (neuve) garder(CLE, memo); outils(); scene(); dit(oui, 'bravo'); apres(Math.max(1800, 900 + oui.length * 75), fin);
  }
  function avancer(oui) { verrou = false; var revient = !!posees[ordre[k]]; entrer(); tout(); dit(oui + (revient ? ' Reprenons une question. ' : ' ') + consigne(), etape().si ? 'bravo' : 'cherche'); }
  function fin() {
    if (x.petit) {
      var id = x.id, apres = conseil(), C = $('#feuille'), b1 = bouton(apres ? 'Continuer' : 'La frise', 'un', function () { if (apres) ouvrir(apres.id); else accueil(); }), b2 = bouton('Encore', '', function () { ouvrir(id); }); C.hidden = false;
      C.innerHTML = '<div class="carton"><div class="haut">' + D.pelote('bravo') + D.icone(id) + '<h2>Bravo !</h2></div><p class="idee">' + insec(x.petit.idee) + '</p><div class="rang" id="fbs"></div></div>'; b1.id = 'suite'; b2.id = 'encore'; $('#fbs').appendChild(b1); $('#fbs').appendChild(b2); b1.focus({ preventScroll: true }); S.bruit('juste'); dernier = 'Bravo ! ' + x.petit.idee; S.dire(dernier); return;
    }
    var y = x, i = X.chemin.indexOf(x), suite = X.chemin.slice(i + 1).concat(X.chemin.slice(0, i)).filter(function (q) { return !memo.faits[q.id]; })[0], F = $('#feuille'); F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.pelote('bravo') + D.icone(x.id) + '<h2>Tu as compris !</h2></div><p class="idee">' + insec(x.idee) + '</p><div class="balance"><p class="gagne"><b>Comment on le sait</b>' + insec(x.sait) + '</p><p class="perd"><b>Et aujourd’hui</b>' + insec(x.reste) + '</p></div><p class="loin" hidden>' + insec(x.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + x.liens.map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = bouton(suite ? 'Continuer' : 'La frise', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; S.dire(y.loin); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), r = bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; [a, b, c, r].forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true });
    S.bruit('juste'); dernier = 'Tu as compris ! ' + x.idee + ' Comment on le sait : ' + x.sait + ' Et aujourd’hui ? ' + x.reste + ' Touche ' + (suite ? 'Continuer.' : 'La frise.'); S.dire(dernier);
  }

  /* ---------- les gestes dans le dessin ---------- */
  var zone = $('#dessin'); function ou(ev) { var s = zone.firstChild.getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 300); return [(ev.clientX - s.left - (s.width - 360 * q) / 2) / q, (ev.clientY - s.top - (s.height - 300 * q) / 2) / q]; }
  function libre() { return x && !verrou && !occupe && etape() && !!etape().si; }
  zone.addEventListener('pointerdown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && libre() && x.tirer && x.tirer[g.dataset.g]) { prise = { g: g.dataset.g, x: ev.clientX, y: ev.clientY, va: false }; ev.preventDefault(); } });
  window.addEventListener('pointermove', function (ev) { if (!prise || !x) return; if (!prise.va && Math.hypot(ev.clientX - prise.x, ev.clientY - prise.y) < 5) return; prise.va = true; var p = ou(ev); x.tirer[prise.g](e, p[0], p[1]); scene(); outils(); });
  window.addEventListener('pointerup', function () { var p = prise; prise = null; if (p && p.va && x) { fige = true; setTimeout(function () { fige = false; }, 60); if (x.lacher && x.lacher[p.g] && libre()) x.lacher[p.g](e, Z); if (!occupe) agir(); } });
  window.addEventListener('pointercancel', function () { prise = null; });
  function toucher(g) { if (!libre() || !x.toucher || !x.toucher[g.dataset.g]) return; x.toucher[g.dataset.g](e, Z); agir(); }
  zone.addEventListener('click', function (ev) { if (fige) return; var g = ev.target.closest('[data-g]'); if (g) toucher(g); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g); } });

  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); });
  window.Frise = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: x && x.id, k: k, n: ordre.length, i: ordre[k], e: e, verrou: verrou, occupe: occupe, faits: memo.faits, petit: petit, petits: memo.petits, fin: !$('#feuille').hidden }; } };
  if (X.liste.some(function (q) { return q.id === location.hash.slice(1); })) ouvrir(location.hash.slice(1)); else accueil();
})();
