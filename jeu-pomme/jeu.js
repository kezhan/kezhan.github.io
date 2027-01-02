/* Le labo de la pomme : l'accueil, un étage par savant, et l'expérience. Les fiches sont dans experiences.js, la physique dans physique.js, les dessins dans dessins.js, la voix dans voix.js.
 * Gardé sur l'appareil : pomme-v1 { faits: { expérience: 1 } } (joueurs.js en fait des points) ; pomme-v1-journal { muet }.
 * Tout est ouvert, rien n'est à finir avant. La carte qui brille suit le niveau (Joueurs.difficulte), jamais affiché. La bulle et la voix sont le même texte.
 * Un pari ne donne ni tort ni point. Une question ratée revient à la fin : l'étoile demande d'avoir répondu juste du premier coup à chacune. */
(function () {
  'use strict';
  var P = window.Physique, D = window.Dessins, S = window.Son, X = window.Experiences, J = window.Joueurs, CLE = 'pomme-v1', JOURNAL = 'pomme-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  if (graine) P.source = P.alea(+graine[1]);      // pour les essais : mêmes tirages à chaque fois
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits; X.liste.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  function dire(v, e) { return typeof v === 'function' ? v(e) : v; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and inks follow the age

  /* ---------- Pépin parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.pepin(h); } }
  function dit(t, h) { dernier = t; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- l'accueil : dix étages, de plus en plus étroits ---------- */
  function conseil() {
    var n = null, l = X.liste.filter(function (x) { return !memo.faits[x.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) return l[0] || null;
    return l.filter(function (x) { return x.niv >= n - 2; }).sort(function (a, b) { return a.niv - b.niv; })[0] || l[l.length - 1] || null;
  }
  function accueil() {
    quitter(); var fait = Object.keys(memo.faits).length, ici = conseil(); document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Le labo de la pomme'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    $('#accueil').innerHTML = X.ST.map(function (s, i) {
      return '<section class="etage" style="--ton:' + D.TONS[i] + '"><svg class="paysage" viewBox="-140 ' + (i === 4 ? 0 : 84) + ' 640 190" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + D.decors[i]() + '</svg><div class="qui">' + D.svg('-49 -49 98 98', D.visage(i), 'portrait') + '<div class="mots"><h2>' + insec(s.nom) + '</h2><small>' + insec(s.quand) + '</small><p>' + insec(s.question) + '</p></div></div><div class="cartes">'
        + X.liste.filter(function (x) { return x.st === i; }).map(function (x) { return '<button type="button" class="carte' + (x === ici ? ' ici' : '') + (memo.faits[x.id] ? ' faite' : '') + '" data-va="' + x.id + '">' + D.icone(x.id) + '<b>' + insec(x.titre) + '</b>' + (memo.faits[x.id] ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : '') + '</button>'; }).join('') + '</div></section>';
    }).join('<div class="fil" aria-hidden="true">' + D.svg('-20 -20 40 40', D.pomme(0, 3, 11), '') + '</div>');
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); scrollTo(0, 0);
    dit(!ici ? 'Tu as fait toutes les expériences ! Refais celle que tu veux.' : fait ? 'Te revoilà ! La carte qui brille est pour toi, mais tu peux choisir celle que tu veux.' : 'Bonjour, je suis Pépin, et j’habite dans une pomme. Pourquoi tombe-t-elle ? Des savants se le demandent depuis longtemps. Touche la carte qui brille !');
  }
  $('#maison').onclick = accueil;

  /* ---------- le bassin : une toile sous le dessin, et des vagues qui avancent vraiment ---------- */
  var B = null, toile = $('#toile'), encre = toile.getContext('2d'), image = null, dernierT = 0;
  function poser() { if (!B || !x) return; var s = $('#scene').getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 300), l = (s.width - 360 * q) / 2, h = (s.height - 300 * q) / 2; toile.style.cssText = 'left:' + (l + x.bassin.x * q) + 'px;top:' + (h + x.bassin.y * q) + 'px;width:' + B.X * B.pas * q + 'px;height:' + B.Y * B.pas * q + 'px'; }
  function peindre() {
    var i, j, k, d = image.data, u = B.u, v, w; for (j = 0; j < B.Y; j++) for (i = 0; i < B.X; i++) { k = j * B.X + i; v = u[k]; w = (i ? u[k] - u[k - 1] : 0) + (j ? u[k] - u[k - B.X] : 0); var clair = Math.max(-1, Math.min(1, v * 2.4)) * 46 + Math.max(-1, Math.min(1, w * 4)) * 44, fond = 8 * Math.sin(i * 0.19 + j * 0.11); k *= 4; d[k] = 62 + clair + fond; d[k + 1] = 158 + clair + fond; d[k + 2] = 208 + clair * 0.8 + fond; d[k + 3] = 255; } encre.putImageData(image, 0, 0);
  }
  function vagues(t) { if (!B || !x || !x.bassin) return; var s = Math.min(0.12, (t - dernierT) / 1000); if (s >= B.dt) { dernierT = t; if (x.regle) x.regle(e, B); B.avance(s); peindre(); x.vif(e, B, $('#dessin')); } requestAnimationFrame(vagues); }
  function remplir() { B = new P.Bassin(); toile.width = B.X; toile.height = B.Y; image = encre.createImageData(B.X, B.Y); toile.hidden = false; peindre(); poser(); dernierT = performance.now(); requestAnimationFrame(vagues); }
  window.addEventListener('resize', poser); if (window.ResizeObserver) new ResizeObserver(poser).observe($('#scene'));      // la bulle change de hauteur : le bassin suit

  /* ---------- une expérience ---------- */
  var x = null, e = null, ordre = [], k = 0, essais = 0, posees = {}, tour = 0, verrou = false, occupe = false, stable = 0, prise = null, fige = false;
  function quitter() { tour++; clearTimeout(stable); S.taire(); x = null; B = null; toile.hidden = true; occupe = false; prise = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = {
    dire: function (t) { dit(t, 'cherche'); }, bruit: S.bruit, suivi: null, plouf: function (a, b) { if (B) B.plouf(a, b); },
    // tout est déjà calculé pas à pas : on ne fait que le montrer, au bon rythme
    anime: function (ms, f) {
      Z.suivi = f; occupe = true; $('#outils').classList.add('occupe'); qsa('#outils button, #outils input').forEach(function (b) { b.setAttribute('aria-disabled', true); }); var ici = tour, t0 = 0, duree = VITE ? 60 : CALME ? 1 : ms;
      requestAnimationFrame(function image(t) { if (ici !== tour) return; t0 = t0 || t; var q = Math.min(1, (t - t0) / duree); Z.suivi(q); scene(); if (q < 1) return requestAnimationFrame(image); occupe = false; $('#outils').classList.remove('occupe'); agir(); });
    }
  };
  function etape() { return x && x.etapes[ordre[k]]; }
  // une question se fige la première fois qu'on la pose : si elle revient, c'est bien la même
  function posee() { var i = ordre[k], q = etape(); if (!posees[i]) posees[i] = { dit: dire(q.dit, e), choix: dire(q.choix, e), oui: dire(q.oui, e), non: dire(q.non, e) }; return posees[i]; }
  function consigne() { return etape().choix ? posee().dit : dire(etape().dit, e); }
  function ouvrir(id) {
    var y = X.liste.filter(function (q) { return q.id === id; })[0]; if (!y) return accueil(); quitter(); $('#outils').classList.remove('occupe'); x = y; e = x.init(); e.o = e.o || {}; ordre = x.etapes.map(function (_, i) { return i; }); k = 0; essais = 0; posees = {}; verrou = false; document.body.className = 'cahier e-stand'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', D.TONS[x.st]);
    $('#accueil').hidden = true; $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); entrer(); tout(); if (x.bassin) remplir(); scrollTo(0, 0); dit(consigne(), etape().si ? 'content' : 'cherche');
  }
  function entrer() { var q = etape(); essais = 0; if (posees[ordre[k]]) return; if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, ordre.length) + ' sur ' + ordre.length); z.innerHTML = ordre.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() {
    var z = $('#dessin'), a = document.activeElement, f = a && z.contains(a) && a.dataset.g; z.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + insec(x.titre) + '">' + x.scene(e) + '</svg>'; if (f) { f = z.querySelector('[data-g="' + f + '"]'); if (f) f.focus({ preventScroll: true }); }
  }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function outils() {
    var z = $('#outils'), q = etape(), a = document.activeElement, ici = a && z.contains(a) ? a.dataset.k || a.textContent : '', i, j, w; z.innerHTML = ''; z.className = ''; if (!q) return;
    if (q.pari) { z.className = 'question pari' + (q.pari.length > 3 ? ' beaucoup' : ''); q.pari.forEach(function (t, i) { var b = bouton(t, 'parier', function () { parier(i, b); }); b.dataset.n = i; z.appendChild(b); }); return; }
    if (q.choix) { z.className = 'question'; var l = posee().choix, o = l.map(function (_, i) { return i; }); for (i = o.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); w = o[i]; o[i] = o[j]; o[j] = w; } o.forEach(function (n) { var b = bouton(l[n], 'reponse', function () { repondre(n, b); }); b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) {
      if (q.k) {
        var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + insec(q.nom) + '</span><small>' + q.bouts[0] + '</small><input type="range" data-k="' + q.k + '" min="' + q.min + '" max="' + q.max + '" step="' + q.pas + '"><small>' + q.bouts[1] + '</small>'; var r = l.querySelector('input'); r.value = e[q.k]; r.setAttribute('aria-label', q.nom);
        r.oninput = function () { if (verrou || occupe) { r.value = e[q.k]; return; } e[q.k] = +r.value; e['bouge_' + q.k] = 1; if (x.change) x.change(e); scene(); x.outils(e).forEach(function (y) { if (y.k === q.k) l.firstChild.textContent = insec(y.nom); }); plusTard(); }; z.appendChild(l);
      } else rang.appendChild(bouton(q.nom, q.cl || '', function () { if (verrou || occupe) return; q.f(e, Z); if (!occupe) agir(); }));
    }); if (rang.firstChild) z.appendChild(rang); if (ici) qsa('button, input', z).some(function (b) { if ((b.dataset.k || b.textContent) === ici) { b.focus({ preventScroll: true }); return true; } });
  }
  function tout() { scene(); outils(); points(); }
  function plusTard() { clearTimeout(stable); var ici = tour; stable = setTimeout(function () { if (ici === tour) verifier(); }, VITE ? 90 : etape() && etape().attend || 600); }      // on attend que le doigt se pose : passer sur la bonne réponse ne suffit pas
  function agir() { if (!x) return; scene(); outils(); if (x.stable || etape() && etape().attend) plusTard(); else verifier(); }
  function verifier() { if (verrou || occupe || !etape() || !etape().si || !etape().si(e)) return; suivre(dire(etape().oui, e) || 'Oui !', true); }
  function parier(i, b) { if (verrou) return; e.pari = i; b.classList.add('mis'); S.bruit('pose'); suivre('Pari noté !', true); }
  function repondre(n, b) {
    if (verrou) return; var q = posee(); essais++; if (essais === 1 && J && J.resultat && ordre.indexOf(ordre[k]) === k) try { J.resultat(n === 0); } catch (z) { /* sans joueur */ }
    if (n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); S.bruit('juste'); suivre(q.oui); return; }
    b.classList.add('faux'); b.disabled = true; S.bruit('non'); if (ordre.indexOf(ordre[k], k + 1) < 0) { ordre.push(ordre[k]); points(); } dit(q.non, 'cherche');
  }
  function suivre(oui, vite) {
    verrou = true; k++; points(); visage('bravo');
    if (k < ordre.length) { if (vite) avancer(oui); else apres(750, function () { avancer(oui); }); return; }
    var neuve = !memo.faits[x.id]; memo.faits[x.id] = 1; if (neuve) garder(CLE, memo); outils(); scene(); dit(oui, 'bravo'); apres(Math.max(1800, 900 + oui.length * 75), fin);
  }
  function avancer(oui) { verrou = false; var revient = !!posees[ordre[k]]; entrer(); tout(); dit(oui + (revient ? ' Reprenons une question. ' : ' ') + consigne(), etape().si ? 'bravo' : 'cherche'); }
  function fin() {
    var y = x, i = X.liste.indexOf(x), suite = X.liste.slice(i + 1).concat(X.liste.slice(0, i)).filter(function (q) { return !memo.faits[q.id]; })[0], F = $('#feuille'); F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.pepin('bravo') + D.svg('-49 -49 98 98', D.visage(x.st), 'portrait') + '<h2>Tu as compris !</h2></div><p class="idee">' + insec(x.idee) + '</p><div class="balance"><p class="gagne"><b>Ce que l’idée explique</b>' + insec(x.gagne) + '</p><p class="perd"><b>Où elle s’arrête</b>' + insec(x.perd) + '</p></div><p class="loin" hidden>' + insec(x.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + x.liens.map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = bouton(suite ? 'Continuer' : 'Le labo', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; S.dire(y.loin); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), r = bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; [a, b, c, r].forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true });
    S.bruit('juste'); dernier = 'Tu as compris ! ' + x.idee + ' Ce que l’idée explique : ' + x.gagne + ' Où elle s’arrête : ' + x.perd + ' Touche ' + (suite ? 'Continuer.' : 'Le labo.'); S.dire(dernier);
  }

  /* ---------- les gestes dans le dessin ---------- */
  var zone = $('#dessin'); function ou(ev) { var s = zone.firstChild.getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 300); return [(ev.clientX - s.left - (s.width - 360 * q) / 2) / q, (ev.clientY - s.top - (s.height - 300 * q) / 2) / q]; }
  function libre() { return x && !verrou && !occupe && etape() && !!etape().si; }
  zone.addEventListener('pointerdown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && libre() && x.tirer && x.tirer[g.dataset.g]) { prise = { g: g.dataset.g, x: ev.clientX, y: ev.clientY, va: false }; ev.preventDefault(); } });
  window.addEventListener('pointermove', function (ev) { if (!prise || !x) return; if (!prise.va && Math.hypot(ev.clientX - prise.x, ev.clientY - prise.y) < 5) return; prise.va = true; var p = ou(ev); x.tirer[prise.g](e, p[0], p[1]); scene(); outils(); });
  window.addEventListener('pointerup', function () { var p = prise; prise = null; if (p && p.va && x) { fige = true; setTimeout(function () { fige = false; }, 60); if (x.lacher && x.lacher[p.g] && libre()) x.lacher[p.g](e, Z); if (!occupe) agir(); } });
  // un doigt posé n'importe où dans l'eau y fait tomber une pomme
  zone.addEventListener('click', function (ev) { if (!fige && libre() && x.partout) { var p = ou(ev), av = e.compte; x.partout(e, Z, p[0], p[1]); if (e.compte !== av) agir(); } }); window.addEventListener('pointercancel', function () { prise = null; });
  function toucher(g) { if (!libre() || !x.toucher || !x.toucher[g.dataset.g]) return; x.toucher[g.dataset.g](e, Z); agir(); }
  zone.addEventListener('click', function (ev) { if (fige) return; var g = ev.target.closest('[data-g]'); if (g) toucher(g); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g); } });

  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); });
  window.Pomme = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: x && x.id, k: k, n: ordre.length, i: ordre[k], e: e, verrou: verrou, occupe: occupe, faits: memo.faits, fin: !$('#feuille').hidden }; } };
  if (X.liste.some(function (q) { return q.id === location.hash.slice(1); })) ouvrir(location.hash.slice(1)); else accueil();
})();
