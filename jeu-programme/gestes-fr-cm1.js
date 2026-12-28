/* Les gestes ajoutés pour le français du CM1 et du CM2. Même contrat que gestes-fr.js : Gestes.nom(z, vue, question, g).
 *   reduire   groupes [textes], bon [rangs qu'on peut enlever] : on touche un groupe, il s'en va, et la phrase se récrit ; on le retouche, il revient
 *   labo      groupes, cible, essais { enlever, deplacer, remplacer }, options, bon : trois outils pour essayer la phrase, puis on choisit la fonction du groupe
 *   machine   temps, noms, formes { temps: [six formes] }, bon [personne, rang du temps], voit (le verbe se montre), avant, apres : deux roues à tourner
 *   recette   lieux [[{ t, a }]], veut [[lettre, ce qu'on demande]] : un morceau par rang ; toute phrase qui a tous les ingrédients est juste */
(function (monde) {
  'use strict';
  var G = monde.Gestes, PERS = ['je', 'tu', 'il, elle, on', 'nous', 'vous', 'ils, elles'];
  function $(s, d) { return d.querySelector(s); }
  function pret(oui) { var b = document.getElementById('ok'); if (b) b.disabled = !oui; }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function phrase(g) { var t = g.join(' '); t = (t.charAt(0).toUpperCase() + t.slice(1)).replace(/,$/, ''); return insec(/[.!?]$/.test(t) ? t : t + '.'); }
  function garder(z, k) { var b = $('[data-k="' + k + '"]', z); if (b && !b.disabled) b.focus({ preventScroll: true }); }

  G.reduire = function (z, vue, q, g) {
    var s = [];
    function m() { z.innerHTML = '<p class="courte" aria-live="polite">' + (s.length < q.groupes.length ? phrase(q.groupes.filter(function (x, i) { return s.indexOf(i) < 0; })) : '…') + '</p><div class="accordeon">' + q.groupes.map(function (t, i) { var h = s.indexOf(i) >= 0; return '<button type="button" data-k="' + i + '" class="' + (h ? 'parti2' : '') + '" aria-pressed="' + h + '" aria-label="' + t + (h ? ', enlevé' : '') + '">' + insec(t) + '</button>'; }).join('') + '</div>'; pret(s.length > 0); }
    g.verifier(function () {
      var trop = s.filter(function (i) { return q.bon.indexOf(i) < 0; }), manque = q.bon.filter(function (i) { return s.indexOf(i) < 0; });
      g.juger(!trop.length && !manque.length, function () { s = q.bon.slice(); m(); }, function () { s = s.filter(function (i) { return q.bon.indexOf(i) >= 0; }); m(); });
      if (trop.length) g.conseil('Sans « ' + q.groupes[trop[0]].replace(/,$/, '') + ' », la phrase ne tient plus debout : je le remets. ' + q.piste); else if (manque.length) g.conseil('La phrase tient debout, mais elle peut encore rétrécir. ' + q.piste);
    }); m();
    g.toucher(z, function (k) { var i = s.indexOf(+k); if (i < 0) s.push(+k); else s.splice(i, 1); g.tic(); m(); garder(z, k); });
  };

  var OUTILS = [['enlever', 'Enlever', '<path d="M5 7h14M9 7V4h6v3M7 7l1 13h8l1-13"/>'], ['deplacer', 'Déplacer', '<path d="M4 9h15l-4-4M20 15H5l4 4"/>'], ['remplacer', 'Remplacer', '<path d="M5 12a7 7 0 0 1 12-5l2 2M19 12a7 7 0 0 1-12 5l-2-2M19 4v5h-5M5 20v-5h5"/>']];
  G.labo = function (z, vue, q, g) {
    var o = '', faits = {}, c = -1, ote = -1;
    function m() {
      z.innerHTML = '<p class="aletude">' + q.groupes.map(function (t, i) { return i === q.cible ? '<mark>' + insec(t) + '</mark>' : insec(t); }).join(' ') + '.</p><div class="outils3" role="group" aria-label="Les essais">' + OUTILS.map(function (x) { return '<button type="button" data-k="' + x[0] + '" aria-pressed="' + (o === x[0]) + '" class="' + (faits[x[0]] ? 'fait' : '') + '"><svg viewBox="0 0 24 24" aria-hidden="true">' + x[2] + '</svg>' + x[1] + '</button>'; }).join('') + '</div><p class="essaye" aria-live="polite">' + (o ? insec(q.essais[o]) + ' <small>Cette phrase va-t-elle ?</small>' : '<small>Choisis un essai.</small>') + '</p><div class="fonctions">' + q.options.map(function (x, i) { return '<button type="button" data-k="f' + i + '" aria-pressed="' + (c === i) + '"' + (ote === i ? ' disabled' : '') + '>' + (x.t || x.n) + '</button>'; }).join('') + '</div>'; pret(c >= 0 && Object.keys(faits).length > 0);
    }
    g.verifier(function () { var bien = c === q.bon, x = c; g.juger(bien, function () { c = q.bon; m(); }, function () { ote = x; c = -1; m(); }); if (!bien) g.conseil(q.piste); }); m();
    g.toucher(z, function (k) { if (k[0] === 'f') { c = +k.slice(1); if (!Object.keys(faits).length) g.conseil('Fais d’abord un essai avec les outils : la phrase va te répondre.'); } else { o = k; faits[k] = 1; g.dire(q.essais[k]); } g.tic(); m(); garder(z, k); });
  };

  G.machine = function (z, vue, q, g) {
    var n = -1, t = -1, trou = $('.trou', vue), P = q.formes[q.temps[0]].length;
    function m() {
      var f = n >= 0 && t >= 0 ? q.formes[q.temps[t]][n] : '', fini = z.closest('.finie'), vu = f && (q.voit || fini), s = n < 0 ? '' : PERS[n].split(',')[0], a = s === 'je' && /^[aeiouêé]/.test(f) ? 'j’' : s ? s + ' ' : '';
      z.innerHTML = '<p class="cadran" aria-live="polite">' + (vu ? a + f : f ? 'Prêt ?' : '…') + '</p><div class="roues"><div class="roue" role="group" aria-label="La personne">' + PERS.slice(0, P).map(function (x, i) { return '<button type="button" data-k="p' + i + '" aria-pressed="' + (n === i) + '">' + x + '</button>'; }).join('') + '</div><div class="roue temps" role="group" aria-label="Le temps">' + q.noms.map(function (x, i) { return '<button type="button" data-k="t' + i + '" aria-pressed="' + (t === i) + '">' + x + '</button>'; }).join('') + '</div></div>';
      if (trou) { trou.textContent = vu ? f : '?'; trou.classList.toggle('plein', !!vu); } pret(n >= 0 && t >= 0);
    }
    g.verifier(function () { var bp = n === q.bon[0], bt = t === q.bon[1]; g.juger(bp && bt, function () { n = q.bon[0]; t = q.bon[1]; m(); }, function () { if (!bp) n = -1; if (!bt) t = -1; m(); }); if (!bp || !bt) g.conseil((bp ? 'La personne est juste, pas le temps. ' : bt ? 'Le temps est juste, pas la personne. ' : '') + q.piste); }); m();
    g.toucher(z, function (k) { if (k[0] === 'p') n = +k.slice(1); else t = +k.slice(1); g.tic(); m(); garder(z, k); });
  };

  G.recette = function (z, vue, q, g) {
    var c = q.lieux.map(function () { return -1; });
    function a(l) { return c.some(function (j, i) { return j >= 0 && q.lieux[i][j].a === l; }); }
    function m(montre) {
      var t = c.map(function (j, i) { return j < 0 ? '…' : q.lieux[i][j].t; });
      z.innerHTML = '<p class="courte" aria-live="polite">' + (c.every(function (j) { return j >= 0; }) ? phrase(t) : insec(t.join(' '))) + '</p>' + q.lieux.map(function (o, i) { return '<div class="rang" role="group" aria-label="morceau ' + (i + 1) + '">' + o.map(function (x, j) { return '<button type="button" data-k="' + i + '_' + j + '" aria-pressed="' + (c[i] === j) + '">' + insec(x.t) + '</button>'; }).join('') + '</div>'; }).join('') + '<ul class="ingredients">' + q.veut.map(function (v) { return '<li class="' + (montre && a(v[0]) ? 'eu' : '') + '">' + v[1] + '</li>'; }).join('') + '</ul>'; pret(c.every(function (j) { return j >= 0; }));
    }
    g.verifier(function () { var manque = q.veut.filter(function (v) { return !a(v[0]); }); g.juger(!manque.length, function () { if (manque.length) c = q.bon.slice(); m(true); }, function () { m(true); }); if (manque.length) g.conseil('La phrase se lit bien, mais il manque : ' + manque.map(function (v) { return v[1]; }).join(', ') + '.'); }); m();
    g.toucher(z, function (k) { var x = k.split('_'); c[+x[0]] = +x[1]; g.tic(); m(); garder(z, k); });
  };
})(typeof window === 'undefined' ? global : window);
