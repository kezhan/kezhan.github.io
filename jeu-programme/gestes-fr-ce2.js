/* Les gestes ajoutés pour le français du CE2. Même contrat que gestes-fr.js : Gestes.nom(z, vue, question, g).
 *   colorier     crayons [noms], mots [textes], bon [rang du crayon, ou -1 : rien à colorier] : on prend un crayon, on touche les mots
 *   ecrire       pieges [[faute courante, explication]] ; bons [réponses acceptées, la première est celle qu'on montre], mot : écrire au clavier (celui de l'écran ou un vrai) ; la réponse s'écrit dans le trou de la phrase ; cache : le modèle disparait quand on commence à écrire
 *   glisser      morceaux [texte, ou null : une place], etiquettes, bons [les suites acceptées, '' : place vide], vides : des places peuvent rester vides ; on fait glisser l'étiquette, ou on la touche
 *   transformer  mots [avant, après], levier : le rang du mot déjà changé, bon [rangs de ceux qui changent aussi] : on devine, puis la phrase se transforme
 *   faire        l, h, places [noms des cases], objets [{ v, n }], bon [la case de chaque objet, -1 : il reste dehors] : on lit, et on fait ce que le texte dit */
(function (monde) {
  'use strict';
  var G = monde.Gestes;
  function $(s, d) { return d.querySelector(s); }
  function $$(s, d) { return [].slice.call(d.querySelectorAll(s)); }
  function pret(oui) { var b = document.getElementById('ok'); if (b) b.disabled = !oui; }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }

  // faire glisser : ce qui porte data-g suit le doigt ; lacher(data-g, data-depot de l'endroit, ou null). Sans bouger, c'est un simple toucher.
  function glissable(z, g, lacher) {
    var o = null;
    function fin(e, rien) { if (!o) return; var x = o, c, d; o = null; if (!x.fantome) return; x.fantome.remove(); x.b.classList.remove('parti'); z.dataset.glisse = '1'; setTimeout(function () { delete z.dataset.glisse; }, 0); if (rien) return; c = document.elementFromPoint(e.clientX, e.clientY); d = c && c.closest('[data-depot]'); lacher(x.b.dataset.g, d && z.contains(d) ? d.dataset.depot : null); }
    z.addEventListener('pointerdown', function (e) { var b = e.target.closest('[data-g]'); if (!b || b.disabled || !g.actif()) return; o = { b: b, x: e.clientX, y: e.clientY }; });
    z.addEventListener('pointermove', function (e) {
      if (!o) return; if (!o.fantome) { if (Math.hypot(e.clientX - o.x, e.clientY - o.y) < 9) return; var r = o.b.getBoundingClientRect(); o.fantome = o.b.cloneNode(true); o.fantome.className += ' fantome'; o.fantome.style.width = r.width + 'px'; o.fantome.style.height = r.height + 'px'; o.dx = o.x - r.left; o.dy = o.y - r.top; z.appendChild(o.fantome); o.b.classList.add('parti'); try { z.setPointerCapture(e.pointerId); } catch (x) { /* souris déjà relâchée */ } }
      o.fantome.style.left = e.clientX - o.dx + 'px'; o.fantome.style.top = e.clientY - o.dy + 'px'; e.preventDefault();
    });
    z.addEventListener('pointerup', function (e) { fin(e); }); z.addEventListener('pointercancel', function (e) { fin(e, true); });
    z.addEventListener('click', function (e) { if (z.dataset.glisse) { e.stopImmediatePropagation(); e.preventDefault(); } }, true);
  }

  G.glissable = glissable; G.outils = (G.outils || []).concat('glissable');

  G.colorier = function (z, vue, q, g) {
    var c = q.mots.map(function () { return -1; }), pris = 0;
    var m = function () {
      z.innerHTML = '<div class="crayons" role="group" aria-label="Les crayons">' + q.crayons.map(function (x, i) { return '<button type="button" class="crayon coul' + i + '" data-k="c' + i + '" aria-pressed="' + (i === pris) + '"><i></i>' + x + '</button>'; }).join('') + '</div><div class="acolorier">' + q.mots.map(function (t, i) { return '<button type="button" data-k="m' + i + '" class="' + (c[i] < 0 ? '' : 'coul' + c[i]) + '"' + (c[i] < 0 ? '' : ' aria-label="' + t + ', ' + q.crayons[c[i]] + '"') + '>' + insec(t) + '</button>'; }).join('') + '</div>';
      pret(c.some(function (x) { return x >= 0; }));
    };
    g.verifier(function () {
      var trop = c.filter(function (x, i) { return x >= 0 && x !== q.bon[i]; }).length, manque = c.filter(function (x, i) { return x < 0 && q.bon[i] >= 0; }).length;
      g.juger(!trop && !manque, function () { c = q.bon.slice(); m(); }, function () { c = c.map(function (x, i) { return x === q.bon[i] ? x : -1; }); m(); });
      if (trop || manque) g.conseil((trop ? (trop > 1 ? trop + ' mots n’avaient pas la bonne couleur. ' : 'Un mot n’avait pas la bonne couleur. ') : 'Ce qui est colorié est juste. ') + (q.piste || (manque ? 'Il en manque encore.' : '')));
    }); m();
    g.toucher(z, function (k) { var i = +k.slice(1); if (k[0] === 'c') pris = i; else c[i] = c[i] === pris ? -1 : pris; g.tic(); m(); var b = $('[data-k="' + k + '"]', z); if (b) b.focus({ preventScroll: true }); });
  };

  // les touches : celles qu'il faut, puis les plus courantes, dans l'ordre de l'alphabet ; vingt-huit cases en tout
  var COURANTES = 'esaitnrulodcpmévqfbghjèxzç'.split(''), RANGS = 'aàâbcçdeéèêëfghiîïjklmnoôœpqrstuùûvwxyz’- '.split('');
  function touches(q) { var t = []; q.bons.join('').split('').concat(COURANTES).forEach(function (x) { if (t.indexOf(x) < 0 && t.length < 27) t.push(x); }); return t.sort(function (a, b) { return RANGS.indexOf(a) - RANGS.indexOf(b); }); }
  G.ecrire = function (z, vue, q, g) {
    var v = '', trou = $('.trou', vue), modele = $('.modele', vue), T = touches(q), max = Math.max.apply(null, q.bons.map(function (x) { return x.length; })) + 3;
    z.innerHTML = (trou ? '' : '<p class="ecran mots"><output></output></p>') + '<div class="lettres28">' + T.map(function (t) { return '<button type="button" data-k="' + t + '"' + (t === ' ' ? ' aria-label="espace">␣' : t === '’' ? ' aria-label="apostrophe">’' : '>' + t) + '</button>'; }).join('') + '<button type="button" data-k="efface" aria-label="Effacer">⌫</button></div>' + (q.cache ? '<button type="button" class="reprendre" data-k="revoir">Revoir le modèle</button>' : '');
    var ici = trou || $('output', z);
    function m() { ici.textContent = v || (trou ? '?' : '\u00a0'); ici.classList.toggle('plein', !!v); if (modele) modele.classList.toggle('cachee', !!v); pret(!!v.trim()); }
    function propre(t) { return t.trim().replace(/'/g, '’').replace(/oe/g, 'œ'); }
    function juste() { return q.bons.some(function (b) { return propre(b) === propre(v); }); }
    // après une erreur, ce qui est juste depuis le début reste écrit
    function garde() { return q.bons.map(function (b) { var i = 0; while (i < v.length && v[i] === b[i]) i++; return b.slice(0, i); }).sort(function (a, b) { return b.length - a.length; })[0]; }
    var b = g.verifier(function () { if (!v.trim()) return; var bien = juste(), k = bien ? '' : garde(), piege = (q.pieges || []).filter(function (p) { return propre(p[0]) === propre(v); })[0]; g.juger(bien, function () { v = q.bons[0]; m(); }, function () { v = k; m(); if (modele) modele.classList.remove('cachee'); }); if (!bien) g.conseil(piege ? piege[1] : (k ? 'Ce qui reste est juste : continue. ' : '') + (q.piste || 'Écoute encore, et écris lettre par lettre.')); });
    function frappe(k) { if (k === 'efface') v = v.slice(0, -1); else if (v.length < max) v += k; g.tic(); m(); }
    g.toucher(z, function (k) { if (k === 'revoir') { v = ''; m(); g.tic(); return; } frappe(k); }); m();
    document.addEventListener('keydown', function vrai(e) {
      if (!document.contains(b) || !z.firstChild) { document.removeEventListener('keydown', vrai); return; } if (!g.actif() || e.metaKey || e.ctrlKey || e.altKey && e.key.length > 1) return;
      if (e.key === 'Backspace') { frappe('efface'); e.preventDefault(); } else if (e.key === 'Enter') { if (!document.activeElement || !document.activeElement.closest('button')) { e.preventDefault(); if (!b.disabled) b.click(); } } else if (e.key === "'" || e.key.length === 1 && /[a-zà-ÿœ’ -]/i.test(e.key)) { if (e.key === ' ' && q.bons[0].indexOf(' ') < 0) return; frappe(e.key === "'" ? '’' : e.key.toLowerCase()); e.preventDefault(); }
    });
    z.ecrit = function (t) { v = t; m(); b.click(); };      // une réponse écrite à la main (a-la-main.js)
  };

  G.glisser = function (z, vue, q, g) {
    var N = q.morceaux.filter(function (x) { return x === null; }).length, pris = [], choisi = -1, i; for (i = 0; i < N; i++) pris.push(-1);
    function lu(p) { return p.map(function (x) { return x < 0 ? '' : q.etiquettes[x]; }); }
    function m() {
      var j = -1; z.innerHTML = '<p class="glisse' + (q.classeTexte ? ' ' + q.classeTexte : '') + '">' + q.morceaux.map(function (t) { if (t !== null) return insec(t); j++; return pris[j] < 0 ? '<button type="button" class="creux' + (choisi === j ? ' choisi' : '') + '" data-k="p' + j + '" data-depot="' + j + '" aria-label="place ' + (j + 1) + '">&nbsp;</button>' : '<button type="button" class="mise" data-k="p' + j + '" data-depot="' + j + '" data-g="' + pris[j] + '">' + q.etiquettes[pris[j]] + '</button>'; }).join('').replace(/[^ \n<>]*<button[^>]*>(?:(?!<\/button>)[^])*<\/button>[^ \n<>]*/g, function (t) { return /^<button[^]*<\/button>$/.test(t) ? t : '<span class="colle">' + t + '</span>'; }) + '</p><div class="reserve phrase etiquettes" data-depot="r">' + q.etiquettes.map(function (t, i) { return pris.indexOf(i) < 0 ? '<button type="button" data-k="e' + i + '" data-g="' + i + '">' + t + '</button>' : ''; }).join('') + '</div>';
      pret(q.vides ? pris.some(function (x) { return x >= 0; }) : pris.indexOf(-1) < 0);
    }
    function mettre(e, j) { var d = pris.indexOf(e); if (d >= 0) pris[d] = pris[j] >= 0 ? pris[j] : -1; pris[j] = e; choisi = -1; g.tic(); m(); }
    // la suite acceptée la plus proche de ce que l'enfant a posé
    function proche() { var l = lu(pris); return q.bons.slice().sort(function (a, b) { function s(t) { return t.filter(function (x, i) { return x !== l[i]; }).length; } return s(a) - s(b); })[0]; }
    function solution(t) { var libres = q.etiquettes.map(function (x, i) { return i; }); pris = t.map(function (x) { for (var i = 0; i < libres.length; i++) if (q.etiquettes[libres[i]] === x) return libres.splice(i, 1)[0]; return -1; }); m(); }
    g.verifier(function () {
      var l = lu(pris), bien = q.bons.some(function (b) { return b.join('|') === l.join('|'); }), p = proche(); g.juger(bien, function () { solution(p); }, function () { pris = pris.map(function (x, i) { return l[i] === p[i] ? x : -1; }); m(); });
      if (!bien) g.conseil(q.piste || 'Ce qui est resté est bien placé. Relis la phrase, et continue.');
    }); m(); glissable(z, g, function (e, d) { e = +e; if (d === null || d === 'r') { var j = pris.indexOf(e); if (j >= 0) { pris[j] = -1; g.tic(); m(); } } else mettre(e, +d); });
    g.toucher(z, function (k) { var i = +k.slice(1); if (k[0] === 'e') { var j = choisi >= 0 ? choisi : pris.indexOf(-1); if (j >= 0) mettre(i, j); } else if (pris[i] >= 0) { pris[i] = -1; g.tic(); m(); } else { choisi = choisi === i ? -1 : i; g.tic(); m(); } });
  };

  G.transformer = function (z, vue, q, g) {
    var s = [], tourne = false;
    function m() { z.innerHTML = '<div class="machine' + (tourne ? ' tourne' : '') + '">' + q.mots.map(function (x, i) { var fixe = i === q.levier, neuf = fixe || tourne && x[0] !== x[1], t = insec(neuf ? x[1] : x[0]); return fixe ? '<span class="levier"><s>' + insec(x[0]) + '</s><b>' + t + '</b></span>' : '<button type="button" data-k="' + i + '" aria-pressed="' + (s.indexOf(i) >= 0) + '" class="' + (s.indexOf(i) >= 0 ? 'devine' : '') + (neuf ? ' neuf' : '') + '" style="--i:' + i + '">' + t + '</button>'; }).join('') + '</div>'; pret(s.length > 0); }
    var b = g.verifier(function () {
      var trop = s.filter(function (i) { return q.bon.indexOf(i) < 0; }), manque = q.bon.filter(function (i) { return s.indexOf(i) < 0; }), bien = !trop.length && !manque.length;
      if (bien) { tourne = true; m(); } g.juger(bien, function () { s = q.bon.slice(); tourne = true; m(); }, function () { s = s.filter(function (i) { return q.bon.indexOf(i) >= 0; }); m(); });
      if (!bien) g.conseil((trop.length ? '« ' + q.mots[trop[0]][0].replace(/[.,]$/, '') + ' » ne change pas. ' : 'Il y a encore ' + (manque.length > 1 ? manque.length + ' mots qui changent. ' : 'un mot qui change. ')) + (q.piste || ''));
    }); b.textContent = 'Transformer'; m();
    g.toucher(z, function (k) { k = +k; var j = s.indexOf(k); if (j < 0) s.push(k); else s.splice(j, 1); g.tic(); m(); var f = $('[data-k="' + k + '"]', z); if (f) f.focus({ preventScroll: true }); });
  };

  G.faire = function (z, vue, q, g) {
    var ou = q.objets.map(function () { return -1; }), main = -1;
    function m() {
      z.innerHTML = '<div class="plateau" style="--l:' + q.l + '">' + q.places.map(function (p, i) { var o = ou.indexOf(i); return '<button type="button" data-k="p' + i + '" data-depot="' + i + '"' + (o < 0 ? '' : ' data-g="' + o + '"') + ' aria-label="' + p + (o < 0 ? '' : ' : ' + q.objets[o].n) + '">' + (o < 0 ? '' : q.objets[o].v) + '</button>'; }).join('') + '</div><div class="reserve panoplie" data-depot="r">' + q.objets.map(function (o, i) { return ou[i] < 0 ? '<button type="button" data-k="o' + i + '" data-g="' + i + '" aria-pressed="' + (main === i) + '" aria-label="' + o.n + '">' + o.v + '</button>' : ''; }).join('') + '</div>'; pret(ou.some(function (x) { return x >= 0; }));
    }
    function mettre(o, c) { var d = ou.indexOf(c); if (d >= 0 && d !== o) ou[d] = ou[o]; ou[o] = c; main = -1; g.tic(); m(); }
    g.verifier(function () { var faux = ou.filter(function (x, i) { return x !== q.bon[i]; }).length; g.juger(!faux, function () { ou = q.bon.slice(); m(); }, function () { ou = ou.map(function (x, i) { return x === q.bon[i] ? x : -1; }); m(); }); if (faux) g.conseil('Ce qui est resté est bien placé. Relis le texte, une phrase à la fois.'); }); m();
    glissable(z, g, function (o, d) { o = +o; if (d === null || d === 'r') { ou[o] = -1; g.tic(); m(); } else mettre(o, +d); });
    g.toucher(z, function (k) { var i = +k.slice(1), o; if (k[0] === 'o') { main = main === i ? -1 : i; g.tic(); m(); } else if (main >= 0) mettre(main, i); else { o = ou.indexOf(i); if (o >= 0) { ou[o] = -1; main = o; g.tic(); m(); } } });
  };
})(typeof window === 'undefined' ? global : window);
