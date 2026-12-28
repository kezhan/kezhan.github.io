/* Les gestes des sciences et de l'histoire-géographie. Même contrat que gestes.js : Gestes.nom(z, vue, question, g).
 *   prevoir   avant, apres (dessins), idees [prévisions], lancer (le mot du bouton), resultat (ce qu'on voit), question, options, bon : on prévoit, on essaie, on regarde, PUIS on conclut.
 *             La prévision n'est jamais comptée : se tromper en prévoyant est le travail normal d'un savant. Seule la conclusion, après avoir vu, est juste ou non.
 *   varier    facteurs [{ nom, choix [{ t, d }] }], temoin [rangs], teste (le facteur à étudier), depart [rangs] : régler le montage B pour qu'une seule chose le distingue de A
 *   legender  image, w, h, places [[x, y]], mots, bon [la place de chaque mot] : poser chaque mot au bon endroit du dessin
 *   frise     zones [{ t, n }], items [{ t, v, b, n }] : poser des étiquettes dans une frise du temps
 *   regler    scene(valeur), min, max, pas, grand, depart, bons [de, à], lire(valeur) : tourner un réglage jusqu'au bon état
 *   brancher  bornes [{ x, y, n }], pieces [{ s sorte, a, b }], fond : relier les bornes par des fils ; une seule boucle doit passer par tout */
(function (monde) {
  'use strict';
  var G = monde.Gestes;
  function pret(oui) { var b = document.getElementById('ok'); if (b) b.disabled = !oui; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function dire(o) { return o.dit || o.t; }

  G.prevoir = function (z, vue, q, g) {
    var temps = 0, dit = document.getElementById('dit'), long = q.options.some(function (o) { return o.t.length > 14; });
    z.innerHTML = '<div class="essai"><div class="paillasse">' + q.avant + '</div><p class="constate" aria-live="polite">Avant d’essayer : à ton avis ?</p></div><div class="idees choix longs">' + q.idees.map(function (t, i) { return '<button type="button" data-k="i' + i + '">' + t + '</button>'; }).join('') + '</div><div class="conclure" hidden></div>';
    function voir() { z.querySelector('.paillasse').innerHTML = q.apres; z.querySelector('.paillasse').classList.add('vu'); }
    g.toucher(z, function (k, b) {
      if (k[0] === 'i') {
        if (temps) return; temps = 1; b.classList.add('mis'); g.tic(); z.querySelector('.constate').textContent = 'Tu as prévu. Maintenant, on essaie…';
        g.plusTard(function () {
          voir(); z.querySelector('.idees').hidden = true; z.querySelector('.constate').textContent = 'On voit : ' + q.resultat; dit.textContent = q.question.replace(/ ([?!:;])/g, '\u00a0$1'); temps = 2;
          var c = z.querySelector('.conclure'); c.hidden = false; c.innerHTML = '<div class="choix' + (long ? ' longs' : '') + '">' + q.options.map(function (o, i) { return '<button type="button" data-k="' + i + '">' + o.t + '</button>'; }).join('') + '</div>'; g.dire('On voit : ' + q.resultat + ' ' + q.question);
        }, 900); return;
      }
      if (b.disabled) return; var ok = +k === q.bon; b.classList.add(ok ? 'bon' : 'faux'); if (!ok) b.disabled = true; g.juger(ok, function () { z.querySelector('.conclure [data-k="' + q.bon + '"]').classList.add('bon'); }); if (!ok) g.conseil('Regarde encore le résultat : ' + q.resultat + ' ' + (q.piste || ''));
    });
  };

  G.varier = function (z, vue, q, g) {
    var B = q.depart.slice(), m = function () {
      z.innerHTML = '<div class="montages"><b class="nomA">A</b><i></i><b class="nomB">B</b>' + q.facteurs.map(function (f, i) { var a = f.choix[q.temoin[i]], b = f.choix[B[i]]; return '<span class="etat">' + (a.d || '') + '<b>' + a.t + '</b></span><i>' + f.nom + '</i><button type="button" data-k="' + i + '" class="etat' + (B[i] !== q.temoin[i] ? ' autre' : '') + '" aria-label="' + f.nom + ' de B : ' + b.t + '. Toucher pour changer">' + (b.d || '') + '<b>' + b.t + '</b><svg viewBox="0 0 24 24" class="tourne" aria-hidden="true"><path d="M8 9l4-4 4 4M8 15l4 4 4-4"/></svg></button>'; }).join('') + '</div>';
    }, ecarts = function () { return q.facteurs.map(function (f, i) { return i; }).filter(function (i) { return B[i] !== q.temoin[i]; }); };
    m(); g.verifier(function () {
      var e = ecarts(), bien = e.length === 1 && e[0] === q.teste; g.juger(bien, function () { B = q.temoin.slice(); B[q.teste] = q.temoin[q.teste] ? 0 : 1; m(); });
      if (!bien) g.conseil(!e.length ? 'A et B sont pareils : on ne verra aucune différence. Change une chose dans B.' : e.length === 1 ? 'Une seule chose change, c’est bien. Mais pas la bonne : relis ce que l’on cherche.' : 'Dans B, tu as changé ' + e.length + ' choses à la fois. On ne saura pas laquelle compte.');
    });
    g.toucher(z, function (k) { B[+k] = (B[+k] + 1) % q.facteurs[+k].choix.length; g.tic(); m(); g.dire(q.facteurs[+k].choix[B[+k]].t); var b = z.querySelector('[data-k="' + k + '"]'); if (b) b.focus({ preventScroll: true }); });
  };

  G.legender = function (z, vue, q, g) {
    var ou = q.mots.map(function () { return -1; }), ordre = [], dit = -1, m = function () {
      var i = ou.indexOf(-1), s = q.places.map(function (p, j) { var k = ou.indexOf(j); return '<g class="cible rond' + (k >= 0 ? ' mis' : '') + '" data-k="' + j + '" role="button" tabindex="0" aria-label="' + (k >= 0 ? q.mots[k] : 'endroit ' + (j + 1)) + '"><circle class="fond" cx="' + p[0] + '" cy="' + p[1] + '" r="25.5"/><circle class="pastille" cx="' + p[0] + '" cy="' + p[1] + '" r="13"/><text x="' + p[0] + '" y="' + (p[1] + 5.5) + '" text-anchor="middle">' + (k >= 0 ? k + 1 : '') + '</text></g>'; }).join('');
      z.innerHTML = '<div class="planche"><svg viewBox="0 0 ' + q.w + ' ' + q.h + '" class="dessin">' + q.image + s + '</svg></div><div class="poses"><p class="etiquette">' + (i < 0 ? 'Tout est posé.' : 'Où ? <b>' + q.mots[i] + '</b>') + '</p><ol class="legende">' + q.mots.map(function (t, j) { return '<li class="' + (ou[j] >= 0 ? 'mis' : j === i ? 'ici' : '') + '">' + t + '</li>'; }).join('') + '</ol><button type="button" class="reprendre" data-k="x"' + (ordre.length ? '' : ' disabled') + '>Reprendre le dernier</button></div>';
      pret(i < 0); if (i >= 0 && dit >= 0 && dit !== i) g.dire('Où ? ' + q.mots[i]); dit = i;
    };
    g.verifier(function () {
      var faux = ou.filter(function (p, i) { return p !== q.bon[i]; }).length; if (faux) dit = -1;
      g.juger(!faux, function () { ou = q.bon.slice(); m(); }, function () { ou = ou.map(function (p, i) { return p === q.bon[i] ? p : -1; }); ordre = ordre.filter(function (i) { return ou[i] >= 0; }); m(); }); if (faux) g.conseil('Les mots restés sur le dessin sont bien placés. ' + (q.piste || 'Cherche les autres.'));
    }); m();
    g.toucher(z, function (k) { var i = ou.indexOf(-1); if (k === 'x') { if (ordre.length) ou[ordre.pop()] = -1; } else if (i >= 0 && ou.indexOf(+k) < 0) { ou[i] = +k; ordre.push(i); } g.tic(); m(); });
  };

  G.frise = function (z, vue, q, g) {
    var ou = q.items.map(function () { return -1; }), ordre = [], dit = -1, fini = false, m = function () {
      var i = ou.indexOf(-1), o = q.items[i]; z.innerHTML = '<p class="etiquette' + (o && o.v ? ' img' : '') + '">' + (o ? (o.v || '') + '<b>' + o.t + '</b>' : 'Tout est sur la frise.') + '</p><div class="frise n' + q.zones.length + '">' + q.zones.map(function (b, j) { return '<button type="button" data-k="' + j + '" class="z' + j + '"><b>' + b.t + '</b>' + (b.n ? '<small>' + b.n + '</small>' : '') + '<span>' + q.items.filter(function (x, a) { return ou[a] === j; }).map(function (x) { return '<em>' + (x.court || x.t) + (fini && x.n ? ' <u>' + x.n + '</u>' : '') + '</em>'; }).join('') + '</span></button>'; }).join('') + '</div><button type="button" class="reprendre" data-k="x"' + (ordre.length ? '' : ' disabled') + '>Reprendre le dernier</button>';
      pret(i < 0); if (o && dit >= 0 && dit !== i) g.dire(dire(o)); dit = i;
    };
    g.verifier(function () {
      var faux = q.items.filter(function (o, i) { return ou[i] !== o.b; }).length; if (faux) dit = -1; else { fini = true; m(); }
      g.juger(!faux, function () { fini = true; ou = q.items.map(function (o) { return o.b; }); m(); }, function () { ou = ou.map(function (p, i) { return p === q.items[i].b ? p : -1; }); ordre = ordre.filter(function (i) { return ou[i] >= 0; }); m(); }); if (faux) g.conseil('Ce qui est resté sur la frise est bien placé. ' + (q.piste || 'Cherche ce qui vient avant, et ce qui vient après.'));
    }); m();
    g.toucher(z, function (k) { var i = ou.indexOf(-1); if (k === 'x') { if (ordre.length) ou[ordre.pop()] = -1; } else if (i >= 0) { ou[i] = +k; ordre.push(i); } g.tic(); m(); });
  };

  G.regler = function (z, vue, q, g) {
    var v = q.depart, S = monde.Exos.scenes[q.scene], GR = q.grand && q.grand !== q.pas ? q.grand : 0, b = function (d, t, n) { return '<button type="button" data-k="' + d + '" aria-label="' + n + '">' + t + '</button>'; }, m = function () { z.querySelector('.tout').innerHTML = S.dessin(v, q); z.querySelector('.lu').textContent = q.muet ? '' : S.lire(v, q); };
    z.innerHTML = '<div class="tout"></div><div class="reglage">' + (GR ? b(-GR, '−−', S.moins + ', beaucoup') : '') + b(-q.pas, '−', S.moins) + '<b class="lu"></b>' + b(q.pas, '+', S.plus) + (GR ? b(GR, '++', S.plus + ', beaucoup') : '') + '</div>'; m();
    g.verifier(function () { var bien = v >= q.bons[0] && v <= q.bons[1]; g.juger(bien, function () { v = q.montre === undefined ? q.bons[0] : q.montre; m(); }); if (!bien) g.conseil(S.lire(v, q) + (/[.!?]$/.test(S.lire(v, q)) ? ' ' : '. ') + (v < q.bons[0] ? S.trop[0] : S.trop[1])); });
    g.toucher(z.lastChild, function (k) { v = borne(v + +k, q.min, q.max); g.tic(); m(); });
  };

  /* Une boucle : en partant d'une borne, on traverse une pièce, puis un fil, et ainsi de suite ; tout y passe une seule fois, et l'on revient au départ.
   * rend 'oui', ou pourquoi non : 'ouvert' (la boucle n'est pas fermée), 'oubli' (une pièce est hors de la boucle), 'court' (un fil va d'une borne de la pile à l'autre), 'trop' (deux fils sur une borne) */
  G.boucleFermee = function (pieces, fils) {
    var v = {}, trop = false; fils.forEach(function (f) { f.forEach(function (n, i) { if (v[n] !== undefined) trop = true; v[n] = f[1 - i]; }); });
    if (fils.some(function (f) { return pieces.some(function (p) { return p.s === 'pile' && f.indexOf(p.a) >= 0 && f.indexOf(p.b) >= 0; }); })) return 'court'; if (trop) return 'trop';
    var ici = pieces[0].b, vus = 1; for (;;) { ici = v[ici]; if (ici === undefined) return 'ouvert'; if (ici === pieces[0].a) return vus === pieces.length ? 'oui' : 'oubli'; var p = pieces.filter(function (x) { return x.a === ici || x.b === ici; })[0]; ici = p.a === ici ? p.b : p.a; if (++vus > pieces.length) return 'ouvert'; }
  };
  var DIT = { ouvert: 'La boucle n’est pas fermée : suis le chemin du doigt, il y a un trou.', oubli: 'Le courant tourne, mais une pièce est restée hors de la boucle.', court: 'Un fil va d’une borne de la pile à l’autre borne : c’est un court-circuit. Tout chauffe et rien ne s’allume. On ne le fait jamais en vrai.', trop: 'Ici, un seul fil par borne suffit.' };
  G.brancher = function (z, vue, q, g) {
    var fils = [], de = null, marche = false, P = q.bornes, m = function () {
      var t = fils.map(function (f, i) { var a = P[f[0]], b = P[f[1]], x = (a.x + b.x) / 2, y = (a.y + b.y) / 2, d = Math.hypot(x - q.w / 2, y - q.h / 2) || 1, e = Math.hypot(a.x - b.x, a.y - b.y) * 0.16; return '<path class="fil f' + i % 4 + '" d="M' + a.x + ' ' + a.y + 'Q' + Math.round(x + (x - q.w / 2) / d * e) + ' ' + Math.round(y + (y - q.h / 2) / d * e) + ' ' + b.x + ' ' + b.y + '"/>'; }).join('');
      z.innerHTML = '<div class="planche' + (marche ? ' marche' : '') + '"><svg viewBox="0 0 ' + q.w + ' ' + q.h + '" class="dessin">' + monde.Exos.pieces(q, marche) + t + P.map(function (p, i) { return '<g class="cible borne' + (de === i ? ' choisi' : '') + '" data-k="' + i + '" role="button" tabindex="0" aria-label="' + p.n + '"><circle class="fond" cx="' + p.x + '" cy="' + p.y + '" r="25.5"/><circle class="pastille" cx="' + p.x + '" cy="' + p.y + '" r="8"/></g>'; }).join('') + '</svg></div><p class="constate">' + (marche ? 'Le courant passe !' : de !== null ? 'Touche l’autre bout du fil.' : fils.length ? fils.length + (fils.length > 1 ? ' fils posés' : ' fil posé') : 'Touche une borne, puis une autre : un fil se pose.') + '</p><button type="button" class="reprendre" data-k="x"' + (fils.length ? '' : ' disabled') + '>Enlever le dernier fil</button>'; pret(fils.length > 1);
    };
    g.verifier(function () { var r = G.boucleFermee(q.pieces, fils), bien = r === 'oui'; if (bien) { marche = true; de = null; m(); } g.juger(bien, function () { fils = q.sol.slice(); marche = true; de = null; m(); }); if (!bien) g.conseil(DIT[r]); }); m();
    g.toucher(z, function (k) {
      if (k === 'x') { fils.pop(); de = null; } else { k = +k; if (de === null) de = k; else { if (de !== k) { var j = -1; fils.forEach(function (f, i) { if (f.indexOf(de) >= 0 && f.indexOf(k) >= 0) j = i; }); if (j >= 0) fils.splice(j, 1); else if (fils.length < 8) fils.push([de, k]); } de = null; } } g.tic(); m(); var b = z.querySelector('[data-k="' + k + '"]'); if (b && b.focus) b.focus({ preventScroll: true });
    });
  };
  G.outils = (G.outils || []).concat('boucleFermee'); if (typeof module === 'object' && module.exports) module.exports = G;
})(typeof window === 'undefined' ? global : window);
