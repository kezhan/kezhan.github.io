/* Un accueil qui est un lieu : la scène remplit l'écran, les entrées sont des choses de la scène, et l'on touche le reste pour voir ce qui se passe.
 * Chaque jeu dessine le sien (jeu-X/accueil.js) ; ici, seulement ce qui est commun : la taille, les couches, le toucher.
 *   Lieu({ dessine: function (T) { return { fond, objets, devant, places } }, touche: function (nom, elt) {} })
 *   T : { W, H, debout, px, barre }, une feuille de 600 de haut couchée, 400 de large debout, étirée à l'écran sans rien couper.
 *   objets : { n: nom à toucher (sans nom : décor), x, y, w, h, vb, s: dessin, c: classe d'animation, st: style, duree: de la réponse }. Chacun est sa propre couche :
 *   une vieille tablette ne redessine pas toute la scène quand un colis avance.
 *   places : { sélecteur: [x, y, w, h] }, pour le titre et les entrées, qui restent du vrai texte et de vrais boutons. */
(function () {
  'use strict';
  var Lieu = window.Lieu = function (o) {
    var hote = document.getElementById('accueil'), derriere = document.createElement('div'), devant = document.createElement('div'), taille = '', attente = 0;
    hote.classList.add('lieu'); derriere.className = 'plans'; devant.className = 'plans devant';
    derriere.setAttribute('aria-hidden', 'true'); devant.setAttribute('aria-hidden', 'true');
    hote.insertBefore(derriere, hote.firstChild); hote.appendChild(devant);
    function poser() {
      var w = hote.clientWidth, h = hote.clientHeight; if (!w || !h || taille === w + 'x' + h) return; taille = w + 'x' + h;
      var debout = h > w, k = debout ? Math.max(400 / w, 690 / h) : Math.max(600 / h, 800 / w), T = { W: w * k, H: h * k, debout: debout, px: k }, barre = document.getElementById('barre');
      T.barre = Math.max(56, barre ? barre.getBoundingClientRect().bottom + 6 : 0) * k;      // sous les boutons du haut
      function pc(b) { return 'left:' + b[0] / T.W * 100 + '%;top:' + b[1] / T.H * 100 + '%;width:' + b[2] / T.W * 100 + '%;height:' + b[3] / T.H * 100 + '%'; }
      function plan(s) { return s ? '<svg class="lieu-plan" viewBox="0 0 ' + T.W + ' ' + T.H + '" focusable="false">' + s + '</svg>' : ''; }
      function objet(q) { return '<svg class="o' + (q.c ? ' ' + q.c : '') + (q.n ? '' : ' muet') + '"' + (q.n ? ' data-o="' + q.n + '"' + (q.duree ? ' data-duree="' + q.duree + '"' : '') : '') + ' viewBox="' + (q.vb || '0 0 100 100') + '" focusable="false" style="' + pc([q.x, q.y, q.w, q.h]) + (q.st ? ';' + q.st : '') + '">' + q.s + '</svg>'; }
      var S = o.dessine(T);
      derriere.innerHTML = plan(S.fond) + S.objets.map(objet).join(''); devant.innerHTML = plan(S.devant) + (S.objetsDevant || []).map(objet).join('');
      hote.style.setProperty('--k', 1 / k + 'px');      // une unité de la feuille, en pixels
      hote.classList.toggle('debout', debout);
      Object.keys(S.places).forEach(function (s) { var e = hote.querySelector(s); if (e) e.style.cssText = pc(S.places[s]); });
    }
    hote.addEventListener('click', function (ev) {
      var e = ev.target.closest && ev.target.closest('[data-o]'); if (!e) return;
      e.classList.remove('vif'); void e.getBoundingClientRect(); e.classList.add('vif');
      clearTimeout(e.minuterie); e.minuterie = setTimeout(function () { e.classList.remove('vif'); }, +e.getAttribute('data-duree') || 1600);
      if (o.touche) o.touche(e.getAttribute('data-o'), e);
    });
    function bientot() { clearTimeout(attente); attente = setTimeout(poser, 40); }
    window.addEventListener('resize', bientot); if (window.ResizeObserver) new ResizeObserver(bientot).observe(hote);
    poser(); return poser;
  };
  /* La suite du lieu, derrière les autres écrans : Lieu.dedans({ bureau: function (T) { return dessin }, jeu: …, fete: … }, '#liste').
   *   Un seul dessin immobile, refait quand l'écran change. T.boite('#x') : où est un élément de la page, dans la feuille, pour dessiner autour. */
  Lieu.dedans = function (ecrans, guette) {
    var fond = document.createElement('div'), fait = '', attente = 0; fond.className = 'dedans'; document.getElementById('decor').appendChild(fond);
    function poser() {
      var f = ecrans[document.body.dataset.ecran], w = window.innerWidth, h = window.innerHeight; fond.hidden = !f; if (!f || !w || !h) return;
      var debout = h > w, k = debout ? Math.max(400 / w, 690 / h) : Math.max(600 / h, 800 / w), T = { W: w * k, H: h * k, debout: debout, px: k, serie: document.body.dataset.serie || document.body.dataset.age };
      T.boite = function (s) { var e = document.querySelector(s), b = e && e.getBoundingClientRect(); return b && b.width ? { x: b.left * k, y: b.top * k, w: b.width * k, h: b.height * k } : null; };
      T.boites = function (s) { return [].map.call(document.querySelectorAll(s), function (e) { var b = e.getBoundingClientRect(); return { x: b.left * k, y: b.top * k, w: b.width * k, h: b.height * k }; }); };
      var d = '<svg viewBox="0 0 ' + T.W + ' ' + T.H + '" focusable="false">' + f(T) + '</svg>'; if (d !== fait) fond.innerHTML = fait = d;
    }
    function bientot() { clearTimeout(attente); attente = setTimeout(poser, 40); }
    new MutationObserver(poser).observe(document.body, { attributes: true, attributeFilter: ['data-ecran'] });
    var e = guette && document.querySelector(guette); if (e) { new MutationObserver(poser).observe(e, { childList: true }); if (window.ResizeObserver) new ResizeObserver(bientot).observe(e); }
    window.addEventListener('resize', bientot); if (document.fonts && document.fonts.ready) document.fonts.ready.then(poser);
    poser();
  };
  // les outils de dessin communs aux cinq scènes ; l'encre est celle du jeu. Une épaisseur de 0 : pas de contour.
  Lieu.outils = function (E) {
    function S(w) { return ' stroke="' + E + '" stroke-width="' + (w || 3) + '" stroke-linejoin="round" stroke-linecap="round"'; }
    return {
      S: S,
      r: function (x, y, w, h, f, rx, s) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 0) + '" fill="' + f + '"' + (s === 0 ? '' : S(s)) + '/>'; },
      p: function (d, f, s) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (s === 0 ? '' : S(s)) + '/>'; },
      l: function (d, coul, w, plus) { return '<path d="' + d + '" fill="none" stroke="' + (coul || E) + '" stroke-width="' + (w || 3) + '" stroke-linecap="round" stroke-linejoin="round"' + (plus || '') + '/>'; },
      c: function (x, y, k, f, s) { return '<circle cx="' + x + '" cy="' + y + '" r="' + k + '" fill="' + f + '"' + (s === 0 ? '' : S(s)) + '/>'; },
      el: function (x, y, a, b, f, s) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (s === 0 ? '' : S(s)) + '/>'; },
      t: function (x, y, k, mot, f, a) { return '<text x="' + x + '" y="' + y + '" font-size="' + k + '" fill="' + f + '" stroke="none" text-anchor="' + (a || 'middle') + '">' + mot + '</text>'; },
      pose: function (x, y, e, d) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + e + ')">' + d + '</g>'; },
      degrade: function (id, l) { return '<linearGradient id="' + id + '" x1="0" y1="0" x2="0" y2="1">' + l.map(function (x) { return '<stop offset="' + x[0] + '" stop-color="' + x[1] + '"' + (x[2] === undefined ? '' : ' stop-opacity="' + x[2] + '"') + '/>'; }).join('') + '</linearGradient>'; },
      hasard: function (n) { var x = Math.sin(n * 127.1) * 43758.5; return x - Math.floor(x); }      // toujours le même tirage : la scène ne change pas quand on tourne l'écran
    };
  };
})();
