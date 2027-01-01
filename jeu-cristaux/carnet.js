/* Le carnet de savant (mon idée, un dessin par jour, ce que j'ai trouvé) et les deux recettes à faire en vrai. Tout reste sur l'appareil, dans cristaux-v1-journal. */
(function () {
  'use strict';
  var D = window.Donnees, I = window.Images, Son = window.Son, L = window.Labo = window.Labo || {}, JOURS = 14, TRAITS = 160, COULEURS = [['#2b3a8c', 'bleu'], ['#1f9e86', 'vert'], ['#e2603a', 'orange'], ['#1d2036', 'noir']];
  function C() {      // le carnet, remis d'aplomb s'il est abîmé
    var c = L.J.carnet = L.objet(L.J.carnet), d = L.objet(c.dessins); c.dessins = {}; Object.keys(d).forEach(function (k) { if (+k >= 1 && +k <= JOURS && Array.isArray(d[k])) c.dessins[k] = d[k].filter(function (t) { return Array.isArray(t) && typeof t[0] === 'number' && COULEURS[t[0]] && t.every(function (x) { return typeof x === 'number' && isFinite(x); }); }).slice(0, TRAITS); });
    Object.keys(D.CARNET).forEach(function (k) { if (!D.CARNET[k][1][c[k]]) c[k] = ''; }); c.jour = c.jour >= 1 && c.jour <= JOURS ? Math.floor(c.jour) : 1; c.taille = c.taille >= 0 && c.taille <= 60 ? Math.floor(c.taille) : 0; return c;
  }
  function onglets(l, ici, cl) { return '<div class="onglets ' + (cl || '') + '" role="group">' + l.map(function (x) { return '<button type="button" data-o="' + x[0] + '" aria-pressed="' + (x[0] === ici) + '">' + x[1] + '</button>'; }).join('') + '</div>'; }

  L.carnet = function (page) {
    page = page || 'idee'; var c = C(), P = L.$('#page'); L.ecran('carnet', 'Mon carnet');
    function groupe(k) { return '<fieldset><legend>' + L.insec(D.CARNET[k][0]) + '</legend><div class="choix">' + Object.keys(D.CARNET[k][1]).map(function (v) { return '<button type="button" class="rep" data-k="' + k + '" data-v="' + v + '" aria-pressed="' + (c[k] === v) + '">' + D.CARNET[k][1][v] + '</button>'; }).join('') + '</div></fieldset>'; }
    P.innerHTML = '<div class="feuille">' + L.parle() + onglets([['idee', 'Mon idée'], ['dessin', 'Mes dessins'], ['trouve', 'J’ai trouvé']], page) + '<div id="feuillet"></div></div>'; L.tous('.onglets [data-o]').forEach(function (b) { b.onclick = function () { L.carnet(b.dataset.o); }; });
    var F = L.$('#feuillet'); ({ idee: idee, dessin: dessin, trouve: trouve })[page]();
    function brancher(quand) { L.tous('[data-k]', F).forEach(function (b) { b.onclick = function () { c[b.dataset.k] = b.dataset.v; L.garder(); Son.touche(); L.tous('[data-k="' + b.dataset.k + '"]', F).forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); quand(b); }; }); }
    function idee() { F.innerHTML = groupe('change') + groupe('idee'); L.dit('Avant de commencer, un savant dit son idée. Que changes-tu ? Et que va-t-il se passer ?'); brancher(function (b) { L.dit(b.textContent + '. C’est écrit dans ton carnet.'); }); }
    function trouve() {
      F.innerHTML = groupe('trouve') + '<fieldset><legend>Mon plus gros cristal</legend><div class="mesure"><button type="button" class="rond" id="t-moins" aria-label="Un de moins">' + I.trait('moins') + '</button><output id="taille"></output><button type="button" class="rond" id="t-plus" aria-label="Un de plus">' + I.trait('plus') + '</button></div></fieldset>'; var montre = function () { L.$('#taille').textContent = c.taille + ' mm'; }; montre();
      [['#t-moins', -1], ['#t-plus', 1]].forEach(function (x) { L.$(x[0]).onclick = function () { c.taille = Math.max(0, Math.min(60, c.taille + x[1])); montre(); L.garder(); Son.touche(); }; }); L.dit('Regarde tes vrais cristaux, et mesure le plus gros avec une règle. Qu’as-tu trouvé ?'); brancher(function () { L.dit(D.bilan(c.idee, c.trouve), 'bravo'); });
    }
    function dessin() {
      var couleur = 0, t = null, k, i, h = ''; for (i = 1; i <= JOURS; i++) h += '<button type="button" class="jour" data-j="' + i + '">' + i + '</button>';
      F.innerHTML = '<div class="jours" role="group" aria-label="Le jour">' + h + '</div><div class="ardoise"><canvas id="ardoise" aria-label="Dessine ici avec ton doigt"></canvas></div><div class="crayons">' + COULEURS.map(function (x, n) { return '<button type="button" class="crayon" data-c="' + n + '" style="--c:' + x[0] + '" aria-label="Crayon ' + x[1] + '"></button>'; }).join('') + '<button type="button" class="rond" id="defaire" aria-label="Enlever le dernier trait">' + I.trait('defaire') + '</button><button type="button" class="rond" id="effacer" aria-label="Effacer la page">' + I.trait('gomme') + '</button></div>';
      var A = L.$('#ardoise'), g = A.getContext('2d');
      function traits() { return c.dessins[c.jour] = c.dessins[c.jour] || []; }
      function peindre() {
        var w = A.clientWidth, H = A.clientHeight; k = Math.min(2, window.devicePixelRatio || 1); if (A.width !== Math.round(w * k)) A.width = Math.round(w * k); if (A.height !== Math.round(H * k)) A.height = Math.round(H * k); var e = Math.min(w, H * 1.6) / 1000, x0 = (w - 1000 * e) / 2, y0 = (H - 625 * e) / 2; A.e = [e, x0, y0]; g.setTransform(k, 0, 0, k, 0, 0); g.clearRect(0, 0, w, H); g.strokeStyle = 'rgba(90,110,190,.28)'; g.lineWidth = 1.5; g.beginPath(); g.ellipse(x0 + 500 * e, y0 + 330 * e, 420 * e, 235 * e, 0, 0, 7); g.stroke();
        g.lineCap = g.lineJoin = 'round'; g.lineWidth = Math.max(3, 11 * e); traits().forEach(function (l) { g.strokeStyle = COULEURS[l[0]][0]; g.beginPath(); g.moveTo(x0 + l[1] * e, y0 + l[2] * e); for (var n = 1; n < l.length - 1; n += 2) g.lineTo(x0 + l[n] * e + 0.01, y0 + l[n + 1] * e); g.stroke(); });
      }
      function marques() { L.tous('.jour').forEach(function (b) { b.setAttribute('aria-pressed', +b.dataset.j === c.jour); b.classList.toggle('plein', !!(c.dessins[b.dataset.j] || []).length); }); L.tous('.crayon').forEach(function (b) { b.setAttribute('aria-pressed', +b.dataset.c === couleur); }); }
      function ou(e) { var r = A.getBoundingClientRect(); return [Math.round((e.clientX - r.left - A.e[1]) / A.e[0]), Math.round((e.clientY - r.top - A.e[2]) / A.e[0])]; }
      A.onpointerdown = function (e) { e.preventDefault(); if (traits().length >= TRAITS) { L.dit('Cette page est bien remplie ! Prends la page d’un autre jour.'); return; } try { A.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } t = [couleur].concat(ou(e)); traits().push(t); peindre(); };
      A.onpointermove = function (e) { if (!t || t.length > 600) return; var p = ou(e), n = t.length; if (Math.hypot(p[0] - t[n - 2], p[1] - t[n - 1]) < 6) return; t.push(p[0], p[1]); peindre(); }; A.onpointerup = A.onpointercancel = function () { if (t) { t = null; L.garder(); marques(); } };
      L.tous('.jour').forEach(function (b) { b.onclick = function () { c.jour = +b.dataset.j; L.garder(); marques(); peindre(); Son.dire('Jour ' + c.jour); }; }); L.tous('.crayon').forEach(function (b) { b.onclick = function () { couleur = +b.dataset.c; marques(); }; });
      L.$('#defaire').onclick = function () { traits().pop(); L.garder(); peindre(); marques(); }; L.$('#effacer').onclick = function () { c.dessins[c.jour] = []; L.garder(); peindre(); marques(); };
      marques(); peindre(); L.dit('Un jour, un dessin. Regarde ton cristal avec une loupe, et dessine ce que tu vois vraiment.'); window.addEventListener('resize', function refaire() { if (A.isConnected) peindre(); else window.removeEventListener('resize', refaire); });
    }
  };

  L.vrai = function (id) {
    id = D.RECETTES[id] ? id : 'sel'; var R = D.RECETTES[id], P = L.$('#page'); L.ecran('vrai', 'En vrai'); P.innerHTML = '<div class="feuille">' + L.parle() + onglets([['sel', I.signe('sel') + 'Le sel'], ['sucre', I.signe('sucre') + 'Le sucre']], id) + '<h2>' + R.nom + '</h2><p class="temps">' + R.temps + '</p><ol class="etapes">' + R.etapes.map(function (e, i) { return '<li class="' + e[0] + '"><button type="button" data-e="' + i + '" aria-label="Écouter l’étape ' + (i + 1) + '"><b>' + (i + 1) + '</b>' + I.trait('ecoute') + '</button><p>' + (e[0] ? '<em>' + (e[0] === 'grand' ? 'Avec un grand' : 'Attention') + '</em>' : '') + L.insec(e[1]) + '</p></li>'; }).join('') + '</ol><button type="button" class="c-bouton gros un" id="b-carnet">' + I.trait('suite') + '<span>Mon carnet</span></button><p class="parents">' + L.insec(D.PARENTS) + '</p></div>';
    L.tous('.onglets [data-o]').forEach(function (b) { b.onclick = function () { L.vrai(b.dataset.o); }; }); L.tous('[data-e]').forEach(function (b) { b.onclick = function () { Son.dire(R.etapes[+b.dataset.e][1]); }; }); L.$('#b-carnet').onclick = function () { L.carnet('idee'); };
    L.dit(id === 'sel' ? 'Fais pousser de vrais cristaux de sel, avec un grand. On ne goûte pas !' : 'Le sucre pousse aussi, mais il faut un sirop brûlant : c’est un grand qui s’en occupe. On ne goûte pas !', '', R.etapes.map(function (e) { return e[1]; }).join(' '));
  };
})();
