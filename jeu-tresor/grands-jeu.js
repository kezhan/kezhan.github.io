// La carte au trésor : l'affichage des grandes îles (grands.js). Chaque module reçoit les outils communs de jeu.js : « T ».
(function () {
  'use strict';
  var D = window.TRESOR_DONNEES, X = window.TRESOR_DESSINS, G = window.TRESOR_GRANDS, L = G.LETTRES;
  var COUL = ['#d8443a', '#1f5fae', '#1f8a5b'], TERRES = ['#dff0c8', '#c3e2a1', '#e9d58c', '#dcb277', '#c68f5c'];
  function poly(p) { return p.map(function (c) { return c[0] + ',' + c[1]; }).join(' '); }

  window.TRESOR_MODULES = function (M, T) {
    var el = T.el, apres = T.apres, consigne = T.consigne, pareil = T.pareil;
    function dessin(vb, d, dit) { return el('div', 'planG', '<svg viewBox="0 0 ' + vb + '" role="img" aria-label="' + dit + '">' + d + '</svg>'); }
    function sym(nom, x, y, t) { return X.sym(nom).replace('<svg', '<svg x="' + (x - t / 2) + '" y="' + (y - t / 2) + '" width="' + t + '" height="' + t + '"'); }
    function texte(t, x, y, taille, coul, plus) { return '<text x="' + x + '" y="' + y + '" font-size="' + taille + '" fill="' + (coul || '#3a2a1c') + '"' + (plus || '') + '>' + t + '</text>'; }
    function pastille(t, x, y, coul) { return '<g class="pt' + t + '"><circle cx="' + x + '" cy="' + y + '" r="3.7" fill="' + (coul || '#3a2a1c') + '" stroke="#fff" stroke-width=".9"/>' + texte(t, x, y + 0.2, 5, '#fff') + '</g>'; }
    // des réponses à toucher : chaque erreur a son explication, la bonne réponse aussi
    function repondre(ou, def, cls, api, o) {
      var fini = false, aide = o.aide, R = T.boutons(def.choix.map(function (c) { return o.dessus ? o.dessus(c) : c.t; }), cls, function (i, b) {
        if (fini || b.disabled) return;
        if (i === def.reponse) { fini = true; b.classList.add('trouve'); T.son.bon(); aide.classList.add('juste'); aide.textContent = def.pourquoi; if (o.juste) o.juste(); T.ajuster(); apres(3200, api.ok); return; }
        api.erreur(b); b.disabled = true; b.classList.add('eteint'); aide.textContent = def.choix[i].aide; if (o.faux) o.faux(i); T.ajuster();
      });
      R.b.forEach(function (b, i) { b.dataset.n = i; if (o.dit) b.setAttribute('aria-label', o.dit(def.choix[i], i)); });
      ou.appendChild(R.el); return R;
    }

    // ---------- la rose à huit branches, ou graduée en degrés ----------
    function rose8(degres) {
      var s = '<circle r="58" fill="#fff7e3" stroke="#8a5a2b" stroke-width="3"/><path d="M0-34 7 0H-7z" fill="#d8443a"/><path d="M0 34 7 0H-7z" fill="#3a2a1c"/><path d="M-' + (degres ? 24 : 34) + ' 0 0-7V7zM' + (degres ? 24 : 34) + ' 0 0-7V7z" fill="#a58a5c"/>', i, a, p, t;
      for (i = 0; i < 8; i++) {
        a = i * Math.PI / 4; p = [(degres && i % 4 === 2 ? 40 : 47) * Math.sin(a), -47 * Math.cos(a)];
        if (i % 2) s += '<path d="M' + 7 * Math.sin(a) + ' ' + -7 * Math.cos(a) + 'L' + 30 * Math.sin(a) + ' ' + -30 * Math.cos(a) + '" stroke="#a58a5c" stroke-width="4" stroke-linecap="round"/>';
        t = degres ? i % 2 ? '' : i * 45 + '°' : ['N', 'NE', 'E', 'SE', 'S', 'SO', 'O', 'NO'][i];
        if (t) s += '<text x="' + p[0].toFixed(1) + '" y="' + p[1].toFixed(1) + '"' + (i ? '' : ' class="n"') + ' style="font-size:' + (degres ? 14 : i % 2 ? 13 : 18) + 'px">' + t + '</text>';
        else s += '<circle cx="' + p[0].toFixed(1) + '" cy="' + p[1].toFixed(1) + '" r="3.4" fill="#d8443a"/>';
      }
      return '<svg class="rose" viewBox="-60 -60 120 120" role="img" aria-label="' + (degres ? 'La rose des caps : 0 degré au nord, 90 à l’est, 180 au sud, 270 à l’ouest' : 'La rose des huit vents : nord, nord-est, est, sud-est, sud, sud-ouest, ouest, nord-ouest') + '">' + s + '</svg>';
    }
    function ordre(j, degres) { return '<b>' + j.n + '</b> case' + (j.n > 1 ? 's' : '') + (degres ? ', cap <b>' + j.d * 45 + '°</b>' : ' vers <b>' + G.NOMS8[j.d] + '</b>'); }
    function conseil(j, degres) {
      if (degres) return j.d ? 'Pars du nord, à 0°, et tourne vers la droite. ' + j.d * 45 + '°, c’est vers ' + G.NOMS8[j.d] + '.' : 'Le cap 0°, c’est tout droit vers le nord.';
      return j.d % 2 ? G.NOMS8[j.d].replace('le ', 'Le ') + ' est entre ' + G.NOMS8[j.d > 3 && j.d < 7 || j.d === 3 ? 4 : 0] + ' et ' + G.NOMS8[j.d < 4 ? 2 : 6] + ' : on avance en diagonale.' : 'Vers ' + G.NOMS8[j.d] + ', on avance tout droit, sans diagonale.';
    }

    M.vents = function (def, z, api) {
      var K = T.cadre(z, def.degres ? 'Le journal de bord' : 'Les ordres de marche'), ol = el('ol', 'ordres'), boite = el('div', 'boiteRose', rose8(def.degres)), aide = T.aideT(), fautes = 0, fini = false, Gr;
      consigne(def.degres ? 'Un cap se lit en degrés : 0° au nord, puis on tourne vers la droite. Touche la case où Lison arrive.' : 'Il y a huit directions sur la boussole. Lis les ordres, puis touche la case où Lison arrive.');
      def.legs.forEach(function (j) { ol.appendChild(el('li', '', ordre(j, def.degres))); });
      K.outil.appendChild(boite); K.outil.appendChild(ol);
      Gr = T.ile(def, { surCase: function (x, y, c) {
        var n;
        if (fini) return;
        if (pareil([x, y], def.arrivee)) { fini = true; Gr.efface('aide'); c.classList.remove('halo'); aide.textContent = ''; T.ajuster(); T.son.bon(); T.promener(Gr, def.chemin, function () { Gr.pose(def.arrivee, X.coffre(true), 'pose'); T.son.ouvre(); apres(1300, api.ok); }, true); return; }
        fautes++; api.erreur(c); Gr.efface('aide'); n = Math.min(fautes, def.legs.length) - 1;
        Gr.ligne(def.chemin.slice(0, def.legs.slice(0, n + 1).reduce(function (s, j) { return s + j.n; }, 0) + 1), 'aide');   // une ligne droite de plus à chaque erreur
        [].forEach.call(ol.children, function (l, i) { l.classList.toggle('vise', i === n); }); aide.textContent = conseil(def.legs[n], def.degres); T.ajuster();
        if (fautes >= 3) Gr.case(def.arrivee).classList.add('halo');
      } });
      Gr.case(def.depart).classList.add('depart'); Gr.pion(def.depart); K.travail.appendChild(Gr.el); K.travail.appendChild(aide);
    };

    M.cap = function (def, z, api) {
      var K = T.cadre(z, def.retour ? 'Le cap du retour' : 'Le bon cap'), aide = T.aideT(), Gr;
      consigne(def.retour ? 'Lison est allée jusqu’à la croix, cap ' + def.d * 45 + '°. Quel cap pour <b>revenir</b> au départ ?' : 'Lison part de la case rouge et va tout droit jusqu’à la croix. Quel est son cap ?');
      K.outil.appendChild(el('div', 'boiteRose', rose8(true)));
      Gr = T.ile(def, { fixe: true }); Gr.ligne(def.chemin, 'route'); Gr.pose(def.arrivee, X.croix()); Gr.case(def.depart).classList.add('depart'); Gr.pion(def.retour ? def.arrivee : def.depart);
      repondre(K.outil, def, 'nombres', api, { aide: aide, juste: function () { T.promener(Gr, def.retour ? def.chemin.slice().reverse() : def.chemin, function () {}, true); } });
      K.travail.appendChild(Gr.el); K.travail.appendChild(aide);
    };

    // ---------- la règle graduée ----------
    M.regle = function (def, z, api) {
      var K = T.cadre(z, 'L’échelle de la carte'), aide = T.aideT(), S = D.symboles, a = S[def.a], b = S[def.b], xa = 10 + def.zero * 10, xb = xa + def.cm * 10, s, i, P;
      if (def.mode === 'detail') {
        consigne('Trois cartes de la même île. Laquelle montre <b>le plus de détails</b> ?'); K.outil.appendChild(el('p', 'rappel', '1/1 000 veut dire : 1 cm sur la carte représente 1 000 cm en vrai.'));
        P = el('div', 'cartes3'); K.travail.appendChild(P); repondre(P, def, 'nombres echelles', api, { aide: aide }); K.travail.appendChild(aide); return;
      }
      if (def.mode === 'carte') consigne('En vrai, il y a <b>' + def.km + ' km</b> entre ' + a.le + ' et ' + b.le + '. Combien de centimètres sur la carte ?');
      else consigne('Quelle distance y a-t-il <b>en vrai</b> entre ' + a.le + ' et ' + b.le + ' ?');
      K.outil.appendChild(el('div', 'regle cm', def.mode === 'fraction' ? '<span>Échelle : <b>1/' + G.fr(def.deno) + '</b><br>1 cm sur la carte = ' + G.fr(def.deno) + ' cm en vrai</span>' : '<i></i><span>1 cm = <b>' + def.unite + ' km</b></span>'));
      s = '<path d="M4 26C6 8 34 5 62 6s60 2 62 20-24 17-60 17S2 44 4 26z" fill="#dff0c8" stroke="#8fbf7a" stroke-width="1.2"/>';
      if (def.mode !== 'carte') s += '<path class="cote" d="M' + xa + ' 22V48M' + xb + ' 22V48" /><path d="M' + xa + ' 34H' + xb + '" class="mesure"/>' + sym(def.b, xb, 17, 15);
      else s += '<g class="arrive" opacity="0"><path class="cote" d="M' + xa + ' 22V48M' + xb + ' 22V48"/><path d="M' + xa + ' 34H' + xb + '" class="mesure"/>' + sym(def.b, xb, 17, 15) + '</g>';
      s += sym(def.a, xa, 17, 15) + '<rect x="4" y="47" width="122" height="20" rx="2" fill="#f4b72b" stroke="#b77c12"/>';
      for (i = 0; i <= 11; i++) s += '<path d="M' + (10 + i * 10) + ' 47v7' + (i < 11 ? 'M' + (15 + i * 10) + ' 47v4' : '') + '" stroke="#3a2a1c" stroke-width=".9"/>' + texte(i, 10 + i * 10, 60, 7);
      P = dessin('130 70', s, 'Une règle graduée en centimètres sous la carte'); K.travail.appendChild(P); K.travail.appendChild(aide);
      repondre(K.outil, def, 'nombres', api, { aide: aide, juste: function () { var g = P.querySelector('.arrive'); if (g) g.setAttribute('opacity', 1); } });
    };

    // ---------- les cercles ----------
    M.cercles = function (def, z, api) {
      var K = T.cadre(z, 'Les indices'), aide = T.aideT(), ol = el('ol', 'indices compas'), s = '', i, P, moins = def.mode === 'moins', bs = [];
      function phrase(l, i) { return (moins ? i ? 'à plus de ' : 'à moins de ' : 'à ') + l.r + ' km ' + D.symboles[l.s].du; }
      consigne('Où est le trésor ? Touche un indice : le compas trace son cercle. Puis choisis le bon point.');
      function trace(i) { P.querySelectorAll('.cercle')[i].classList.add('la'); bs[i].setAttribute('aria-pressed', 'true'); }
      def.lieux.forEach(function (l, i) {
        var li = el('li'), b = el('button', 'indice i' + i, X.sym(l.s) + '<span>' + phrase(l, i).replace(/(\d+ km)/, '<b>$1</b>') + '</span>'); b.setAttribute('aria-pressed', 'false'); b.setAttribute('aria-label', 'Tracer le cercle : ' + phrase(l, i));
        b.addEventListener('click', function () { T.audio(); T.son.tap(); trace(i); }); bs.push(b); li.appendChild(b); ol.appendChild(li);
      });
      K.outil.appendChild(ol);
      for (i = 0; i <= def.W; i++) s += 'M' + i * 10 + ' 0V' + def.H * 10; for (i = 0; i <= def.H; i++) s += 'M0 ' + i * 10 + 'H' + def.W * 10;
      s = '<clipPath id="bordCarte"><rect width="90" height="60"/></clipPath><rect width="90" height="60" fill="#f8edc9"/><path d="' + s + '" stroke="#b39563" stroke-width=".3"/>';
      s += '<g clip-path="url(#bordCarte)">';
      def.lieux.forEach(function (l, i) { s += '<circle class="cercle" cx="' + l.p[0] * 10 + '" cy="' + l.p[1] * 10 + '" r="' + l.r * 10 + '" pathLength="100" stroke="' + COUL[i] + '"' + (moins ? ' fill="' + COUL[i] + '" fill-opacity=".14"' : ' fill="none"') + '/>'; });
      s += '</g>';
      def.lieux.forEach(function (l, i) { s += '<circle cx="' + l.p[0] * 10 + '" cy="' + l.p[1] * 10 + '" r="6" fill="#fff" stroke="' + COUL[i] + '" stroke-width="1"/>' + sym(l.s, l.p[0] * 10, l.p[1] * 10, 8); });
      def.points.forEach(function (p, i) { s += pastille(L[i], p[0] * 10, p[1] * 10); });
      P = dessin('90 60', s, 'Une carte avec les lieux et les points A, B, C et D. Un carreau vaut un kilomètre.');
      def.choix = def.points.map(function (p, i) {
        var j = def.fautifs[i], l = j < 0 ? null : def.lieux[j]; if (!l) return { t: L[i] };
        return { t: L[i], aide: moins ? 'Le point ' + L[i] + (j ? ' est dans le cercle : il est à moins de ' : ' est hors du cercle : il est à plus de ') + l.r + ' km ' + D.symboles[l.s].du + '.' : 'Le point ' + L[i] + ' n’est pas sur le cercle : il n’est pas à ' + l.r + ' km ' + D.symboles[l.s].du + '.' };
      });
      def.pourquoi = moins ? 'Le point ' + L[def.reponse] + ' est dans le premier cercle et hors du second.' : def.lieux.length > 2 ? 'Deux cercles se croisent en deux points. Le troisième montre le bon !' : 'Le point ' + L[def.reponse] + ' est sur les deux cercles à la fois.';
      repondre(K.outil, def, 'chiffres lettres', api, { aide: aide, dit: function (c) { return 'Point ' + c.t; }, faux: function (i) { trace(def.fautifs[i]); var g = P.querySelector('.pt' + L[i]); g.setAttribute('opacity', '.35'); }, juste: function () { def.lieux.forEach(function (l, i) { trace(i); }); P.querySelector('.pt' + L[def.reponse] + ' circle').setAttribute('fill', '#1f8a5b'); } });
      K.outil.appendChild(el('p', 'rappel', '1 carreau = 1 km')); K.travail.appendChild(P); K.travail.appendChild(aide);
    };

    // ---------- les courbes de niveau ----------
    function relief(cp, ec, haut) {   // la montagne vue de côté
      var y = function (h) { return 34 - h * 8; }, s = '', h;
      for (h = 0; h <= 3; h++) s += '<path d="M2 ' + y(h) + 'H98" stroke="#b39563" stroke-width=".5" stroke-dasharray="2 1.5"/>';
      return '<svg viewBox="0 0 100 38" aria-hidden="true">' + s + '<polygon points="' + poly([[cp[0][0], y(0)]].concat(cp.map(function (p) { return [p[0], y(p[1])]; }))) + '" fill="#c68f5c" stroke="#5a3a22" stroke-width="1.6" stroke-linejoin="round"/></svg>';
    }
    M.niveaux = function (def, z, api) {
      var K = T.cadre(z, 'Les lignes d’altitude'), aide = T.aideT(), s = '', P, m = def.mode, o = { aide: aide }, g;
      K.outil.appendChild(el('p', 'rappel', m === 'profil' ? 'Vue d’en haut, puis coupée de gauche à droite.' : m === 'pente' ? 'Lignes serrées ou écartées ? Regarde bien.' : 'Rivage : 0 m. À chaque ligne, on monte de <b>' + def.ecart + ' m</b>.'));
      if (m === 'altitude') consigne('Tous les points d’une ligne sont à la même hauteur. À quelle altitude est <b>la croix</b> ?');
      else if (m === 'pente') consigne(def.douce ? 'Trois sentiers montent au sommet. Lequel a la pente <b>la plus douce</b> ?' : 'Trois sentiers montent au sommet. Lequel est <b>le plus raide</b> ?');
      else consigne('On coupe la montagne en suivant le trait rouge. Que voit-on <b>de côté</b> ?');
      def.lignes.forEach(function (l) { s += '<ellipse cx="' + l.x + '" cy="' + l.y + '" rx="' + (l.r || l.rx) + '" ry="' + (l.r || l.ry) + '" fill="' + TERRES[l.h == null ? def.lignes.indexOf(l) : l.h] + '" stroke="#8a5a2b" stroke-width=".7"/>'; });
      if (m === 'altitude') {
        g = def.plaque * Math.PI / 180;
        def.etiquettes.forEach(function (k) { var l = def.lignes[k]; var u = Math.cos(g); s += texte(k * def.ecart + ' m', (l.x + l.r * u + (k ? 0 : 7 * u)).toFixed(1), (l.y + l.r * Math.sin(g)).toFixed(1), 4.6, '#5a3a22', ' class="plaque"'); });
        s += '<path d="M' + (def.point[0] - 2) + ' ' + (def.point[1] - 2) + 'l4 4m0-4l-4 4" stroke="#d8443a" stroke-width="1.5" stroke-linecap="round"/>';
      } else if (m === 'pente') {
        def.departs.forEach(function (p, i) { var c = def.lignes[0], d = [p[0] - c.x, p[1] - c.y]; s += '<path d="M' + p + 'L' + def.sommet + '" stroke="#3a2a1c" stroke-width="1.1" stroke-dasharray="2 1.6"/>' + pastille(L[i], c.x + d[0] * 1.17, c.y + d[1] * 1.17, COUL[0]); });
        s += '<path d="M' + def.sommet[0] + ' ' + (def.sommet[1] - 2.6) + 'l2.8 4.6h-5.6z" fill="#3a2a1c"/>';
      } else s += '<path d="M2 30H98" stroke="#d8443a" stroke-width="1" stroke-dasharray="3 1.6"/>';
      P = dessin(m === 'profil' ? '100 60' : '100 76', s, 'Une montagne vue d’en haut, avec ses lignes d’altitude'); K.travail.appendChild(P);
      if (m === 'profil') { o.dessus = function (c) { return relief(c.coupe) + '<b>' + c.t + '</b>'; }; o.dit = function (c) { return 'Profil ' + c.t; }; }
      repondre(K.outil, def, m === 'profil' ? 'profils' : m === 'pente' ? 'chiffres lettres' : def.entre ? 'longues' : 'nombres', api, o); K.travail.appendChild(aide);
    };

    // ---------- un repère autour de zéro ----------
    M.repere = function (def, z, api) {
      var K = T.cadre(z, def.geo ? 'Latitude et longitude' : 'Le point de rendez-vous'), w = def.w, h = def.h, mx = w / 2, my = h / 2, lis = def.mode === 'lis', aide = T.aideT(), fautes = 0, fini = false, Gr, i, s = '', ici = [def.cible[0] + mx, my - def.cible[1]], bas = [], gau = [], c = def.cible;
      function nom(p) { return def.geo ? G.nomGeo(p, def.unite) : G.nomRel(p); }
      function aider() {
        if (fautes >= 1) { Gr.gauche.children[ici[1]].classList.add('vise'); Gr.ligne([[0, ici[1]], [w, ici[1]]], 'aide ay'); }
        if (fautes >= 2) { Gr.bas.children[ici[0]].classList.add('vise'); Gr.ligne([[ici[0], 0], [ici[0], h]], 'aide ax'); }
        if (fautes >= 3 && !lis) Gr.case(ici).classList.add('halo');
      }
      for (i = -mx; i <= mx; i++) bas.push(def.geo ? Math.abs(i) * def.unite + '°' + (i ? i > 0 ? ' E' : ' O' : '') : G.signe(i));
      for (i = my; i >= -my; i--) gau.push(def.geo ? Math.abs(i) * def.unite + '°' + (i ? i > 0 ? ' N' : ' S' : '') : G.signe(i));
      Gr = T.grille({ w: w + 1, h: h + 1, cls: 'noeuds zero' + (def.geo ? ' geo' : ''), large: def.geo ? 0.85 : 0.62, bas: bas, gauche: gau, fixe: lis, dans: function () { return '<i class="pt"></i>'; }, nom: function (x, y) { return 'Point ' + nom([x - mx, my - y]); },
        surCase: function (x, y, k) {
          var p = [x - mx, my - y];
          if (fini) return;
          if (pareil([x, y], ici)) { fini = true; k.classList.remove('halo'); Gr.pose(ici, X.drapeau(), 'drapeauP pose'); T.son.bon(); aide.classList.add('juste'); aide.textContent = 'Oui, c’est ' + def.nom + '.'; T.ajuster(); apres(1800, api.ok); return; }
          fautes++; api.erreur(k);
          if (def.geo) aide.textContent = 'Ici, c’est ' + nom(p) + '. ' + (fautes < 2 ? 'Commence par la latitude : ' + (c[1] > 0 ? 'au nord' : 'au sud') + ' de l’équateur.' : 'Puis la longitude : ' + (c[0] > 0 ? 'à l’est, donc à droite' : 'à l’ouest, donc à gauche') + '.');
          else aide.textContent = 'Ici, c’est ' + nom(p) + '. ' + (fautes < 2 ? 'Le premier nombre est ' + (c[0] < 0 ? 'négatif : va à gauche' : 'positif : va à droite') + ' de zéro.' : 'Le second est ' + (c[1] < 0 ? 'négatif : descends' : 'positif : monte') + '.');
          aider(); T.ajuster();
        } });
      for (i = 0; i <= w; i++) s += 'M' + (i + 0.5) + ' .5V' + (h + 0.5); for (i = 0; i <= h; i++) s += 'M.5 ' + (i + 0.5) + 'H' + (w + 0.5);
      Gr.trace.innerHTML = '<path class="lignes" d="' + s + '"/><path class="axe" d="M' + (mx + 0.5) + ' .2V' + (h + 0.8) + '"/><path class="axe" d="M.2 ' + (my + 0.5) + 'H' + (w + 0.8) + '"/>';
      K.outil.appendChild(el('p', 'rappel', def.geo ? '<b class="cy">Latitude</b> : nord ou sud de l’équateur.<br><b class="cx">Longitude</b> : est ou ouest du méridien de Greenwich.' : 'Le <b class="cx">premier nombre</b> : à droite (+) ou à gauche (−).<br>Le <b class="cy">second</b> : en haut (+) ou en bas (−).'));
      if (lis) {
        consigne(def.geo ? 'Le drapeau flotte sur une île. Quelle est sa position ?' : 'Le drapeau flotte sur un point. Lequel ?'); Gr.pose(ici, X.drapeau(), 'drapeauP');
        repondre(K.outil, def, 'points', api, { aide: aide, faux: function () { fautes++; aider(); } });
      } else {
        consigne((def.geo ? 'Le trésor est à <b>' : 'Plante le drapeau au point <b>') + def.nom + '</b>.' + (def.geo ? ' Touche ce point.' : ''));
        K.outil.insertBefore(el('div', 'grosPoint' + (def.geo ? ' geo' : ''), def.nom), K.outil.lastChild);
      }
      K.travail.appendChild(Gr.el); K.travail.appendChild(aide);
    };

    // ---------- trois indices, un seul lieu ----------
    M.indices = function (def, z, api) {
      var K = T.cadre(z, 'Le trésor est…'), aide = T.aideT(), ol = el('ol', 'indices trois'), Gr, R, places = def.syms.map(function (s) { return [s.x, s.y]; });
      consigne('Cinq cachettes, trois indices. Une seule cachette va avec <b>les trois</b> : laquelle ?');
      def.ind.forEach(function (i) { ol.appendChild(el('li', '', '<span>' + i.t + '</span>')); });
      def.choix = def.points.map(function (p, n) {
        var j = def.ind.findIndex(function (i) { return !G.vrai(i, p, places); });
        return { t: L[n], j: j, aide: j < 0 ? '' : 'Relis l’indice ' + (j + 1) + ' : ' + L[n] + ' n’est pas ' + def.ind[j].t + '.' };
      });
      def.pourquoi = L[def.reponse] + ' est la seule cachette qui va avec les trois indices.';
      K.outil.appendChild(el('div', 'boiteRose petite', X.rose(0))); K.outil.appendChild(ol);
      Gr = T.ile(def, { surCase: function (x, y) { var n = def.points.findIndex(function (p) { return pareil(p, [x, y]); }); if (n >= 0) R.b[n].click(); } });
      def.points.forEach(function (p, i) { Gr.pose(p, '<b class="lettreR r1">' + L[i] + '</b>'); });
      R = repondre(K.outil, def, 'chiffres lettres', api, { aide: aide, dit: function (c) { return 'Cachette ' + c.t; },
        faux: function (i) { [].forEach.call(ol.children, function (li, k) { li.classList.toggle('ici', k === def.choix[i].j); }); Gr.case(def.points[i]).querySelector('.objet').classList.add('eteint'); },
        juste: function () { Gr.case(def.points[def.reponse]).classList.add('trouve'); Gr.case(def.points[def.reponse]).querySelector('.objet').innerHTML = X.coffre(true); T.son.ouvre(); } });
      K.travail.appendChild(Gr.el); K.travail.appendChild(aide);
    };
  };
})();
