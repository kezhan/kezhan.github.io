// Le jardin des énigmes : les neuf sortes de casse-tête. Chacun reçoit son parterre (niveaux.js), fabrique son énigme
// avec logique.js, la dessine, écoute le joueur et sait expliquer le raisonnement quand on lui demande de l'aide.
// Chaque fonction renvoie { consigne, indice(), p (l'énigme), detruire() }.
window.CasseTetes = function (ctx) {
  'use strict';
  var L = ctx.L, D = ctx.D, el = ctx.el, son = ctx.son, types = {};
  var hasard = Math.random;

  // ---------- petits outils de français ----------
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function enumere(t) { return t.length < 2 ? t.join('') : t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1]; }
  function couleurDe(f, c, pluriel) { var k = D.COULEURS[c]; return (f === 3 ? k.f : k.nom) + (pluriel ? 's' : ''); }
  function nomPiece(f, c, nb) { return nb ? ['deux', 'trois'][nb - 1] + ' ' + D.FORMES[f].des + ' ' + couleurDe(f, c, true) : D.FORMES[f].un + ' ' + couleurDe(f, c); }
  var DU_FORME = ['du rond', 'du carré', 'du triangle', 'de l’étoile'];
  function jeton(nom, tag, cls) { var j = el(tag || 'span', 'jeton' + (cls ? ' ' + cls : ''), D.etre(nom)); j.style.setProperty('--fond', D.info(nom).fond); return j; }
  function incruste(s, x, y, t, cls) { return s.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + t + '" height="' + t + '" ' + (cls ? 'class="' + cls + '" ' : '')); }
  function bouton(cls, html, label) { var b = el('button', cls, html); b.type = 'button'; if (label) b.setAttribute('aria-label', label); return b; }
  function choisirNoms(sorte, n) {
    if (sorte === 'fleurs') return L.melange(Object.keys(D.FLEURS), hasard).slice(0, n);
    // pour les petites grilles, les quatre animaux les plus faciles à distinguer
    var base = n <= 4 ? ['renard', 'lapin', 'grenouille', 'chouette'] : Object.keys(D.ANIMAUX);
    return L.melange(base, hasard).slice(0, n);
  }
  // L'aide en deux temps : la première fois, elle dit où regarder et comment chercher ; redemandée pour la même case, elle répond.
  function deuxTemps() { var vu = null; return function (cle) { var deja = vu === cle; vu = cle; return deja; }; }
  var REDEMANDE = ' Si tu ne trouves pas, redemande-moi.';
  function secoue(e) { if (!e) return; e.classList.remove('secoue'); void e.offsetWidth; e.classList.add('secoue'); }

  // =====================================================================================================
  // GRILLES
  // =====================================================================================================
  types.grille = function (niv) {
    var age = ctx.age(), p = L.creer(niv, 0, hasard), spec = p.spec, n = spec.n, g = L.grille.copie(p.grille);
    var noms = choisirNoms(niv.jetons, n), cases = [], r, c;
    function info(v) { return D.info(noms[v - 1]); }
    var racine = el('div', 'parterre grille' + (spec.rw ? ' regions' : '')), deja = deuxTemps();
    for (r = 0; r < n; r++) {
      var rang = el('div', 'rang' + (spec.rw && r % spec.rh === spec.rh - 1 && r < n - 1 ? ' rb' : '')); cases.push([]);
      for (c = 0; c < n; c++) {
        var b = bouton('case'); b.dataset.r = r; b.dataset.c = c;
        if (spec.rw) { if ((Math.floor(r / spec.rh) + Math.floor(c / spec.rw)) % 2) b.classList.add('alt'); if (c % spec.rw === spec.rw - 1 && c < n - 1) b.classList.add('rd'); }
        if (g[r][c]) { b.classList.add('fixe'); b.appendChild(jeton(noms[g[r][c] - 1])); b.setAttribute('aria-label', 'Ligne ' + (r + 1) + ', colonne ' + (c + 1) + ' : ' + info(g[r][c]).le); }
        else { b.classList.add('cible'); b.setAttribute('aria-label', 'Ligne ' + (r + 1) + ', colonne ' + (c + 1) + ' : case vide'); }
        rang.appendChild(b); cases[r].push(b);
      }
      racine.appendChild(rang);
    }
    ctx.zone.appendChild(racine);
    noms.forEach(function (nom, k) { var pc = jeton(nom, 'button', 'piece'); pc.type = 'button'; pc.dataset.v = k + 1; pc.setAttribute('aria-label', maj(D.info(nom).le)); ctx.pieces.appendChild(pc); });
    ctx.mesure({ cols: n, rows: n, cadre: true, regions: !!spec.rw, max: age === '4' ? 124 : 104, pmax: age === '4' ? 96 : 80 });

    var LIEU = { ligne: 'cette ligne', colonne: 'cette colonne', region: 'cet enclos' };
    function mettre(r, c, v) {
      g[r][c] = v; var b = cases[r][c]; b.innerHTML = ''; b.appendChild(jeton(noms[v - 1])); b.classList.add('pose', 'joueur');
      b.setAttribute('aria-label', 'Ligne ' + (r + 1) + ', colonne ' + (c + 1) + ' : ' + info(v).le);
      if (age === '4') b.classList.remove('cible');
      son.pose();
      if (g.every(function (l) { return l.every(Boolean); })) { ctx.choisir(null); ctx.gagne(); }
    }
    function oter(r, c) { g[r][c] = 0; var b = cases[r][c]; b.innerHTML = ''; b.classList.remove('pose', 'joueur'); b.setAttribute('aria-label', 'Ligne ' + (r + 1) + ', colonne ' + (c + 1) + ' : case vide'); }
    function poser(piece, cible) {
      var v = +piece.dataset.v, r = +cible.dataset.r, c = +cible.dataset.c, ancien = g[r][c], k;
      if (ancien === v) return;
      g[r][c] = 0; k = L.grille.conflit(g, spec, r, c, v); g[r][c] = ancien;
      if (k) {
        ctx.montre(cases[k.r][k.c], 'montre-b'); ctx.montre(cible, 'montre-c'); secoue(cible);
        ctx.faute('Regarde : il y a déjà ' + info(v).un + ' dans ' + LIEU[k.t] + '.');
      } else if (age === '4' && v !== p.sol[r][c]) {
        secoue(cible);
        // rien ne l'interdit encore, mais ce n'est pas la bonne place : on montre une case dont on peut être sûr
        if (!ctx.faute('Ici, on ne peut pas encore être sûr.')) indice('Ici, on ne peut pas encore être sûr : commençons par une case plus facile. ');
      } else { if (ancien) oter(r, c); mettre(r, c, v); }
    }
    function indice(debut) {
      var prefixe = typeof debut === 'string' ? debut : '', r, c;
      for (r = 0; r < n; r++) for (c = 0; c < n; c++) if (g[r][c] && g[r][c] !== p.sol[r][c]) { oter(r, c); secoue(cases[r][c]); prefixe = 'J’ai retiré ce qui bloquait la suite. '; }
      var s = L.grille.pas(g, spec, 3); if (!s) return;
      var cible = cases[s.r][s.c], le = info(s.v).le, texte, u, dire = deja(s.r + '-' + s.c), manque = niv.jetons === 'fleurs' ? 'Quelle fleur manque ?' : 'Qui manque ?';
      function unite(t, i) { return L.grille.unites(spec).filter(function (x) { return x.t === t && x.i === i; })[0].cases.map(function (q) { return cases[q[0]][q[1]]; }); }
      if (s.type === 'dernier') {
        ctx.montre(unite(s.unite, s.i), 'montre-u');
        texte = dire ? 'Dans ' + LIEU[s.unite] + ', il manque seulement ' + le + ' !' : 'Regarde ' + LIEU[s.unite] + ' : il n’y a plus qu’une case vide. ' + manque;
      } else if (s.type === 'seul') {
        ctx.montre(unite('ligne', s.r).concat(unite('colonne', s.c)), 'montre-u');
        if (age === '4') texte = 'Regarde cette case, sa ligne et sa colonne. ' + (dire ? 'Il y a déjà tous les autres : il ne reste que ' + le + ' !' : manque);
        else {
          var bouts = [];
          if (s.vus.ligne.length) bouts.push('sa ligne a déjà ' + enumere(s.vus.ligne.map(function (v) { return info(v).le; })));
          if (s.vus.colonne.length) bouts.push('sa colonne a déjà ' + enumere(s.vus.colonne.map(function (v) { return info(v).le; })));
          if (s.vus.region.length) bouts.push('son enclos a déjà ' + enumere(s.vus.region.map(function (v) { return info(v).le; })));
          texte = 'Regarde cette case : ' + bouts.join(', ') + '. ' + (dire ? 'Il ne reste que ' + le + '.' : manque);
        }
      } else {
        u = unite(s.unite, s.i); ctx.montre(u, 'montre-u');
        var gardes = {}, nbG = 0;   // les jetons déjà posés qui interdisent les autres cases (le même peut en interdire plusieurs)
        s.bloque.forEach(function (q) { if (q.par) { ctx.montre(cases[q.par.r][q.par.c], 'montre-b'); if (!gardes[q.par.r + '-' + q.par.c]) { gardes[q.par.r + '-' + q.par.c] = 1; nbG++; } } });
        texte = 'Dans ' + LIEU[s.unite] + ', où mettre ' + le + ' ? ' + (s.bloque.length > 1 ? 'Les autres cases vides sont interdites' : 'L’autre case vide est interdite') + ' par '
          + (nbG > 1 ? 'les ' + le.replace(/^(le |la |l’)/, '') + 's qui brillent' : le + ' qui brille') + (dire ? '. Il ne reste que cette case.' : '. Quelle case reste-t-il ?');
      }
      if (dire || s.type !== 'cache') ctx.montre(cible, 'montre-c');
      if (age === '4' && dire) ctx.montre(ctx.pieces.querySelector('.piece[data-v="' + s.v + '"]'), 'montre');
      ctx.note(prefixe + texte + (dire ? '' : REDEMANDE));
    }
    ctx.poseur({ poser: poser, garde: age !== '4', toucher: function (cible) {
      var r = +cible.dataset.r, c = +cible.dataset.c; if (age === '4' || !g[r][c]) return false;
      oter(r, c); son.ote(); return true;
    } });
    var quoi = niv.jetons === 'fleurs' ? 'chaque fleur' : age === '4' ? 'chaque ami' : 'chaque animal';
    return { p: p, noms: noms, indice: indice,
      consigne: age === '4' ? 'Dans chaque ligne et dans chaque colonne, ' + quoi + ' vient une seule fois. Touche ' + (niv.jetons === 'fleurs' ? 'une fleur' : 'un ami') + ', puis une case vide.'
        : spec.rw ? 'Chaque ligne, chaque colonne et chaque enclos contient ' + quoi + ' une seule fois. Choisis un jeton, puis touche les cases.'
          : 'Chaque ligne et chaque colonne contient ' + quoi + ' une seule fois. Choisis un jeton, puis touche les cases.' };
  };

  // =====================================================================================================
  // TABLEAU À DOUBLE ENTRÉE
  // =====================================================================================================
  types.tableau = function (niv) {
    var p = L.creer(niv, 0, hasard), racine = el('div', 'parterre tableau'), cases = [], enL = [], enC = [], reste = p.trous.length, r, c;
    var haut = el('div', 'rang'); haut.appendChild(el('span', 'coin'));
    p.couleurs.forEach(function (k) { var e = el('span', 'entete', D.tache(k)); e.setAttribute('aria-label', 'Colonne ' + D.COULEURS[k].f); enC.push(e); haut.appendChild(e); });
    racine.appendChild(haut);
    for (r = 0; r < p.formes.length; r++) {
      var rang = el('div', 'rang'), e = el('span', 'entete', D.forme(p.formes[r], -1)); e.setAttribute('aria-label', 'Ligne ' + DU_FORME[p.formes[r]]); enL.push(e); rang.appendChild(e); cases.push([]);
      for (c = 0; c < p.couleurs.length; c++) {
        var trou = p.trous.some(function (t) { return t.r === r && t.c === c; }), b = bouton('case' + (trou ? ' cible' : ' fixe'), trou ? '' : D.forme(p.formes[r], p.couleurs[c]));
        b.dataset.r = r; b.dataset.c = c; b.setAttribute('aria-label', trou ? 'Case vide' : maj(nomPiece(p.formes[r], p.couleurs[c])));
        rang.appendChild(b); cases[r].push(b);
      }
      racine.appendChild(rang);
    }
    ctx.zone.appendChild(racine);
    p.plateau.forEach(function (x, i) { var pc = bouton('piece forme', D.forme(x.f, x.c), maj(nomPiece(x.f, x.c))); pc.dataset.i = i; ctx.pieces.appendChild(pc); });
    ctx.mesure({ cols: p.couleurs.length + 1, rows: p.formes.length + 1, cadre: true, max: 118, pmax: 88 });
    var deja = deuxTemps();
    function attendu(r, c) { return nomPiece(p.formes[r], p.couleurs[c]); }
    function poser(piece, cible) {
      var x = p.plateau[+piece.dataset.i], r = +cible.dataset.r, c = +cible.dataset.c;
      if (!cible.classList.contains('cible')) return;
      if (x.f === p.formes[r] && x.c === p.couleurs[c]) {
        cible.innerHTML = D.forme(x.f, x.c); cible.classList.remove('cible'); cible.classList.add('pose'); cible.setAttribute('aria-label', maj(attendu(r, c)));
        piece.disabled = true; piece.classList.add('partie'); son.pose(); ctx.choisir(null);
        if (--reste === 0) ctx.gagne();
      } else {
        ctx.montre([enL[r], enC[c]], 'montre-u'); ctx.montre(cible, 'montre-c'); secoue(cible);
        var pbF = x.f !== p.formes[r], pbC = x.c !== p.couleurs[c];
        ctx.faute('Ce n’est pas la bonne ' + (pbF && pbC ? 'pièce' : pbF ? 'forme' : 'couleur') + '. Ici, on est sur la ligne ' + DU_FORME[p.formes[r]] + ' et dans la colonne ' + D.COULEURS[p.couleurs[c]].f + '.');
      }
    }
    function indice() {
      for (var r = 0; r < cases.length; r++) for (var c = 0; c < cases[r].length; c++) if (cases[r][c].classList.contains('cible')) {
        var dire = deja(r + '-' + c); ctx.montre([enL[r], enC[c]], 'montre-u'); ctx.montre(cases[r][c], 'montre-c');
        if (ctx.age() === '4' && dire) p.plateau.forEach(function (x, i) { if (x.f === p.formes[r] && x.c === p.couleurs[c]) ctx.montre(ctx.pieces.querySelector('.piece[data-i="' + i + '"]'), 'montre'); });
        ctx.note('Cette case est sur la ligne ' + DU_FORME[p.formes[r]] + ' et dans la colonne ' + D.COULEURS[p.couleurs[c]].f + '. ' + (dire ? 'Il lui faut donc ' + attendu(r, c) + '.' : 'Quelle pièce a cette forme et cette couleur ?' + REDEMANDE)); return;
      }
    }
    ctx.poseur({ poser: poser });
    return { p: p, indice: indice, consigne: ctx.age() === '4' ? 'La forme est à gauche, la couleur est en haut. Touche une pièce, puis sa case.' : 'Range chaque pièce dans sa case : la forme est à gauche, la couleur en haut.' };
  };

  // =====================================================================================================
  // LABYRINTHES
  // =====================================================================================================
  types.laby = function (niv) {
    var age = ctx.age(), w = niv.w, h = niv.h, t;
    if (ctx.portrait()) { t = w; w = h; h = t; }
    var m = L.laby.generer({ w: w, h: h, cles: niv.cles || 0, min: niv.min }, hasard), U = 60;
    // à 4 ans, pas de compteur : le lapin a largement de quoi se tromper, mais pas de quoi errer au hasard jusqu’à la carotte
    var reserve = age === '4' ? m.pas * 2 + 6 : m.budget;
    var pos = m.depart, trace = [pos], poche = 0, pas = reserve, cognes = 0, enMarche = false, mort = false;
    var heros = age === '4' ? 'lapin' : 'herisson', but = age === '4' ? D.carotte() : D.objet('pomme');
    function cx(i) { return (i % w) * U + U / 2; } function cy(i) { return Math.floor(i / w) * U + U / 2; }
    var s = '<rect width="' + w * U + '" height="' + h * U + '" rx="20" fill="#3f8a4a"/>', i, k;
    for (i = 0; i < w * h * 3; i++) s += '<circle cx="' + ((i * 137.500) % (w * U)).toFixed(0) + '" cy="' + ((i * 89.300) % (h * U)).toFixed(0) + '" r="' + (5 + i % 5) + '" fill="' + (i % 2 ? '#4e9e4b' : '#357a41') + '" opacity=".55"/>';
    var chemins = '';
    for (i = 0; i < w * h; i++) { if (m.ouvert[i] & 2) chemins += 'M' + cx(i) + ' ' + cy(i) + 'H' + cx(i + 1); if (m.ouvert[i] & 4) chemins += 'M' + cx(i) + ' ' + cy(i) + 'V' + cy(i + w); }
    s += '<path d="' + chemins + '" fill="none" stroke="#c9a56b" stroke-width="42" stroke-linecap="round"/><path d="' + chemins + '" fill="none" stroke="#f3dfb3" stroke-width="36" stroke-linecap="round"/>';
    s += '<circle cx="' + cx(m.depart) + '" cy="' + cy(m.depart) + '" r="15" fill="none" stroke="#fff" stroke-width="4" stroke-dasharray="6 6" opacity=".9"/>';
    s += '<polyline class="trace" fill="none" points=""/><g class="lueurs"></g>';
    s += '<g class="but">' + incruste(but, cx(m.arrivee) - 21, cy(m.arrivee) - 21, 42) + '</g>';
    m.cles.forEach(function (q) { s += '<g class="clef" data-k="' + q.k + '"><circle cx="' + cx(q.i) + '" cy="' + cy(q.i) + '" r="17" fill="#fff8ec" opacity=".9"/>' + incruste(D.cle(q.k), cx(q.i) - 15, cy(q.i) - 15, 30) + '</g>'; });
    m.portes.forEach(function (q) { var vertical = Math.abs(q.a - q.b) === 1; s += '<g class="porte" data-k="' + q.k + '" transform="translate(' + (cx(q.a) + cx(q.b)) / 2 + ' ' + (cy(q.a) + cy(q.b)) / 2 + ')' + (vertical ? ' rotate(90)' : '') + '">' + D.portillon(q.k) + '</g>'; });
    s += '<g class="perso"><g class="corps"><circle r="21" fill="' + D.ANIMAUX[heros].fond + '" stroke="#fff" stroke-width="3"/>' + incruste(D.animal(heros), -18, -18, 36) + '</g></g>';
    for (i = 0; i < w * h; i++) s += '<rect class="pas" data-i="' + i + '" x="' + (i % w) * U + '" y="' + Math.floor(i / w) * U + '" width="' + U + '" height="' + U + '" fill="transparent"/>';
    var racine = el('div', 'parterre labyrinthe', '<svg viewBox="0 0 ' + w * U + ' ' + h * U + '" role="img" aria-label="Le labyrinthe">' + s + '</svg>');
    racine.style.setProperty('--w', w); racine.style.setProperty('--h', h);
    ctx.zone.appendChild(racine);
    var sv = racine.firstChild, perso = sv.querySelector('.perso'), ligne = sv.querySelector('.trace'), lueurs = sv.querySelector('.lueurs'), compteur = null;
    if (age !== '4') {
      compteur = el('span', 'pasRestants', '<b></b><small>pas</small>'); ctx.outil.appendChild(compteur);
      m.cles.forEach(function (q) { var e = el('span', 'poche', D.cle(q.k)); e.dataset.k = q.k; e.setAttribute('aria-label', D.CLES[q.k].le); ctx.outil.appendChild(e); });
    }
    ctx.mesure({ cols: w, rows: h, mx: 24, my: 24, max: 104 });
    function dessine() {
      perso.style.transform = 'translate(' + cx(pos) + 'px,' + cy(pos) + 'px)';
      ligne.setAttribute('points', trace.map(function (i) { return cx(i) + ',' + cy(i); }).join(' '));
      if (compteur) { compteur.firstChild.textContent = pas; compteur.classList.toggle('peu', pas <= 5); }
    }
    dessine();
    function cogne() { son.toc(); secoue(perso.firstChild); cognes++; if (age === '4' && cognes % 3 === 0) indice(); }
    // un pas vers une case voisine ; renvoie false si on ne peut pas
    function avancer(vers) {
      if (L.laby.voisins(m, pos).indexOf(vers) < 0) return false;
      var q = L.laby.porteEntre(m, pos, vers);
      if (q) {
        if (!(poche & (1 << q.k))) {
          son.toc(); secoue(sv.querySelector('.porte[data-k="' + q.k + '"]').firstChild); ctx.montre(sv.querySelector('.clef[data-k="' + q.k + '"]'), 'montre');
          ctx.note(maj(D.CLES[q.k].porte) + ' est fermé. Il faut d’abord trouver ' + D.CLES[q.k].le + ' !'); return false;
        }
        var pe = sv.querySelector('.porte[data-k="' + q.k + '"]'); if (!pe.classList.contains('ouverte')) { pe.classList.add('ouverte'); son.porte(); }
      }
      if (trace[trace.length - 2] === vers) trace.pop(); else trace.push(vers);
      pos = vers; pas--; lueurs.innerHTML = ''; son.pas(trace.length); dessine();
      m.cles.forEach(function (c) {
        if (c.i === pos && !(poche & (1 << c.k))) {
          poche |= 1 << c.k; sv.querySelector('.clef[data-k="' + c.k + '"]').classList.add('prise'); son.cle();
          var e = ctx.outil.querySelector('.poche[data-k="' + c.k + '"]'); if (e) e.classList.add('eue');
          ctx.bulle('Tu as ' + D.CLES[c.k].le + ' ! ' + maj(D.CLES[c.k].porte) + ' va pouvoir s’ouvrir.', 'bravo');
        }
      });
      if (pos === m.arrivee) { mort = true; sv.querySelector('.but').classList.add('mange'); ctx.gagne(); return true; }
      if (pas <= 0) {
        mort = true;
        ctx.note(age === '4' ? 'Le lapin est fatigué, il retourne au départ. Suis d’abord le chemin avec tes yeux !' : 'Le hérisson n’a plus de pas : il est trop fatigué ! Retour au départ. Avant de repartir, suis le chemin avec tes yeux.');
        son.oups();
        ctx.apres(1500, function () {
          pos = m.depart; trace = [pos]; poche = 0; pas = reserve; mort = false;
          Array.prototype.forEach.call(sv.querySelectorAll('.prise,.ouverte'), function (e) { e.classList.remove('prise', 'ouverte'); });
          Array.prototype.forEach.call(ctx.outil.querySelectorAll('.eue'), function (e) { e.classList.remove('eue'); });
          dessine();
        });
      }
      return true;
    }
    // toucher une case : la voisine, ou plus loin tout droit dans le couloir (jamais plus loin que le prochain mur)
    function viser(i) {
      if (enMarche || mort || i === pos) return;
      var r0 = Math.floor(pos / w), c0 = pos % w, r1 = Math.floor(i / w), c1 = i % w, d;
      if (r0 !== r1 && c0 !== c1) return;
      d = r1 < r0 ? 0 : c1 > c0 ? 1 : r1 > r0 ? 2 : 3;
      var nb = Math.abs(r1 - r0) + Math.abs(c1 - c0), fait = 0;
      ctx.calme();
      (function suivant() {
        if (mort) { enMarche = false; return; }
        var vers = pos + L.laby.DR[d] * w + L.laby.DC[d];
        if (!(m.ouvert[pos] & L.laby.BIT[d])) { enMarche = false; if (!fait) cogne(); return; }
        if (!avancer(vers)) { enMarche = false; return; }
        fait++;
        if (fait < nb && !mort) { enMarche = true; ctx.apres(110, suivant); } else enMarche = false;
      })();
    }
    sv.addEventListener('click', function (ev) { var c = ev.target.closest('.pas'); if (c) { son.reveil(); viser(+c.dataset.i); } });
    var appuye = false;
    sv.addEventListener('pointerdown', function () { appuye = true; });
    function leve() { appuye = false; }
    window.addEventListener('pointerup', leve); window.addEventListener('pointercancel', leve);
    sv.addEventListener('pointermove', function (ev) {
      if (!appuye || enMarche || mort) return;
      var e = document.elementFromPoint(ev.clientX, ev.clientY), c = e && e.closest && e.closest('.pas'); if (!c) return;
      var i = +c.dataset.i; if (i !== pos && L.laby.voisins(m, pos).indexOf(i) >= 0) { ctx.calme(); avancer(i); }
    });
    function touche(ev) {
      var d = { ArrowUp: 0, ArrowRight: 1, ArrowDown: 2, ArrowLeft: 3 }[ev.key]; if (d === undefined || enMarche || mort) return;
      ev.preventDefault(); var r = Math.floor(pos / w) + L.laby.DR[d], c = pos % w + L.laby.DC[d]; if (r >= 0 && r < h && c >= 0 && c < w) viser(r * w + c);
    }
    window.addEventListener('keydown', touche);
    var SENS = ['vers le haut', 'vers la droite', 'vers le bas', 'vers la gauche'];
    function indice() {
      if (mort) return;
      var sol = L.laby.resoudre(m, pos, poche); if (!sol) return;
      var ch = sol.chemin, impasse = ch[1] === trace[trace.length - 2], objectif = -1, j, nb = age === '4' ? 4 : 2, pts = '';
      for (j = 1; j < ch.length && objectif < 0; j++) m.cles.forEach(function (c) { if (c.i === ch[j] && !(poche & (1 << c.k))) objectif = c.k; });
      for (j = 1; j <= nb && j < ch.length; j++) pts += '<circle cx="' + cx(ch[j]) + '" cy="' + cy(ch[j]) + '" r="9" style="animation-delay:' + (j * 0.15) + 's"/>';
      lueurs.innerHTML = pts;
      var d = ch[1] - pos, sens = SENS[d === -w ? 0 : d === 1 ? 1 : d === w ? 2 : 3];
      if (age === '4') ctx.note(impasse ? 'Ce chemin est fermé au bout. Reviens en arrière, et suis les petites lumières !' : 'Suis les petites lumières : elles vont ' + sens + '.');
      else if (objectif >= 0) { ctx.montre([sv.querySelector('.clef[data-k="' + objectif + '"]'), sv.querySelector('.porte[data-k="' + objectif + '"]').firstChild], 'montre');
        ctx.note('La route de la pomme est barrée par ' + D.CLES[objectif].porte + '. Va d’abord chercher ' + D.CLES[objectif].le + (impasse ? ' : pour cela, fais demi-tour.' : ' : pars ' + sens + '.')); }
      else ctx.note(impasse ? 'Par ici, c’est une impasse. Reviens jusqu’au dernier croisement et prends l’autre chemin.' : 'Plus rien ne barre la route de la pomme : pars ' + sens + ', et regarde bien chaque croisement avant d’avancer.');
    }
    return { p: m, indice: indice, etat: function () { return { pos: pos, poche: poche, pas: pas }; },
      detruire: function () { window.removeEventListener('keydown', touche); window.removeEventListener('pointerup', leve); window.removeEventListener('pointercancel', leve); },
      consigne: age === '4' ? 'Emmène le lapin jusqu’à sa carotte : glisse ton doigt sur le chemin.'
        : 'Mène le hérisson jusqu’à la pomme en ' + m.budget + ' pas au plus. ' + (m.cles.length > 1 ? 'Chaque portillon s’ouvre avec la clé de sa couleur.' : 'Le portillon ne s’ouvre qu’avec sa clé.') };
  };

  // =====================================================================================================
  // QUI HABITE OÙ (4 ans) : deux indices en images
  // =====================================================================================================
  var COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 13l5 5 9-11" fill="none" stroke="currentColor" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  var CROIX = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6 6 18" fill="none" stroke="currentColor" stroke-width="4" stroke-linecap="round"/></svg>';
  function phraseIndice(cl, animaux, couleurs) {
    var a = D.info(animaux[cl.a]), b = cl.b !== undefined ? D.info(animaux[cl.b]) : null, m = cl.h !== undefined ? 'la maison ' + D.COULEURS[couleurs[cl.h]].f : '';
    switch (cl.t) {
      case 'oui': return a.le + ' habite ' + m;
      case 'non': return a.le + ' n’habite pas ' + m;
      case 'voisin': return a.le + ' et ' + b.le + ' sont voisins';
      case 'pasvoisin': return a.le + ' et ' + b.le + ' ne sont pas voisins';
      case 'gauche': return a.le + ' habite juste à gauche ' + b.du;
      case 'avant': return a.le + ' habite plus à gauche que ' + b.le;
      case 'bout': return a.le + ' habite à un bout de la rue';
      case 'pasbout': return a.le + ' n’habite pas à un bout de la rue';
    }
    return '';
  }
  types.maisons = function (niv) {
    var p = L.creer(niv, 0, hasard), n = p.n, animaux = L.melange(Object.keys(D.ANIMAUX), hasard).slice(0, n), couleurs = L.melange([0, 1, 2, 3], hasard).slice(0, n);
    var place = [], occupant = [], maisons = [], pieces = [], cartes = [], deja = deuxTemps(), i;
    var racine = el('div', 'rue'), zi = el('div', 'indices'), zm = el('div', 'maisons');
    p.indices.forEach(function (cl, k) {
      var c = el('div', 'carteIndice ' + cl.t), a = jeton(animaux[cl.a]);
      c.appendChild(a); c.appendChild(el('span', 'lien', cl.t === 'oui' ? '<svg viewBox="0 0 40 24" aria-hidden="true"><path d="M3 12h30M24 4l10 8-10 8" fill="none" stroke="currentColor" stroke-width="4.500" stroke-linecap="round" stroke-linejoin="round"/></svg>' : '<svg viewBox="0 0 40 24" aria-hidden="true"><path d="M3 12h30M24 4l10 8-10 8" fill="none" stroke="currentColor" stroke-width="4.500" stroke-linecap="round" stroke-linejoin="round" opacity=".35"/><path d="M11 3l14 18M25 3 11 21" fill="none" stroke="#e9504a" stroke-width="4.500" stroke-linecap="round"/></svg>'));
      c.appendChild(el('span', 'mini', D.maison(couleurs[cl.h]))); c.appendChild(el('span', 'badge', cl.t === 'oui' ? COCHE : CROIX));
      c.setAttribute('role', 'img'); c.setAttribute('aria-label', 'Indice ' + (k + 1) + ' : ' + phraseIndice(cl, animaux, couleurs));
      cartes.push(c); zi.appendChild(c);
    });
    for (i = 0; i < n; i++) {
      place.push(-1); occupant.push(-1);
      var b = bouton('logis cible', D.maison(couleurs[i], true) + '<span class="fenetre"></span>', 'Maison ' + D.COULEURS[couleurs[i]].f); b.dataset.h = i; maisons.push(b); zm.appendChild(b);
    }
    racine.appendChild(zi); racine.appendChild(zm); ctx.zone.appendChild(racine);
    animaux.forEach(function (nom, a) { var pc = jeton(nom, 'button', 'piece'); pc.type = 'button'; pc.dataset.a = a; pc.setAttribute('aria-label', maj(D.info(nom).le)); pieces.push(pc); ctx.pieces.appendChild(pc); });
    ctx.mesure({ cols: n * 1.12, rows: 1.95, mx: 20, my: 30, max: 210, pmax: 96 });
    function rendre(a) { var h = place[a]; if (h < 0) return; place[a] = -1; occupant[h] = -1; maisons[h].querySelector('.fenetre').innerHTML = ''; maisons[h].classList.remove('habitee'); pieces[a].disabled = false; pieces[a].classList.remove('partie'); }
    function loger(a, h) {
      if (occupant[h] >= 0) rendre(occupant[h]); rendre(a);
      place[a] = h; occupant[h] = a; maisons[h].querySelector('.fenetre').appendChild(jeton(animaux[a])); maisons[h].classList.add('habitee');
      pieces[a].disabled = true; pieces[a].classList.add('partie'); son.pose();
    }
    function verifier() {
      if (place.some(function (h) { return h < 0; })) return;
      var faux = p.indices.filter(function (cl) { return !L.qui.vrai(cl, place); });
      if (!faux.length) { maisons.forEach(function (m, k) { m.style.setProperty('--i', k); m.classList.add('content'); }); ctx.gagne(); return; }
      var cl = faux[0], k = p.indices.indexOf(cl);
      ctx.montre(cartes[k], 'montre'); ctx.montre(maisons[cl.h], 'montre-c'); secoue(maisons[place[cl.a]]);
      ctx.faute('Regarde bien cet indice : ' + phraseIndice(cl, animaux, couleurs) + '. Ici, ce n’est pas ce qu’on voit.');
    }
    function indice() {
      var a, k, h, retire = '';
      for (a = 0; a < n; a++) if (place[a] >= 0 && place[a] !== p.sol[a]) { retire = maj(D.info(animaux[a]).le) + ' n’est pas dans la bonne maison. '; rendre(a); break; }
      // d'abord un animal dont un indice donne la maison, puis un animal dont un indice écarte une maison, puis celui qui reste
      var ordre = [0, 1, 2].slice(0, n).filter(function (a) { return place[a] < 0; }), rangDe = function (a) { var r = 2; p.indices.forEach(function (cl) { if (cl.a === a) r = cl.t === 'oui' ? 0 : 1; }); return r; };
      ordre.sort(function (x, y) { return rangDe(x) - rangDe(y); }); if (!ordre.length) return;
      a = ordre[0]; var le = D.info(animaux[a]).le, but = 'la maison ' + D.COULEURS[couleurs[p.sol[a]]].f, texte;
      var oui = p.indices.filter(function (cl) { return cl.a === a && cl.t === 'oui'; })[0];
      if (oui) { ctx.montre(cartes[p.indices.indexOf(oui)], 'montre'); texte = 'L’indice le montre : ' + le + ' habite ' + but + '.'; }
      else {
        var raisons = [];
        for (h = 0; h < n; h++) if (h !== p.sol[a]) {
          var m = 'la ' + D.COULEURS[couleurs[h]].f;
          var non = p.indices.filter(function (cl) { return cl.a === a && cl.t === 'non' && cl.h === h; })[0], pour = p.indices.filter(function (cl) { return cl.t === 'oui' && cl.h === h; })[0];
          if (non) { ctx.montre(cartes[p.indices.indexOf(non)], 'montre'); raisons.push('pas ' + m + ', dit l’indice'); }
          else if (pour) { ctx.montre(cartes[p.indices.indexOf(pour)], 'montre'); raisons.push(m + ' est pour ' + D.info(animaux[pour.a]).le); }
          else if (occupant[h] >= 0) raisons.push(m + ' est prise'); else raisons.push(m + ' est pour un autre');
        }
        var dire = deja(a);
        texte = maj(le) + ' : ' + raisons.join(', ') + '. ' + (dire ? 'Il lui reste ' + but + ' !' : 'Quelle maison lui reste-t-il ?' + REDEMANDE);
      }
      if (oui || dire) ctx.montre(maisons[p.sol[a]], 'montre-c');
      ctx.montre(pieces[a], 'montre'); ctx.note(retire + texte);
    }
    ctx.poseur({ poser: function (piece, cible) { loger(+piece.dataset.a, +cible.dataset.h); if (place.every(function (h) { return h >= 0; })) ctx.apres(750, verifier); },
      toucher: function (cible) { var h = +cible.dataset.h; if (occupant[h] < 0) return false; rendre(occupant[h]); son.ote(); return true; } });
    return { p: p, animaux: animaux, couleurs: couleurs, indice: indice, // les indices sont des images : à 4 ans, la voix les dit aussi
      consigne: p.indices.map(function (cl) { return maj(phraseIndice(cl, animaux, couleurs)) + '.'; }).join(' ') + ' Mets chaque animal dans sa maison.' };
  };

  // =====================================================================================================
  // TABLEAU DE DÉDUCTION (7 ans)
  // =====================================================================================================
  types.deduction = function (niv) {
    var p = L.creer(niv, 0, hasard), n = p.n, animaux = L.melange(Object.keys(D.ANIMAUX), hasard).slice(0, n), couleurs = L.melange(n > 4 ? [0, 1, 2, 3, 4] : [0, 1, 2, 3], hasard).slice(0, n);
    var m = [], cases = [], lis = [], tetes = [], a, h, enCours = 0;
    var racine = el('div', 'enquete'), liste = el('ol', 'indicesTexte'), table = el('div', 'tableD');
    p.indices.forEach(function (cl) { var li = el('li', '', maj(phraseIndice(cl, animaux, couleurs)) + '.'); lis.push(li); liste.appendChild(li); });
    var haut = el('div', 'rang'); haut.appendChild(el('span', 'coin', '<small>gauche</small><i></i><small>droite</small>'));
    for (h = 0; h < n; h++) { var t = el('span', 'tete', D.maison(couleurs[h], true) + '<span class="fenetre"></span><small>' + D.COULEURS[couleurs[h]].f + '</small>'); tetes.push(t); haut.appendChild(t); }
    table.appendChild(haut);
    for (a = 0; a < n; a++) {
      var rang = el('div', 'rang'), nomA = D.info(animaux[a]).le; rang.appendChild(jeton(animaux[a], 'span', 'qui')); m.push([]); cases.push([]);
      for (h = 0; h < n; h++) { var b = bouton('marque', '<span class="non">' + CROIX + '</span><span class="oui">' + COCHE + '</span>'); b.dataset.a = a; b.dataset.h = h; m[a].push(0); cases[a].push(b); rang.appendChild(b); }
      table.appendChild(rang);
    }
    // petit écran : les cases doivent rester assez grandes pour un doigt. Les indices se rangent alors en onglets numérotés,
    // un à la fois, à côté du bouton d'aide ; le tableau garde toute la place.
    var onglets = el('div', 'onglets'), fiche = el('p', 'ficheIndice'), fiches = false, taille = '', ongs = [], ouverte = 0;
    onglets.setAttribute('role', 'group'); fiche.setAttribute('aria-live', 'polite');
    p.indices.forEach(function (cl, i) { var b = bouton('onglet', String(i + 1), 'Indice ' + (i + 1)); ongs.push(b); onglets.appendChild(b); b.addEventListener('click', function () { son.reveil(); son.clic(); ouvrir(i); }); });
    racine.appendChild(liste); racine.appendChild(table); racine.appendChild(onglets); ctx.zone.appendChild(racine);
    function ouvrir(i) { ouverte = i; ongs.forEach(function (b, k) { b.setAttribute('aria-pressed', k === i ? 'true' : 'false'); }); fiche.textContent = 'Indice ' + (i + 1) + ' : ' + lis[i].textContent; }
    function surligne(i) { ctx.montre(lis[i], 'montre'); ctx.montre(ongs[i], 'montre'); }
    function auto(a, h) { if (m[a][h]) return false; for (var k = 0; k < n; k++) if (m[a][k] === 1 || m[k][h] === 1) return true; return false; }
    function dessine() {
      for (var a = 0; a < n; a++) for (var h = 0; h < n; h++) {
        var b = cases[a][h], v = m[a][h], etat = v === 1 ? 'oui' : v === -1 ? 'non' : auto(a, h) ? 'auto' : '';
        b.dataset.etat = etat;
        b.setAttribute('aria-label', maj(D.info(animaux[a]).le) + ', maison ' + D.COULEURS[couleurs[h]].f + ' : ' + (etat === 'oui' ? 'oui' : etat ? 'non' : 'on ne sait pas'));
      }
    }
    dessine();
    ouvrir(0);
    ctx.mesure(function (W, H) {
      var large = W > H * 1.2 && W > 420, t = window.innerWidth + 'x' + window.innerHeight, m = enListe(W, H, large);
      // on ne passe d'une présentation à l'autre qu'une fois par énigme : rien ne bouge sous le doigt quand Lili explique
      if (t !== taille) { taille = t; range(false); H = ctx.zone.clientHeight; m = enListe(W, H, large); }
      if (!fiches && Math.min((W - m.mx) / m.cols, (H - 24 - m.my) / m.rows) < 44) { range(true); H = ctx.zone.clientHeight; }
      if (!fiches) return m;
      var couche = window.innerHeight <= 520 && window.innerWidth > window.innerHeight; racine.classList.toggle('couche', couche);
      return couche ? { cols: n + 1, rows: n + 0.95, mx: 72 + n * 3, my: 17 + n * 3, max: 66 } : { cols: n + 1, rows: n + 0.95, mx: 20 + n * 4, my: (document.body.classList.contains('attente') ? 26 : 78) + n * 4, max: 72 };      // raté : les onglets s'effacent devant l'explication
    });
    function range(oui) {
      fiches = oui; racine.classList.toggle('fiches', oui); document.body.classList.toggle('fiches', oui); racine.classList.toggle('large', false);
      if (oui) ctx.outil.appendChild(fiche); else fiche.remove();
    }
    function enListe(W, H, large) {
      racine.classList.toggle('large', large && !fiches);
      var part = W < 560 ? 0.36 : 0.42;   // téléphone couché : un peu moins de place pour la liste, les cases restent assez grandes pour le doigt
      liste.style.maxHeight = ''; liste.style.width = large ? Math.round(Math.min(460, W * part)) + 'px' : '';
      var hl = large ? 0 : Math.min(H * 0.62, liste.offsetHeight);   // la liste des indices prend la place qu'il lui faut, sans défiler
      return large ? { cols: n + 1, rows: n + 1.35, mx: Math.min(460, W * part) + (W < 700 ? 30 : 56) + n * 5, my: 24 + n * 5, max: 104 } : { cols: n + 1, rows: n + 1.35, mx: 22 + n * 5, my: hl + 40 + n * 5, max: 96 };
    }
    table.addEventListener('click', function (ev) {
      var b = ev.target.closest('.marque'); if (!b || enCours) return;
      var a = +b.dataset.a, h = +b.dataset.h, v = m[a][h], k;
      son.reveil(); ctx.calme();
      if (v === 0) { m[a][h] = -1; son.clic(); }
      else if (v === -1) { for (k = 0; k < n; k++) { if (m[a][k] === 1) m[a][k] = 0; if (m[k][h] === 1) m[k][h] = 0; } m[a][h] = 1; son.pose(); }
      else { m[a][h] = 0; son.ote(); }
      dessine();
      if (compte() === n) { enCours = 1; ctx.apres(700, verifier); }
    });
    function compte() { var nb = 0; m.forEach(function (l) { l.forEach(function (v) { if (v === 1) nb++; }); }); return nb; }
    function verifier() {
      enCours = 0; if (compte() !== n) return;
      var s = m.map(function (l) { return l.indexOf(1); }), faux = p.indices.filter(function (cl) { return !L.qui.vrai(cl, s); });
      if (!faux.length) { s.forEach(function (h, a) { tetes[h].querySelector('.fenetre').appendChild(jeton(animaux[a])); tetes[h].classList.add('habitee'); tetes[h].style.setProperty('--i', h); }); ctx.gagne(); return; }
      var cl = faux[0], k = p.indices.indexOf(cl);
      surligne(k); ouvrir(k); ctx.montre(cases[cl.a][s[cl.a]], 'montre-b');
      ctx.faute('L’indice ' + (k + 1) + ' n’est pas respecté : « ' + maj(phraseIndice(cl, animaux, couleurs)) + '. » Regarde où tu as placé ' + D.info(animaux[cl.a]).le + '. Avant de mettre un ✓, vérifie chaque indice un par un.');
    }
    function indice() {
      var a, h, prefixe = '';
      for (a = 0; a < n; a++) for (h = 0; h < n; h++) if ((m[a][h] === 1) && p.sol[a] !== h || (m[a][h] === -1 && p.sol[a] === h)) {
        prefixe = m[a][h] === 1 ? 'J’ai retiré un ✓ mis trop vite : on ne pouvait pas en être sûr. ' : 'J’ai retiré une croix mise trop vite : aucun indice ne le dit. ';
        m[a][h] = 0; secoue(cases[a][h]);
      }
      dessine();
      var connu = m.map(function (l, a) { return l.map(function (v, h) { return v || (auto(a, h) ? -1 : 0); }); });
      var s = L.qui.pas(p.indices, n, connu); if (!s) { ctx.note(prefixe + 'Tout est trouvé : vérifie tes ✓.'); return; }
      var le = D.info(animaux[s.d.a]).le, maison = 'la maison ' + D.COULEURS[couleurs[s.d.h]].f, texte;
      var nums = s.indices.map(function (i) { return i + 1; });
      s.indices.forEach(function (i) { if (s.indices.length < p.indices.length) surligne(i); });
      if (s.indices.length && s.indices.length < p.indices.length && s.indices.indexOf(ouverte) < 0) ouvrir(s.indices[0]);
      if (!s.indices.length) texte = s.d.par === 'ligne' ? 'Sur la ligne ' + D.info(animaux[s.d.a]).du + ', il ne reste qu’une case sans croix : ' + maison + '. Mets-y un ✓.'
        : 'Dans la colonne de ' + maison + ', il ne reste qu’une case sans croix : c’est ' + le + '. Mets-y un ✓.';
      else {
        var debut = s.indices.length === 1 ? 'Relis l’indice ' + nums[0] : s.indices.length === 2 ? 'Mets ensemble les indices ' + nums[0] + ' et ' + nums[1] : 'En mettant tous les indices ensemble';
        if (s.d.val === 1) texte = debut + ' : ' + le + ' ne peut habiter que ' + maison + '. Mets un ✓.';
        else {
          var cl = s.indices.length === 1 ? p.indices[s.indices[0]] : null, pourquoi = '';
          var bord = cl && (cl.t === 'gauche' || cl.t === 'avant') && ((s.d.a === cl.a && s.d.h === n - 1) || (s.d.a === cl.b && s.d.h === 0));
          if (bord) pourquoi = s.d.a === cl.a ? ' (il faut une maison à sa droite pour ' + D.info(animaux[cl.b]).le + ')' : ' (il faut une maison à sa gauche pour ' + D.info(animaux[cl.a]).le + ')';
          else if (cl && cl.t === 'bout') pourquoi = ' (ce n’est pas un bout de la rue)';
          else if (cl && cl.t === 'pasbout') pourquoi = ' (c’est un bout de la rue)';
          texte = debut + ' : ' + le + ' ne peut pas habiter ' + maison + pourquoi + '. Mets une croix.';
        }
      }
      ctx.montre(cases[s.d.a][s.d.h], 'montre-c'); ctx.note(prefixe + texte);
    }
    return { p: p, animaux: animaux, couleurs: couleurs, indice: indice, detruire: function () { document.body.classList.remove('fiches'); },
      consigne: 'Lis les indices et trouve la maison de chaque animal. Touche une case une fois pour dire non (✗), deux fois pour dire oui (✓).' };
  };

  // =====================================================================================================
  // SUITES DE FORMES
  // =====================================================================================================
  function dalleForme(e) { return D.forme(e.f, e.c, { petit: e.t === 0 }); }
  // « un grand rond rouge », « une petite étoile bleue » (la taille seulement quand elle compte)
  function pieceTaille(e) {
    var nom = nomPiece(e.f, e.c); if (e.t === undefined) return nom;
    var fem = e.f === 3, taille = e.t ? (fem ? 'grande' : 'grand') : (fem ? 'petite' : 'petit');
    return nom.replace(/^(une?) /, '$1 ' + taille + ' ');
  }
  function largeurSuite(len, max) { return function (W, H) { var par = W / len >= 62 ? len : Math.ceil(len / 2), lignes = Math.ceil(len / par); return { cols: par, rows: lignes * 1.1, mx: 20 + par * 8, my: 20, max: max || 108, large: par }; }; }
  types.formes = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), len = p.elements.length, dalles = [], noms = Object.keys(p.attrs), tour = 0;
    var racine = el('div', 'suite');
    p.elements.forEach(function (e, i) { var d = el('span', 'dalle' + (i === p.trou ? ' trou' : ''), i === p.trou ? '<b>?</b>' : dalleForme(e)); d.style.setProperty('--i', i); dalles.push(d); racine.appendChild(d); });
    ctx.zone.appendChild(racine);
    p.choix.forEach(function (e, i) { var b = bouton('piece dalle', dalleForme(e), maj(pieceTaille(e))); b.dataset.i = i; ctx.pieces.appendChild(b); });
    var mes = largeurSuite(len);
    ctx.mesure(function (W, H) { var x = mes(W, H); racine.style.setProperty('--par', x.large); x.pmax = 88; return x; });
    var QUOI = { f: 'les formes', c: 'les couleurs', t: 'les tailles' }, MEME = { f: 'la même forme', c: 'la même couleur', t: 'la même taille' };
    function motifDit(a) {
      return p.motifs[a].map(function (v) { return a === 'f' ? D.FORMES[v].nom : a === 'c' ? D.COULEURS[v].nom : v ? 'grand' : 'petit'; }).join(', ');
    }
    function explique() {
      return noms.map(function (a) { var per = p.periodes[a]; return maj(QUOI[a]) + ' reviennent toutes les ' + per + ' dalles (' + motifDit(a) + ')'; }).join('. ') + '. Il fallait ' + pieceTaille(p.elements[p.trou]) + '.';
    }
    ctx.poseur({ direct: true, poser: function (piece) {
      var i = +piece.dataset.i, d = dalles[p.trou];
      d.innerHTML = dalleForme(p.elements[p.trou]); d.classList.remove('trou');
      if (i === p.reponse) { d.classList.add('pose'); son.pose(); ctx.gagne(); }
      else { d.classList.add('revele'); secoue(piece); ctx.faute(explique(), { fin: true }); }
    } });
    function indice() {
      var a = noms[tour++ % noms.length], per = p.periodes[a];
      ctx.montre(dalles.filter(function (d, i) { return i !== p.trou && (i - p.trou) % per === 0; }), 'montre-u'); ctx.montre(dalles[p.trou], 'montre-c');
      ctx.note('Ne regarde que ' + QUOI[a] + ' : elles reviennent toutes les ' + per + ' dalles. Les dalles qui brillent ont ' + MEME[a] + ' que celle qui manque.' + (tour < noms.length ? ' Redemande-moi pour ' + QUOI[noms[tour]] + '.' : ''));
    }
    return { p: p, indice: indice, consigne: 'Quelle dalle manque dans la suite ? Observe ' + (p.attrs.t ? 'les formes, les couleurs et les tailles.' : 'les formes, puis les couleurs.') };
  };

  // =====================================================================================================
  // SUITES DE NOMBRES
  // =====================================================================================================
  types.nombres = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), len = p.termes.length, dalles = [], sauts = [], saisie = '', fini = false, i;
    var racine = el('div', 'suite nombres');
    p.termes.forEach(function (x, i) {
      var d = el('span', 'dalle nombre' + (i === p.trou ? ' trou' : ''), '<b>' + (i === p.trou ? '?' : x) + '</b>'); d.style.setProperty('--i', i); dalles.push(d);
      if (i < len - 1) { var dif = p.termes[i + 1] - x, s = el('i', 'saut', p.regle.t === 'fois' ? '×' + p.regle.k : (dif > 0 ? '+' : '−') + Math.abs(dif)); sauts.push(s); d.appendChild(s); }
      racine.appendChild(d);
    });
    ctx.zone.appendChild(racine);
    var clavier = el('div', 'clavier');
    ['1', '2', '3', '4', '5', '⌫', '6', '7', '8', '9', '0', 'ok'].forEach(function (k) {
      var b = bouton('touche' + (k === 'ok' ? ' valider' : k === '⌫' ? ' effacer' : ''), k === 'ok' ? COCHE : k, k === 'ok' ? 'Valider ma réponse' : k === '⌫' ? 'Effacer' : k); b.dataset.k = k; clavier.appendChild(b);
    });
    ctx.pieces.appendChild(clavier);
    var mes = largeurSuite(len, 112);
    // le clavier : deux rangées de six touches, ou trois rangées de quatre quand la place est étroite (téléphone couché)
    var ORDRE = { 6: ['1', '2', '3', '4', '5', '⌫', '6', '7', '8', '9', '0', 'ok'], 4: ['1', '2', '3', '⌫', '4', '5', '6', '0', '7', '8', '9', 'ok'] }, colonnes = 6;
    ctx.mesure(function (W, H) {
      var x = mes(W, H), nb = ctx.pieces.clientWidth < 330 ? 4 : 6;
      if (nb !== colonnes) { colonnes = nb; ORDRE[nb].forEach(function (k) { clavier.appendChild(clavier.querySelector('[data-k="' + k + '"]')); }); }
      clavier.style.setProperty('--cl', nb);
      racine.style.setProperty('--par', x.large); x.rows *= 1.25; x.pieces = nb; x.parLigne = nb; x.pmax = 70; return x;
    });
    function affiche() { dalles[p.trou].firstChild.textContent = saisie || '?'; dalles[p.trou].classList.toggle('ecrit', !!saisie); }
    function explique() {
      var r = p.regle, s = p.termes, t = p.trou, fin = ' Il fallait ' + s[t] + '.';
      if (r.t === 'plus') return 'On ajoute ' + r.k + ' à chaque dalle : ' + (t > 0 ? s[t - 1] + ' + ' + r.k + ' = ' + s[t] + '.' : s[t] + ' + ' + r.k + ' = ' + s[t + 1] + '.');
      if (r.t === 'moins') return 'On enlève ' + r.k + ' à chaque dalle : ' + (t > 0 ? s[t - 1] + ' − ' + r.k + ' = ' + s[t] + '.' : s[t] + ' − ' + r.k + ' = ' + s[t + 1] + '.');
      if (r.t === 'fois') return 'Chaque nombre est ' + (r.k === 2 ? 'le double' : 'le triple') + ' du précédent : ' + (t > 0 ? s[t - 1] + ' × ' + r.k + ' = ' + s[t] + '.' : s[t] + ' × ' + r.k + ' = ' + s[t + 1] + '.');
      if (r.t === 'croit') return 'Les sauts grandissent de ' + r.dd + ' à chaque fois : +' + r.d0 + ', +' + (r.d0 + r.dd) + ', +' + (r.d0 + 2 * r.dd) + '…' + fin;
      if (r.t === 'alterne') return 'Deux sauts se relaient : ' + (r.a > 0 ? '+' : '−') + Math.abs(r.a) + ', puis ' + (r.b > 0 ? '+' : '−') + Math.abs(r.b) + ', et on recommence.' + fin;
      if (r.t === 'affine') return 'Chaque nombre est ' + (r.k === 2 ? 'le double' : 'le triple') + ' du précédent, ' + (r.b > 0 ? 'plus ' : 'moins ') + Math.abs(r.b) + ' : ' + (t > 0 ? s[t - 1] : s[t]) + ' × ' + r.k + (r.b > 0 ? ' + ' : ' − ') + Math.abs(r.b) + ' = ' + (t > 0 ? s[t] : s[t + 1]) + '.';
      return 'Chaque nombre est la somme des deux d’avant : ' + (t >= 2 ? s[t - 2] + ' + ' + s[t - 1] + ' = ' + s[t] + '.' : s[t] + ' + ' + s[t + 1] + ' = ' + s[t + 2] + '.');
    }
    function valider() {
      if (fini || !saisie) return;
      if (+saisie === p.termes[p.trou]) { fini = true; dalles[p.trou].classList.remove('trou'); dalles[p.trou].classList.add('pose'); son.pose(); ctx.gagne(); }
      else { fini = true; sauts.forEach(function (s) { s.classList.add('vu'); }); saisie = String(p.termes[p.trou]); affiche(); dalles[p.trou].classList.add('revele'); secoue(dalles[p.trou]); ctx.faute(explique(), { fin: true }); }
    }
    function frappe(k) {
      if (fini) return; ctx.calme();
      if (k === 'ok') return valider();
      if (k === '⌫') saisie = saisie.slice(0, -1); else if (saisie.length < 3) saisie = (saisie === '0' ? '' : saisie) + k;
      son.clic(); affiche();
    }
    clavier.addEventListener('click', function (ev) { var b = ev.target.closest('.touche'); if (b) { son.reveil(); frappe(b.dataset.k); } });
    function touche(ev) { if (/^[0-9]$/.test(ev.key)) frappe(ev.key); else if (ev.key === 'Backspace') frappe('⌫'); else if (ev.key === 'Enter') frappe('ok'); }
    window.addEventListener('keydown', touche);
    function indice() {
      sauts.forEach(function (s, i) { if (i !== p.trou && i + 1 !== p.trou) s.classList.add('vu'); });
      var t = p.regle.t;
      ctx.montre(dalles[p.trou], 'montre-c');
      ctx.note('J’ai écrit les sauts d’une dalle à la suivante. ' + (t === 'plus' || t === 'moins' ? 'C’est toujours le même saut : refais-le encore une fois.' : t === 'fois' ? 'Compare chaque nombre au précédent : est-ce son double, son triple ?'
        : t === 'affine' ? 'Ils ne sont pas réguliers. Essaie le double ou le triple de chaque nombre : il manque toujours la même chose, ou il y a toujours la même chose en trop.' : t === 'croit' ? 'Les sauts changent : de combien grandissent-ils à chaque fois ?' : t === 'alterne' ? 'Deux sauts différents se relaient, toujours dans le même ordre.' : 'Additionne deux dalles voisines, puis regarde la dalle d’après.'));
    }
    return { p: p, indice: indice, detruire: function () { window.removeEventListener('keydown', touche); }, consigne: 'Quel nombre manque sur les pas japonais ? Tape-le, puis valide.' };
  };

  // =====================================================================================================
  // MATRICES 3×3
  // =====================================================================================================
  types.matrice = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), cases = [], racine = el('div', 'parterre matrice'), r, c, tour = 0;
    function dessin(e) { return D.forme(e.f, e.c, { nb: e.n + 1 }); }
    for (r = 0; r < 3; r++) { var rang = el('div', 'rang'); for (c = 0; c < 3; c++) { var k = r * 3 + c, d = el('span', 'case fixe' + (k === p.trou ? ' trou' : ''), k === p.trou ? '<b>?</b>' : dessin(p.cases[k])); cases.push(d); rang.appendChild(d); } racine.appendChild(rang); }
    ctx.zone.appendChild(racine);
    p.choix.forEach(function (e, i) { var b = bouton('piece dalle', dessin(e), maj(nomPiece(e.f, e.c, e.n))); b.dataset.i = i; ctx.pieces.appendChild(b); });
    ctx.mesure({ cols: 3, rows: 3, cadre: true, max: 132, pmax: 88 });
    var SUJET = { f: 'La forme', c: 'La couleur', n: 'Le nombre' }, REGARDE = { f: 'Ne regarde que les formes', c: 'Ne regarde que les couleurs', n: 'Compte seulement combien il y en a' };
    function regle(a) { var md = p.modes[a], meme = a === 'n' ? 'le même' : 'la même'; return SUJET[a] + (md === 'lig' ? ' est ' + meme + ' sur toute la ligne' : md === 'col' ? ' est ' + meme + ' dans toute la colonne' : ' change à chaque case : chaque ligne et chaque colonne a les trois'); }
    ctx.poseur({ direct: true, poser: function (piece) {
      var i = +piece.dataset.i, d = cases[p.trou], e = p.cases[p.trou];
      d.innerHTML = dessin(e); d.classList.remove('trou');
      if (i === p.reponse) { d.classList.add('pose'); son.pose(); ctx.gagne(); }
      else { d.classList.add('revele'); secoue(piece); ctx.faute(['f', 'c', 'n'].map(regle).join('. ') + '. Il fallait ' + nomPiece(e.f, e.c, e.n) + '.', { fin: true }); }
    } });
    function indice() {
      var a = ['f', 'c', 'n'][tour++ % 3], md = p.modes[a], tr = Math.floor(p.trou / 3), tc = p.trou % 3;
      ctx.montre(cases.filter(function (d, k) { return k !== p.trou && (md === 'lig' ? Math.floor(k / 3) === tr : md === 'col' ? k % 3 === tc : Math.floor(k / 3) === tr || k % 3 === tc); }), 'montre-u'); ctx.montre(cases[p.trou], 'montre-c');
      ctx.note(REGARDE[a] + '. ' + (md === 'lig' ? 'Sur chaque ligne, que remarques-tu ? Les cases qui brillent sont sur la ligne du trou.' : md === 'col' ? 'Dans chaque colonne, que remarques-tu ? Les cases qui brillent sont dans la colonne du trou.'
        : 'Chaque ligne et chaque colonne a les trois : que manque-t-il à la ligne et à la colonne qui brillent ?') + (tour % 3 ? ' Redemande-moi pour la suite.' : ''));
    }
    return { p: p, indice: indice, consigne: 'Quelle case manque dans le carré ? Observe les lignes et les colonnes : forme, couleur et nombre.' };
  };

  // =====================================================================================================
  // LA BALANCE (dessin commun aux deux casse-tête de pesée)
  // =====================================================================================================
  function balance() {
    var racine = el('div', 'balanceBoite', '<svg viewBox="0 0 300 204" class="balance" aria-hidden="true">' +
      '<path d="M150 34 136 184h28Z" fill="#b07a3c"/><rect x="92" y="178" width="116" height="16" rx="8" fill="#8a5a2b"/>' +
      '<g class="fleau"><rect x="42" y="28" width="216" height="11" rx="5.500" fill="#d39a58"/><rect x="42" y="28" width="216" height="4" rx="2" fill="#e9bb80"/></g>' +
      '<circle cx="150" cy="34" r="11" fill="#ffc83d" stroke="#b07a3c" stroke-width="3"/>' +
      ['g', 'd'].map(function (k) { return '<g class="plat ' + k + '"><path d="M0 0-46 84M0 0 46 84" stroke="#8a5a2b" stroke-width="2.500" fill="none"/><g class="charge"></g><path d="M-58 84h116c0 12-26 18-58 18s-58-6-58-18Z" fill="#e7b96b" stroke="#b07a3c" stroke-width="3"/></g>'; }).join('') + '</svg>');
    var sv = racine.firstChild, fleau = sv.querySelector('.fleau'), plats = { g: sv.querySelector('.plat.g'), d: sv.querySelector('.plat.d') };
    function pencher(sens) {
      var a = sens * 11 * Math.PI / 180, dx = 100 * Math.cos(a), dy = 100 * Math.sin(a);
      fleau.style.transform = 'rotate(' + sens * 11 + 'deg)';
      plats.g.style.transform = 'translate(' + (150 - dx) + 'px,' + (34 - dy) + 'px)'; plats.d.style.transform = 'translate(' + (150 + dx) + 'px,' + (34 + dy) + 'px)';
      racine.dataset.sens = sens;
    }
    function charger(cote, dessins) {
      var nb = dessins.length, t = nb <= 1 ? 58 : nb === 2 ? 48 : nb === 3 ? 38 : 34, parRang = nb <= 3 ? nb : Math.ceil(nb / 2), s = '';
      dessins.forEach(function (d, i) { var rg = Math.floor(i / parRang), col = i % parRang, nbR = rg === 0 ? Math.min(parRang, nb) : nb - parRang; s += incruste(d, (col - (nbR - 1) / 2) * (t - 2) - t / 2, 87 - t - rg * (t - 9), t); });
      plats[cote].querySelector('.charge').innerHTML = s;
    }
    pencher(0);
    return { racine: racine, pencher: pencher, charger: charger };
  }
  function plusLe(o, mot) { return (o.g === 'f' ? 'la plus ' : 'le plus ') + o[mot]; }

  // --- lire deux pesées ---
  types.pesees = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), noms = L.melange(Object.keys(D.OBJETS), hasard).slice(0, p.n), objs = noms.map(function (x) { return D.OBJETS[x]; });
    var racine = el('div', 'pesees'), figures = [], pieces = [], choisis = [], fini = false;
    p.pesees.forEach(function (ps, k) {
      var b = balance(), lourdAGauche = hasard() < 0.5, f = el('figure', 'pesee');
      b.charger(lourdAGauche ? 'g' : 'd', [D.objet(noms[ps[0]])]); b.charger(lourdAGauche ? 'd' : 'g', [D.objet(noms[ps[1]])]); b.pencher(lourdAGauche ? -1 : 1);
      f.appendChild(el('figcaption', '', (k + 1) + '<sup>' + (k ? 'e' : 're') + '</sup> pesée')); f.appendChild(b.racine);
      f.setAttribute('role', 'img'); f.setAttribute('aria-label', 'Pesée ' + (k + 1) + ' : ' + objs[ps[0]].le + ' est plus ' + objs[ps[0]].lourd + ' que ' + objs[ps[1]].le);
      figures.push(f); racine.appendChild(f);
    });
    var rangs = null;
    if (p.question === 'ordre') {
      rangs = el('div', 'rangement', '<small>le plus léger</small>' + new Array(p.n + 1).join('<span></span>') + '<small>le plus lourd</small>');
      var defaire = bouton('defaire', '↺', 'Recommencer le rangement'); rangs.appendChild(defaire);
      defaire.addEventListener('click', function () { if (fini) return; son.ote(); vider(); });
      racine.appendChild(rangs);
    }
    ctx.zone.appendChild(racine);
    noms.forEach(function (nom, i) { var b = bouton('piece objet', D.objet(nom), maj(objs[i].le)); b.dataset.i = i; pieces.push(b); ctx.pieces.appendChild(b); });
    ctx.mesure(function (W, H) {
      var large = W > H * 1.15; racine.classList.toggle('large', large);
      if (p.pesees.length > 2) return large ? { cols: 3.15, rows: 0.8 + 0.2, mx: 40, my: 60, max: 440, pmax: 88 } : { cols: 1.02, rows: 2.3 + 0.3, mx: 10, my: 60, max: 400, pmax: 84 };
      return large ? { cols: 2.1, rows: 0.8 + (rangs ? 0.2 : 0), mx: 30, my: 30 + (rangs ? 30 : 0), max: 440, pmax: 96 } : { cols: 1.02, rows: 1.56 + (rangs ? 0.3 : 0), mx: 10, my: 40, max: 400, pmax: 96 };
    });
    function vider() { choisis = []; pieces.forEach(function (b) { b.disabled = false; b.classList.remove('partie'); }); Array.prototype.forEach.call(rangs.querySelectorAll('span'), function (s) { s.innerHTML = ''; }); }
    function explique() {
      var t = p.pesees.map(function (ps, k) { return ['Première', 'Deuxième', 'Troisième'][k] + ' pesée : ' + objs[ps[0]].le + ' est plus ' + objs[ps[0]].lourd + ' que ' + objs[ps[1]].le + '.'; }).join(' ');
      var lourd = objs[p.ordre[p.n - 1]], leger = objs[p.ordre[0]];
      if (p.question === 'lourd') return t + ' Donc ' + lourd.le + ' est ' + plusLe(lourd, 'lourd') + ' des trois : ' + (lourd.g === 'f' ? 'elle' : 'il') + ' ne monte jamais.';
      if (p.question === 'leger') return t + ' Donc ' + leger.le + ' est ' + plusLe(leger, 'leger') + ' des trois : ' + (leger.g === 'f' ? 'elle' : 'il') + ' ne descend jamais.';
      return t + ' Du plus léger au plus lourd : ' + enumere(p.ordre.map(function (i) { return objs[i].le; })) + '.';
    }
    function juger(rep) {
      fini = true;
      if (rep === p.reponse) { son.pose(); ctx.gagne(); }
      else { pieces.forEach(function (b, i) { if (p.question !== 'ordre' && String(i) === p.reponse) ctx.montre(b, 'montre-c'); }); ctx.faute(explique(), { fin: true }); }
    }
    ctx.poseur({ direct: true, poser: function (piece) {
      if (fini) return; var i = +piece.dataset.i;
      if (p.question !== 'ordre') { juger(String(i)); return; }
      choisis.push(i); piece.disabled = true; piece.classList.add('partie'); son.pose();
      rangs.querySelectorAll('span')[choisis.length - 1].innerHTML = D.objet(noms[i]);
      if (choisis.length === p.n) juger(choisis.join(','));
    } });
    function indice() {
      figures.forEach(function (f) { ctx.montre(f, 'montre-u'); });
      ctx.note(p.question === 'lourd' ? 'Le plateau qui descend porte toujours le fruit le plus lourd des deux. Cherche le fruit qui n’est jamais du côté qui monte.'
        : p.question === 'leger' ? 'Le plateau qui monte porte toujours le fruit le plus léger des deux. Cherche le fruit qui n’est jamais du côté qui descend.'
          : 'Trouve d’abord le plus lourd (il ne monte jamais) et le plus léger (il ne descend jamais). ' + (p.n > 3 ? 'Puis compare les deux qui restent.' : 'Celui qui reste va au milieu.'));
    }
    return { p: p, noms: noms, indice: indice,
      consigne: p.question === 'lourd' ? 'Regarde les deux pesées. Quel est le fruit le plus lourd des trois ?' : p.question === 'leger' ? 'Regarde les deux pesées. Quel est le fruit le plus léger des trois ?' : 'Regarde les ' + (p.pesees.length > 2 ? 'trois' : 'deux') + ' pesées, puis touche les fruits du plus léger au plus lourd.' };
  };

  // --- chercher la pomme lourde : la balance répond toujours de la façon la moins arrangeante ---
  types.balance = function (niv, reglage) {
    var n = reglage.n, k = reglage.pesees, lieu = [], pommes = [], suspects = [], faites = 0, mode = 'peser', b = balance(), i;
    var racine = el('div', 'chercher'), journal = el('ol', 'journal');
    var zg = bouton('cible plateauCible g', '', 'Plateau de gauche'), zd = bouton('cible plateauCible d', '', 'Plateau de droite'); zg.dataset.cote = 'G'; zd.dataset.cote = 'D';
    b.racine.appendChild(zg); b.racine.appendChild(zd); racine.appendChild(b.racine); racine.appendChild(journal); ctx.zone.appendChild(racine);
    function pastille(i) { return D.objet('pomme').replace('</svg>', '<circle cx="50" cy="62" r="17" fill="#fff8ec"/><text x="50" y="70" text-anchor="middle" font-size="26" font-weight="800" style="font-family:var(--f-titre)" fill="#1d2b4f">' + (i + 1) + '</text></svg>'); }
    for (i = 0; i < n; i++) { lieu.push('T'); suspects.push(i); var pc = bouton('piece pomme', pastille(i), 'Pomme ' + (i + 1)); pc.dataset.i = i; pommes.push(pc); ctx.pieces.appendChild(pc); }
    ctx.pieces.classList.add('cible', 'table'); ctx.pieces.dataset.cote = 'T';
    var peserB = bouton('peser', 'Peser', 'Peser'), compte = el('span', 'nbPesees');
    ctx.outil.appendChild(compte); ctx.outil.appendChild(peserB);
    ctx.mesure({ cols: 3, rows: 2.04 + (k > 1 ? 0.3 : 0.2), mx: 20, my: 30, max: 210, pmax: 76 });
    function sur(c) { return lieu.map(function (l, i) { return l === c ? i : -1; }).filter(function (i) { return i >= 0; }); }
    function dessine() {
      b.charger('g', sur('G').map(pastille)); b.charger('d', sur('D').map(pastille));
      pommes.forEach(function (pc, i) { var loin = lieu[i] !== 'T'; pc.disabled = loin; pc.classList.toggle('partie', loin); });
      compte.innerHTML = 'Pesée' + (k > 1 ? 's' : '') + ' <b>' + faites + '/' + k + '</b>'; peserB.disabled = mode !== 'peser';
    }
    dessine();
    function deplacer(i, vers) { if (mode !== 'peser') return; lieu[i] = vers; b.pencher(0); son.pose(); dessine(); }
    function noms(l) { return enumere(l.map(function (i) { return String(i + 1); })); }
    peserB.addEventListener('click', function () {
      if (mode !== 'peser') return; son.reveil(); ctx.calme();
      var G = sur('G'), Dr = sur('D');
      if (!G.length || !Dr.length) { ctx.note('Pose des pommes sur les deux plateaux : touche une pomme, puis un plateau.'); return; }
      if (G.length !== Dr.length) { ctx.note('Mets autant de pommes de chaque côté. Sinon le côté le plus chargé descend, et on n’apprend rien.'); return; }
      faites++; var res = L.balance.peser(suspects, G, Dr, k - faites, hasard); suspects = res.suspects; b.pencher(res.sens); son.balance();
      var pl = G.length > 1 ? 's' : '', li = el('li', '', '<b>' + noms(G) + '</b> ' + (res.sens < 0 ? 'plus lourde' + pl + ' que' : res.sens > 0 ? 'plus légère' + pl + ' que' : 'aussi lourde' + pl + ' que') + ' <b>' + noms(Dr) + '</b>'); journal.appendChild(li);
      var texte = res.sens === 0 ? 'Équilibre ! La pomme en or n’est sur aucun des deux plateaux.' : 'Le plateau de ' + (res.sens < 0 ? 'gauche' : 'droite') + ' descend : la pomme en or est dessus.';
      mode = 'attente'; dessine();
      if (faites < k) { ctx.bulle(texte + (k - faites > 1 ? ' Il te reste ' + (k - faites) + ' pesées' : ' Il te reste une pesée') + ' : choisis bien quoi peser.', ''); ctx.apres(1700, function () { mode = 'peser'; dessine(); }); }
      else { ctx.bulle(texte + ' Plus de pesée ! Touche maintenant la pomme en or.', '');
        ctx.apres(1900, function () { for (var i = 0; i < n; i++) lieu[i] = 'T'; b.pencher(0); mode = 'designer'; dessine(); ctx.poseur({ direct: true, poser: designer }); }); }
    });
    function designer(piece) {
      if (mode !== 'designer') return; var i = +piece.dataset.i; mode = 'fini';
      if (suspects.length === 1 && suspects[0] === i) { piece.innerHTML = D.objet('pomme', true); piece.classList.add('or', 'pose'); son.cle(); ctx.gagne(); return; }
      var vraie = suspects.filter(function (x) { return x !== i; })[0]; if (vraie === undefined) vraie = suspects[0];
      suspects.forEach(function (x) { ctx.montre(pommes[x], 'montre-u'); });
      pommes[vraie].innerHTML = D.objet('pomme', true); pommes[vraie].classList.add('or'); secoue(piece);
      ctx.faute(suspects.length > 1
        ? 'Raté : c’était la pomme ' + (vraie + 1) + '. Après tes pesées, ' + suspects.length + ' pommes pouvaient encore être en or (elles brillent). L’astuce : fais trois tas égaux, pèse deux tas et garde le troisième sur la table. Si ça penche, l’or est du côté qui descend ; sinon il est sur la table.'
        : 'Regarde le carnet des pesées : une seule pomme pouvait encore être en or, la ' + (vraie + 1) + '.', { fin: true });
    }
    function indice() {
      if (mode === 'designer') { ctx.note(suspects.length === 1 ? 'Relis le carnet des pesées : chaque pesée écarte des pommes. Une seule peut encore être en or.' : 'Avec ces pesées, plusieurs pommes sont encore possibles… Choisis-en une, puis on réessaiera avec trois tas égaux.'); return; }
      if (faites === 0) ctx.note(n === 3 ? 'Tu n’as qu’une pesée. Pose une pomme de chaque côté et laisse la troisième sur la table : si la balance reste droite, l’or est sur la table !'
        : 'Une pesée peut répondre trois choses : gauche, droite ou équilibre. Fais donc trois tas ' + (n === 8 ? 'presque pareils (trois, trois et deux pommes)' : 'de ' + (n === 12 ? 'quatre' : 'trois') + ' pommes') + ' : un tas à gauche, un tas à droite, un tas sur la table.');
      else { suspects.forEach(function (x) { ctx.montre(pommes[x], 'montre-u'); });
        var reprendre = sur('G').length || sur('D').length ? ' Pour reprendre une pomme, touche son plateau.' : '';
        ctx.note(suspects.length === 1 ? 'Une seule pomme brille : c’est forcément elle ! Fais ta dernière pesée, puis montre-la.'
          : k - faites > 1 ? 'La pomme en or est parmi celles qui brillent. Fais encore trois tas presque pareils, seulement avec elles.' + reprendre
          : suspects.length === 2 ? 'La pomme en or est l’une des deux qui brillent. Pèses-en une contre l’autre : celle qui descend est en or.' + reprendre
          : suspects.length === 3 ? 'La pomme en or est parmi celles qui brillent. Pèses-en une contre une, et garde la dernière sur la table.' + reprendre : 'La pomme en or est parmi celles qui brillent : il en reste ' + suspects.length + ', c’est trop pour une seule pesée. Essaie quand même, puis on recommencera avec trois tas égaux.'); }
    }
    ctx.poseur({ sansChoixCase: true, poser: function (piece, cible) { deplacer(+piece.dataset.i, cible.dataset.cote || 'T'); },
      toucher: function (cible) { var c = cible.dataset.cote; if (c === 'T' || mode !== 'peser') return true; var l = sur(c); if (l.length) { lieu[l[l.length - 1]] = 'T'; b.pencher(0); son.ote(); dessine(); } return true; } });
    return { p: { n: n, pesees: k }, indice: indice, suspects: function () { return suspects.slice(); },
      detruire: function () { ctx.pieces.classList.remove('cible', 'table'); delete ctx.pieces.dataset.cote; },
      consigne: 'Une de ces pommes cache une pépite d’or : elle est plus lourde que les autres. Trouve-la en ' + ['une seule pesée', 'deux pesées', 'trois pesées'][k - 1] + ' ! Touche une pomme, puis un plateau.' };
  };

  types.outils = { jeton: jeton, bouton: bouton, nomPiece: nomPiece, maj: maj, secoue: secoue };      // for annees-jeux.js
  return types;
};
