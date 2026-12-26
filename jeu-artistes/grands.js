// L'atelier des artistes : la série difficile (9), l'atelier du dessinateur. Perspective, proportions, mise au carreau, ombres, valeurs, composition.
// Chargé après donnees.js, par le jeu et par verifier.js. Les étapes sont des données pures ; PLANS les dessine (400 × 300) d'après le point p de l'enfant.
// Nouvelles étapes : 'regle' (un point à faire glisser, puis « Vérifier »), 'choisir' (trois dessins, un seul juste), 'pointer' (toucher les bons endroits),
// 'valeurs' (clair, moyen ou foncé sur chaque face), 'carreau' (recopier un dessin case par case).
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = node ? require('./donnees.js') : racine.ARTISTES_DONNEES;
  var E = '#2b2540', OEIL = 0.9375;      // les yeux au milieu de la tête, qui tient huit fois dans la hauteur : 1 - 1/16
  function mil(a, b, t) { return [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t]; }

  // ---------- les huit missions ; un tour sur deux est vu dans un miroir, les mesures changent sur trois tours ----------
  function neuf(n) {
    var k = n % 3, mir = n % 2;
    function mx(x) { return mir ? 400 - x : x; }
    var f1 = [[200, 130], [185, 145], [215, 120]][k], f2 = [mx([290, 275, 305][k]), [110, 125, 100][k]];
    var pot = { F: [mx(340), 140], x0: mx(40), yb: 280, yt: 60 }, tp = [0.5, 0.25, 0.75][k], tm = [[2 / 3, 1 / 2], [3 / 4, 3 / 5], [1 / 2, 1 / 3]][k];
    var H = 135, pieds = [210, 240, 180][k], lampe = [[60, 50, 180, 150, 300], [70, 40, 160, 130, 280], [50, 60, 170, 155, 290]][k];
    lampe[4] = Math.round(lampe[0] + (lampe[2] - lampe[0]) * (250 - lampe[1]) / (lampe[3] - lampe[1]));
    var basse = [[340, 110, 240, 180], [350, 130, 260, 190], [330, 100, 250, 190]][k]; basse[4] = Math.round(basse[0] + (basse[2] - basse[0]) * (250 - basse[1]) / (basse[3] - basse[1]));
    var sol = [[120, 90, 80], [100, 60, 50], [120, 60, 80]][k], ombre2 = sol[1] * sol[2] / sol[0], can = [8, 6, 8][k];
    var dessins = [
      { nom: 'un poisson', pts: [[0, 2], [2, 0], [5, 2], [7, 0], [7, 5], [5, 3], [2, 5]] }, { nom: 'un voilier', pts: [[0, 4], [3, 4], [3, 0], [6, 4], [8, 4], [6, 6], [2, 6]] },
      { nom: 'une maison', pts: [[1, 6], [1, 3], [4, 0], [7, 3], [7, 6], [5, 6], [5, 4], [3, 4], [3, 6]] }], petits = [
      { nom: 'une fusée', pts: [[2, 0], [3, 2], [4, 5], [2, 4], [0, 5], [1, 2]] }, { nom: 'une flèche', pts: [[0, 1], [3, 1], [3, 0], [5, 2], [3, 5], [3, 3], [0, 3]] }, { nom: 'un drapeau', pts: [[1, 0], [5, 1], [5, 3], [2, 4], [2, 5], [1, 5]] }];
    var haute = [-0.5, 0.8, 0.35], rase = [-0.85, 0.35, 0.39]; if (mir) { haute[0] *= -1; rase[0] *= -1; }
    var boites = [[1, 0, -1], [-1, 1, 0], [0, -1, 1]][k], corps = [[8, 4, 6], [4, 6, 8], [6, 8, 4]][k], quiB = [1, -1, 0][k], quiC = [8, 4, 6][k];
    return [
      { id: 'fuite', titre: 'Le point de fuite', icone: 'fuite', chute: 'Des lignes parallèles qui s’éloignent se rejoignent toutes au même endroit : le point de fuite.', etapes: [
        { type: 'savoir', figure: { plan: 'fuite', g: { F: [200, 140] }, p: [200, 140] }, titre: 'La perspective',
          texte: 'Vers 1415, à Florence, l’architecte Filippo Brunelleschi montre comment dessiner la profondeur avec une règle. Les bords d’un couloir sont parallèles, et pourtant, sur le dessin, ils se rejoignent en un seul point : le point de fuite.', dit: 'Lis la fiche, puis à toi de jouer.' },
        { type: 'regle', plan: 'fuite', g: { F: f1 }, axe: 'xy', depart: [mx(120), 210], bons: [f1], tol: 9, pas: 5, dit: 'Ce couloir n’est pas fini. Fais glisser le point là où ses quatre bords se rejoignent, puis vérifie.', aide: 'Chaque ligne en pointillé doit continuer tout droit le bord du couloir.' },
        { type: 'regle', plan: 'fuite', g: { F: f2 }, axe: 'xy', depart: [200, 150], bons: [f2], tol: 9, pas: 5, dit: 'Le peintre s’est mis sur le côté. Où est le point de fuite, maintenant ?', aide: 'Il n’est plus au milieu. Prolonge les bords du couloir, tout droit.' }] },
      { id: 'poteaux', titre: 'Les poteaux', icone: 'perspective', chute: 'Au loin, les choses rapetissent et se resserrent. Les diagonales donnent le vrai milieu.', etapes: [
        { type: 'regle', plan: 'poteau', g: Object.assign({ t: tp }, pot), axe: 'y', depart: [mil([pot.x0, 0], pot.F, tp)[0], 40], bons: [mil([pot.x0, pot.yt], pot.F, tp)], tol: 5, pas: 2, dit: 'Tous ces poteaux ont la même hauteur. Règle le haut du deuxième. La croix rouge est le point de fuite.', aide: 'Imagine une ligne du haut du premier poteau jusqu’à la croix rouge : elle touche le haut de tous les autres.' },
        { type: 'regle', plan: 'milieu', g: Object.assign({ t: tm[0], tb: tm[1] }, pot), axe: 'x', depart: [mil([pot.x0, 0], pot.F, tm[0] * 0.28)[0], 0], bons: [[mil([pot.x0, 0], pot.F, tm[1])[0], 0]], tol: 5, pas: 2, dit: 'Il manque un poteau, juste au milieu des deux autres en vrai. Sur le dessin, est-ce au milieu ? Place-le.', aide: 'Relie le haut de l’un au pied de l’autre, des deux façons : le vrai milieu est au croisement.' }] },
      { id: 'oeil', titre: 'À hauteur d’œil', icone: 'oeil', chute: 'La ligne d’horizon passe à la hauteur des yeux du peintre. Elle coupe toutes les personnes de sa taille au même endroit.', etapes: [
        { type: 'choisir', plan: 'boite', choix: boites, bon: boites.indexOf(quiB), dit: 'Le peintre regarde droit devant lui. Quelle boîte est posée ' + { '1': 'plus bas que ses yeux', '-1': 'plus haut que ses yeux', '0': 'juste à la hauteur de ses yeux' }[quiB] + ' ?', aide: 'Quand une boîte est plus bas que nos yeux, on voit son dessus. Plus haut, on voit son dessous.' },
        { type: 'regle', plan: 'personne', g: { H: H, x: 200, pieds: pieds, part: 1, mir: mir }, axe: 'y', depart: [200, 60], bons: [[200, pieds - (pieds - H) / OEIL]], tol: 5, pas: 1, dit: 'Ces personnes ont toutes la taille du peintre. Règle celle du milieu. Regarde où passe l’horizon chez les autres !', aide: 'L’horizon passe devant les yeux de chacun. Ce doit être pareil pour elle.' },
        { type: 'regle', plan: 'personne', g: { H: H, x: 200, pieds: 240, part: 0.5, mir: mir }, axe: 'y', depart: [200, 100], bons: [[200, 240 - (240 - H) / OEIL / 2]], tol: 5, pas: 1, dit: 'Cet enfant est deux fois plus petit que l’adulte juste à côté de lui. Règle sa taille.', aide: 'Leurs pieds sont sur la même ligne. La tête de l’enfant arrive à la moitié de l’adulte.' }] },
      { id: 'corps', titre: 'Les proportions du corps', icone: 'corps', chute: 'Adulte : huit têtes. Enfant : six têtes. Bébé : quatre. Et les jambes font la moitié d’un adulte.', etapes: [
        { type: 'savoir', figure: { plan: 'corps', g: { tetes: 8, quoi: 'tete', regle: 1 }, p: [230, 60] }, titre: 'Mesurer avec la tête',
          texte: 'Pour dessiner un corps, les artistes mesurent en têtes. Vers 1490, Léonard de Vinci note qu’un adulte mesure environ huit fois la hauteur de sa tête. Un enfant a une tête plus grande par rapport à son corps : il en mesure environ six.', dit: 'Lis la fiche, puis à toi de jouer.' },
        { type: 'regle', plan: 'corps', g: { tetes: can, quoi: 'tete' }, axe: 'y', depart: [230, 110], bons: [[230, 30 + 240 / can]], tol: 3, pas: 2, dit: can === 8 ? 'Cet adulte mesure 240 sur la règle. La tête y tient huit fois. Règle le bas du menton.' : 'Cet enfant mesure 240 sur la règle. La tête y tient six fois. Règle le bas du menton.', aide: '240 divisé par ' + (can === 8 ? 'huit' : 'six') + ' : voilà la hauteur de la tête sur la règle.' },
        { type: 'regle', plan: 'corps', g: { tetes: 8, quoi: 'hanches' }, axe: 'y', depart: [230, [104, 200, 110][k]], bons: [[230, 150]], tol: 5, pas: 2, dit: 'Chez un adulte, les jambes font la moitié de la hauteur. Règle le haut des jambes.', aide: 'Quelle est la moitié de 240 ?' },
        { type: 'choisir', plan: 'silhouette', choix: corps, bon: corps.indexOf(quiC), dit: 'Un bébé, un enfant et un adulte, dessinés à la même hauteur. Lequel est ' + { 8: 'l’adulte', 4: 'le bébé', 6: 'l’enfant' }[quiC] + ' ?', aide: 'Compte combien de fois la tête tient dans le corps : quatre, six ou huit.' }] },
      { id: 'carreau', titre: 'La mise au carreau', icone: 'carreau', chute: 'Case par case, on agrandit ou on déforme un dessin sans se tromper.', etapes: [
        Object.assign({ type: 'carreau', grille: 'droite', n: [8, 6], dit: 'Recopie ce dessin en grand. Touche les points dans l’ordre des numéros, au bon croisement de la grande grille.', aide: 'Lis la lettre de la colonne et le chiffre de la ligne, puis cherche le même croisement.' }, dessins[k]),
        Object.assign({ type: 'carreau', grille: 'large', n: [5, 5], dit: 'Cette grille est déformée ! Recopie quand même, croisement par croisement : c’est une anamorphose.', aide: 'Ne regarde pas les distances. Seuls comptent la lettre et le chiffre.' }, petits[k])] },
      { id: 'ombres', titre: 'Les ombres portées', icone: 'ombre', chute: 'Un rayon droit, de la lampe jusqu’au sol en passant par le haut de l’objet : là finit l’ombre.', etapes: [
        { type: 'regle', plan: 'ombre', g: { L: [mx(lampe[0]), lampe[1]], x: mx(lampe[2]), yt: lampe[3], sol: 250 }, axe: 'x', depart: [mx(lampe[2] + 30), 250], bons: [[mx(lampe[4]), 250]], tol: 7, pas: 2, dit: 'La lampe éclaire ce poteau. Jusqu’où va son ombre ? Fais glisser le bout de l’ombre.', aide: 'La lumière va tout droit : de la lampe, elle frôle le haut du poteau, puis touche le sol.' },
        { type: 'regle', plan: 'ombre', g: { L: [mx(basse[0]), basse[1]], x: mx(basse[2]), yt: basse[3], sol: 250 }, axe: 'x', depart: [mx(basse[2] - 20), 250], bons: [[mx(basse[4]), 250]], tol: 7, pas: 2, dit: 'La lampe a changé de place, et elle est plus basse. Où finit l’ombre, maintenant ?', aide: 'Pose une règle imaginaire sur la lampe et sur le haut du poteau. Où touche-t-elle le sol ?' },
        { type: 'regle', plan: 'soleil', g: { h1: sol[0], s1: sol[1], h2: sol[2], mir: mir }, axe: 'x', depart: [mx(250), 250], bons: [[mx(230 + ombre2), 250]], tol: 4, pas: 1, dit: 'Le soleil est si loin que ses rayons sont parallèles. Le grand poteau a une ombre de ' + sol[1] / 10 + ' mètres. Et le petit ?', aide: 'L’ombre grandit comme le poteau : cherche par combien il faut multiplier ou diviser.' }] },
      { id: 'valeurs', titre: 'Les valeurs', icone: 'valeurs', chute: 'Clair, moyen, foncé : trois valeurs suffisent pour donner du volume.', etapes: [
        { type: 'pointer', plan: 'boule', g: { mir: mir }, suite: [['lumiere', 'la zone de lumière'], ['propre', 'l’ombre propre'], ['reflet', 'le reflet'], ['portee', 'l’ombre portée']], dit: 'L’ombre propre est sur l’objet. L’ombre portée est à côté. Le reflet est un peu de clarté renvoyée par la table. Touche chaque zone demandée.', aides: { lumiere: 'La zone de lumière est tournée vers la lampe.', propre: 'L’ombre propre est sur la boule, du côté opposé à la lampe.', reflet: 'Le reflet est sur le bord de l’ombre, tout près de la table.', portee: 'L’ombre portée est celle que la boule jette sur la table.' } },
        { type: 'valeurs', cubes: [[200, 165, 1]], L: k === 1 ? rase : haute, dit: 'Touche les faces du cube pour les peindre : clair, moyen ou foncé. Regarde d’où vient la lumière.', aide: 'La face la plus tournée vers la lampe est claire. Celle qui lui tourne le dos est foncée.' },
        { type: 'valeurs', cubes: [[mx(150), 175, 0.75], [mx(315), 200, 0.6]], L: k === 1 ? haute : rase, dit: 'La lampe a bougé ! Peins les deux blocs : la même lumière les éclaire tous les deux.', aide: 'Deux faces tournées du même côté ont la même valeur.' }] },
      { id: 'composer', titre: 'Composer un paysage', icone: 'tiers', chute: 'Le lointain pâlit et bleuit, et le sujet se place mieux à un tiers du tableau qu’au milieu.', etapes: [
        { type: 'pointer', plan: 'monts', g: { ordre: [[2, 0, 3, 1], [1, 3, 0, 2], [3, 2, 1, 0]][k] }, suite: [['0', 'la montagne la plus proche'], ['1', 'la suivante'], ['2', 'encore la suivante'], ['3', 'la plus lointaine']], dit: 'Quatre morceaux du même paysage. L’air éclaircit et bleuit le lointain. Touche les montagnes, de la plus proche à la plus lointaine.', aides: { 0: 'La plus proche a les couleurs les plus fortes, et l’on y voit des sapins.', 1: 'Cherche la plus foncée parmi celles qui restent.', 2: 'Cherche la plus foncée parmi celles qui restent.', 3: 'La plus lointaine est la plus pâle.' } },
        { type: 'regle', plan: 'tiers', g: { quoi: 'horizon' }, axe: 'y', depart: [200, 150], bons: [[200, 100], [200, 200]], tol: 8, pas: 2, dit: 'La règle des tiers : on évite de couper le tableau en deux moitiés. Place l’horizon à un tiers du bord, en haut ou en bas.', aide: 'Coupe la hauteur en trois parts égales : l’horizon se pose sur l’une des deux lignes.' },
        { type: 'regle', plan: 'tiers', g: { quoi: 'sujet' }, axe: 'xy', depart: [200, 150], bons: [[133, 100], [267, 100], [133, 200], [267, 200]], tol: 13, pas: 2, dit: 'Place la montgolfière sur un point fort : là où se croisent deux lignes de tiers.', aide: 'Un tiers depuis un côté, et un tiers depuis le haut ou le bas.' }] }
    ];
  }

  // ---------- les dessins ----------
  function f1(v) { return Math.round(v * 10) / 10; }
  function pol(l, c, plus) { return '<path d="M' + l.map(function (p) { return f1(p[0]) + ' ' + f1(p[1]); }).join('L') + 'Z" fill="' + c + '"' + (plus || '') + '/>'; }
  function trait(a, b, c, w, plus) { return '<path d="M' + f1(a[0]) + ' ' + f1(a[1]) + 'L' + f1(b[0]) + ' ' + f1(b[1]) + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round"' + (plus || '') + '/>'; }
  var TIR = ' stroke-dasharray="3 9"';
  function dit(x, y, t, px, c) { return '<text x="' + f1(x) + '" y="' + f1(y) + '" font-size="' + (px || 15) + '" font-weight="800" text-anchor="middle" fill="' + (c || E) + '">' + t + '</text>'; }
  function croixR(p) { return trait([p[0] - 8, p[1] - 8], [p[0] + 8, p[1] + 8], '#e23d3d', 5) + trait([p[0] + 8, p[1] - 8], [p[0] - 8, p[1] + 8], '#e23d3d', 5); }
  function ciel(H, sol) { return '<rect width="400" height="300" fill="#bfe6f5"/><rect y="' + H + '" width="400" height="' + (300 - H) + '" fill="' + (sol || '#9bd08a') + '"/>'; }
  // une personne debout : la tête va de haut à menton ; les jambes commencent à hanches
  function homme(x, haut, pieds, menton, hanches, c, larg) {
    var h = pieds - haut, t = menton - haut, l = larg || h * 0.24, w = h * 0.055, ep = menton + h * 0.035, tr = Math.max(1, h / 100), s = '', c2 = '#f3cba4', q = l * 0.3;
    function membre(m, lg, coul) { return '<path d="' + m + '" fill="none" stroke="' + E + '" stroke-width="' + f1(lg + tr * 2) + '" stroke-linecap="round" stroke-linejoin="round"/><path d="' + m + '" fill="none" stroke="' + coul + '" stroke-width="' + f1(lg) + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
    [-1, 1].forEach(function (d) {
      var X = function (v) { return f1(x + d * v); }, my = f1(hanches + h * 0.035), jm = (hanches + pieds) / 2;
      s += '<circle cx="' + X(l * 0.5 + w * 1.15) + '" cy="' + my + '" r="' + f1(w * 0.55) + '" fill="' + c2 + '" stroke="' + E + '" stroke-width="' + f1(tr) + '"/>';
      s += membre('M' + X(l * 0.43) + ' ' + f1(ep + w * 0.6) + 'L' + X(l * 0.5 + w * 0.7) + ' ' + f1((ep + hanches) / 2) + 'L' + X(l * 0.5 + w * 1.05) + ' ' + f1(hanches), w, c);
      s += '<path d="M' + X(l * 0.08) + ' ' + f1(pieds) + 'h' + f1(d * l * 0.42) + 'q0 ' + f1(-h * 0.03) + ' ' + f1(-d * l * 0.14) + ' ' + f1(-h * 0.035) + 'h' + f1(-d * l * 0.28) + 'z" fill="' + E + '"/>';
      s += '<path d="M' + X(0) + ' ' + f1(hanches - 1) + 'H' + X(l * 0.4) + 'L' + X(l * 0.37) + ' ' + f1(jm) + 'L' + X(l * 0.31) + ' ' + f1(pieds - h * 0.025) + 'H' + X(l * 0.09) + 'L' + X(0) + ' ' + f1(hanches + (pieds - hanches) * 0.14) + 'Z" fill="#3f4a78" stroke="' + E + '" stroke-width="' + f1(tr) + '" stroke-linejoin="round"/>';
    });
    s += '<rect x="' + f1(x - t * 0.14) + '" y="' + f1(menton - t * 0.12) + '" width="' + f1(t * 0.28) + '" height="' + f1(h * 0.05 + t * 0.12) + '" fill="#e0ab80"/>' +
      '<path d="M' + f1(x - q * 0.5) + ' ' + f1(ep - h * 0.008) + 'Q' + f1(x - l * 0.5) + ' ' + f1(ep) + ' ' + f1(x - l * 0.5) + ' ' + f1(ep + w * 0.9) + 'L' + f1(x - l * 0.38) + ' ' + f1((ep + hanches) / 2) + 'L' + f1(x - l * 0.42) + ' ' + f1(hanches) + 'H' + f1(x + l * 0.42) + 'L' + f1(x + l * 0.38) + ' ' + f1((ep + hanches) / 2) + 'L' + f1(x + l * 0.5) + ' ' + f1(ep + w * 0.9) + 'Q' + f1(x + l * 0.5) + ' ' + f1(ep) + ' ' + f1(x + q * 0.5) + ' ' + f1(ep - h * 0.008) + 'Q' + f1(x) + ' ' + f1(ep + h * 0.02) + ' ' + f1(x - q * 0.5) + ' ' + f1(ep - h * 0.008) + 'Z" fill="' + c + '" stroke="' + E + '" stroke-width="' + f1(tr) + '" stroke-linejoin="round"/>';
    return s + '<g stroke="' + E + '" stroke-width="' + f1(tr) + '">' +
      '<ellipse cx="' + f1(x) + '" cy="' + f1((haut + menton) / 2) + '" rx="' + f1(t * 0.38) + '" ry="' + f1(t / 2) + '" fill="#f3cba4"/></g>' +
      '<path d="M' + f1(x - t * 0.39) + ' ' + f1(haut + t * 0.42) + 'Q' + f1(x - t * 0.4) + ' ' + f1(haut - t * 0.02) + ' ' + f1(x) + ' ' + f1(haut) + 'Q' + f1(x + t * 0.4) + ' ' + f1(haut - t * 0.02) + ' ' + f1(x + t * 0.39) + ' ' + f1(haut + t * 0.42) + 'Q' + f1(x) + ' ' + f1(haut + t * 0.14) + ' ' + f1(x - t * 0.39) + ' ' + f1(haut + t * 0.42) + 'Z" fill="#6b4226"/>' +
      '<circle cx="' + f1(x - t * 0.15) + '" cy="' + f1((haut + menton) / 2) + '" r="' + f1(Math.max(1, t * 0.05)) + '" fill="' + E + '"/><circle cx="' + f1(x + t * 0.15) + '" cy="' + f1((haut + menton) / 2) + '" r="' + f1(Math.max(1, t * 0.05)) + '" fill="' + E + '"/>';
  }
  function debout(x, haut, pieds, c) { var h = pieds - haut; return '<ellipse cx="' + x + '" cy="' + pieds + '" rx="' + f1(h * 0.16) + '" ry="' + f1(h * 0.03) + '" fill="rgba(0,0,0,.2)"/>' + homme(x, haut, pieds, haut + h / 8, haut + h / 2, c); }
  function poteau(x, haut, bas, c) { var w = Math.max(3, (bas - haut) / 22); return '<rect x="' + f1(x - w / 2) + '" y="' + f1(haut) + '" width="' + f1(w) + '" height="' + f1(Math.max(0, bas - haut)) + '" rx="1.5" fill="' + (c || '#8a5a36') + '" stroke="' + E + '" stroke-width="1.5"/>'; }
  function lampion(p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="26" fill="#ffe98a" opacity=".35"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="12" fill="#ffe98a" stroke="' + E + '" stroke-width="3"/>'; }
  var PLANS = {
    fuite: function (g, p, o) {
      var c = [[0, 0], [400, 0], [400, 300], [0, 300]], t = o.fini ? 0.86 : 0.42, v = o.fini ? p : g.F, q = c.map(function (x) { return mil(x, v, t); }), F = ['#e9dcc0', '#d9a878', '#b98455', '#e6bd90'], h = '<rect width="400" height="300" fill="#fffdf6"/>', i;
      for (i = 0; i < 4; i++) h += pol([c[i], c[(i + 1) % 4], q[(i + 1) % 4], q[i]], F[i], ' stroke="' + E + '" stroke-width="2.5" stroke-linejoin="round"');
      if (o.fini) h += pol(q, '#6b4226') + [0.3, 0.52, 0.68, 0.79].map(function (s) { return trait(mil(c[2], v, s), mil(c[3], v, s), E, 1.5, ' opacity=".5"'); }).join('');
      else for (i = 0; i < 4; i++) { h += trait(q[i], p, '#2a4fb8', 3, TIR); if (o.aide > 1) h += trait(q[i], mil(c[i], g.F, 0.66), '#e23d3d', 3.5); }
      return h;
    },
    poteau: function (g, p, o) {
      var a = [g.x0, g.yt], b = [g.x0, g.yb], bas = mil(b, g.F, g.t), h = ciel(g.F[1]) + pol([[g.x0 + (g.F[0] - g.x0) * 0.06, 300], [g.x0 + (g.F[0] - g.x0) * 0.75, 300], g.F], '#d9c39a');
      if (o.aide > 1 || o.fini) h += trait(a, g.F, '#e23d3d', 3, TIR) + trait(b, g.F, '#e23d3d', 3, TIR);
      if (o.fini) [0.25, 0.5, 0.75, 0.88].forEach(function (t) { if (t !== g.t) h += poteau(mil(a, g.F, t)[0], mil(a, g.F, t)[1], mil(b, g.F, t)[1]); });
      return h + poteau(g.x0, g.yt, g.yb) + poteau(p[0], p[1], bas[1], '#c9702e') + croixR(g.F);
    },
    milieu: function (g, p, o) {
      function a(t) { return mil([g.x0, g.yt], g.F, t); } function b(t) { return mil([g.x0, g.yb], g.F, t); }
      var t = (p[0] - g.x0) / (g.F[0] - g.x0), h = ciel(g.F[1]) + pol([[g.x0 + (g.F[0] - g.x0) * 0.06, 300], [g.x0 + (g.F[0] - g.x0) * 0.75, 300], g.F], '#d9c39a');
      h += trait(a(0), g.F, '#5d5185', 1.6) + trait(b(0), g.F, '#5d5185', 1.6);
      if (o.aide || o.fini) h += trait(a(0), b(g.t), '#e23d3d', 3, TIR) + trait(b(0), a(g.t), '#e23d3d', 3, TIR);
      return h + poteau(a(0)[0], a(0)[1], b(0)[1]) + poteau(a(g.t)[0], a(g.t)[1], b(g.t)[1]) + poteau(p[0], a(t)[1], b(t)[1], '#c9702e') + croixR(g.F);
    },
    personne: function (g, p, o) {
      function haut(y) { return y - (y - g.H) / OEIL; } function mx(x) { return g.mir ? 400 - x : x; }
      var h = ciel(g.H, '#e9d3a0') + '<rect y="' + g.H + '" width="400" height="22" fill="#4aa3d8"/>';
      h += debout(mx(330), haut(165), 165, '#8a4fc7') + (g.part < 1 ? debout(mx(262), haut(240), 240, '#3aa655') : debout(mx(270), haut(195), 195, '#3aa655')) + debout(mx(75), haut(285), 285, '#2a4fb8');
      if (o.aide > 1 || o.fini) h += trait([6, g.H], [394, g.H], '#e23d3d', 3, TIR);
      if (g.part < 1 && (o.aide > 1 || o.fini)) h += trait([g.x - 40, 240 - (240 - haut(240)) / 2], [mx(262) + (g.mir ? -20 : 20), 240 - (240 - haut(240)) / 2], '#2a4fb8', 3, TIR);
      return h + (g.part < 1 ? '<ellipse cx="' + g.x + '" cy="240" rx="16" ry="3" fill="rgba(0,0,0,.2)"/>' + homme(g.x, p[1], 240, p[1] + (240 - p[1]) / 6, p[1] + (240 - p[1]) * 0.55, '#e8632e', (240 - p[1]) * 0.3) : debout(g.x, p[1], g.pieds, '#e8632e'));
    },
    corps: function (g, p, o) {
      var h = '<rect width="400" height="300" fill="#fffdf6"/><rect x="34" y="30" width="34" height="240" fill="#ffd97a" stroke="' + E + '" stroke-width="2.5"/>', i, m = g.quoi === 'tete' ? p[1] : 60, ha = g.quoi === 'hanches' ? p[1] : 30 + 240 * (g.tetes === 6 ? 0.55 : 0.5);
      for (i = 0; i <= 24; i++) h += trait([68, 30 + i * 10], [i % 4 ? 60 : 52, 30 + i * 10], E, i % 4 ? 1.2 : 2.4) + (i % 4 ? '' : dit(98, 35 + i * 10, i * 10, 16));
      if (o.fini || g.regle) for (i = 0; i < g.tetes; i++) h += '<rect x="318" y="' + (30 + i * 240 / g.tetes) + '" width="30" height="' + 240 / g.tetes + '" rx="12" fill="' + (i % 2 ? '#f3cba4' : '#ffe2c4') + '" stroke="' + E + '" stroke-width="1.8"/>' + dit(333, 30 + (i + 0.5) * 240 / g.tetes + 5, i + 1, 15);
      h += trait([110, 30], [300, 30], '#b9b2c9', 1.5) + trait([110, 270], [300, 270], '#b9b2c9', 1.5);
      return h + homme(230, 30, 270, m, Math.max(ha, m + 20), g.tetes === 6 ? '#e8632e' : '#2a4fb8', g.tetes === 6 ? 74 : 62) + trait([124, p[1]], [300, p[1]], '#e23d3d', 2.5, TIR);
    },
    ombre: function (g, p, o) {
      var h = '<rect width="400" height="300" fill="#3a3f66"/><rect y="' + g.sol + '" width="400" height="' + (300 - g.sol) + '" fill="#c9b28a"/>', bout = [g.L[0] + (g.x - g.L[0]) * (g.sol - g.L[1]) / (g.yt - g.L[1]), g.sol];
      h += trait([g.L[0], g.sol], g.L, '#20233f', 5) + trait([g.x, g.sol + 5], [p[0], g.sol + 5], E, 9);
      if (o.fini) h += trait(g.L, bout, '#ffe98a', 3); else if (o.aide > 1) h += trait(g.L, mil(g.L, bout, 0.78), '#ffe98a', 3, TIR);
      return h + poteau(g.x, g.yt, g.sol, '#e8a35a') + lampion(g.L);
    },
    soleil: function (g, p, o) {
      function mx(x) { return g.mir ? 400 - x : x; } var S = 250, x1 = 60, x2 = 230, h = ciel(S, '#e9d3a0'), m = Math.abs(p[0] - mx(x2)) / 10;
      h += trait([mx(x1), S + 5], [mx(x1 + g.s1), S + 5], E, 8) + trait([mx(x2), S + 5], [p[0], S + 5], E, 8);
      h += trait([mx(x1 - g.s1 * 0.3), S - g.h1 * 1.3], [mx(x1 + g.s1), S], '#f58a1f', 3, TIR);
      if (o.fini || o.aide > 1) h += trait([mx(x2 - g.s1 * 0.3), S - g.h2 - g.h1 * 0.3], [o.fini ? mx(x2 + g.h2 * g.s1 / g.h1) : mx(x2 + g.h2 * g.s1 / g.h1 * 0.75), o.fini ? S : S - g.h2 * 0.25], '#f58a1f', 3, o.fini ? '' : TIR);
      h += poteau(mx(x1), S - g.h1, S) + poteau(mx(x2), S - g.h2, S, '#c9702e');
      return h + dit(mx(x1 - 30), S - g.h1 / 2, g.h1 / 10 + ' m', 17) + dit(mx(x1 + g.s1 / 2), S + 38, g.s1 / 10 + ' m', 17) + dit(mx(x2 - 26), S - g.h2 / 2, g.h2 / 10 + ' m', 17) + dit(mx(x2 + Math.max(18, m * 5)), S + 38, String(f1(m)).replace('.', ',') + ' m', 17, '#c2372d');
    },
    tiers: function (g, p, o) {
      var H = g.quoi === 'horizon' ? p[1] : 200, h = '<rect width="400" height="300" fill="#ffd9a0"/><circle cx="320" cy="' + (H - 30) + '" r="22" fill="#ff9d5c"/><rect y="' + H + '" width="400" height="' + (300 - H) + '" fill="#2f86b8"/>' + trait([0, H], [400, H], '#1d5f88', 2);
      if (g.quoi === 'horizon') h += '<path d="M95 ' + (H + 12) + 'h60l-12 16h-38z" fill="#8a5a36" stroke="' + E + '" stroke-width="2"/><path d="M122 ' + (H + 10) + 'v-62l28 52z" fill="#fff" stroke="' + E + '" stroke-width="2"/>';
      if (o.aide || o.fini) h += [100, 200].map(function (y) { return trait([0, y], [400, y], '#fff', 2.5, ' stroke-dasharray="7 9"'); }).join('') + (g.quoi === 'sujet' || o.fini ? [133.3, 266.7].map(function (x) { return trait([x, 0], [x, 300], '#fff', 2.5, ' stroke-dasharray="7 9"'); }).join('') : '');
      if (g.quoi === 'sujet') h += '<g transform="translate(' + p[0] + ' ' + p[1] + ')"><path d="M-10 20l-4-8M10 20l4-8" stroke="' + E + '" stroke-width="2"/><path d="M0-34c-22 0-30 16-26 30 4 10 14 14 18 18h16c4-4 14-8 18-18 4-14-4-30-26-30z" fill="#e23d3d" stroke="' + E + '" stroke-width="2.5"/><path d="M0-34c-9 10-9 34-5 48h10c4-14 4-38-5-48z" fill="#ffd92e"/><rect x="-9" y="22" width="18" height="13" rx="2" fill="#8a5a36" stroke="' + E + '" stroke-width="2"/></g>';
      return h;
    }
  };
  // les zones à toucher : [x, y] ; le rayon du doigt est de 24
  var BOULE = { lumiere: [138, 82], demi: [186, 128], propre: [232, 170], reflet: [204, 216], portee: [322, 247] };
  var SCENES = {
    boule: function (g) {
      function mx(x) { return g.mir ? 400 - x : x; }
      return '<defs><radialGradient id="vb" cx="' + (g.mir ? 0.7 : 0.3) + '" cy=".25" r=".85"><stop offset="0" stop-color="#ffe2bd"/><stop offset=".35" stop-color="#e89a4e"/><stop offset=".72" stop-color="#7a3f1c"/><stop offset="1" stop-color="#b56a35"/></radialGradient></defs><rect width="400" height="300" fill="#46507a"/><rect y="212" width="400" height="88" fill="#c9b28a"/>' +
        '<ellipse cx="' + mx(275) + '" cy="247" rx="100" ry="20" fill="#5a4a38"/><circle cx="' + mx(180) + '" cy="145" r="100" fill="url(#vb)"/><path d="M' + mx(150) + ' 238Q' + mx(205) + ' 247 ' + mx(240) + ' 216" fill="none" stroke="#e8a873" stroke-width="8" stroke-linecap="round" opacity=".75"/>' + lampion([mx(38), 36]);
    },
    monts: function (g) {
      var T = [['#2c5a3a', '#1d3f28'], ['#4f7d73', '#406a62'], ['#8cabb8', '#7f9fae'], ['#c0d3e0', '#b5cad9']];
      return g.ordre.map(function (d, k) {
        var x = k % 2 * 200, y = (k > 1 ? 1 : 0) * 150, h = '<g transform="translate(' + x + ' ' + y + ')"><rect width="200" height="150" fill="#dfeef7"/><path d="M0 130L38 62 62 88 108 26 148 84 166 66 200 118V150H0Z" fill="' + T[d][0] + '"/><path d="M108 26L148 84 166 66 200 118V150H120L96 96Z" fill="' + T[d][1] + '"/>', i;
        if (d < 2) for (i = 0; i < 9; i++) h += '<path d="M' + (12 + i * 22) + ' ' + (d ? 143 : 147) + 'l' + (d ? 4 : 8) + '-' + (d ? 13 : 28) + ' ' + (d ? 4 : 8) + ' ' + (d ? 13 : 28) + 'z" fill="' + (d ? '#33584f' : '#12301c') + '"/>';
        return h + '</g>';
      }).join('') + '<path d="M200 0V300M0 150H400" stroke="#fff" stroke-width="6"/>';
    }
  };
  function points(def) {      // les endroits à toucher, dans l'ordre du dessin
    if (def.plan === 'boule') return ['lumiere', 'demi', 'propre', 'reflet', 'portee'].map(function (z) { return { z: z, x: def.g.mir ? 400 - BOULE[z][0] : BOULE[z][0], y: BOULE[z][1] }; });
    return def.g.ordre.map(function (d, k) { return { z: String(d), x: 100 + k % 2 * 200, y: 60 + (k > 1 ? 150 : 0) }; });
  }
  function zone(def, x, y) {      // ce qu'il y a sous le doigt, ou null
    if (def.plan === 'monts') return String(def.g.ordre[(x > 200 ? 1 : 0) + (y > 150 ? 2 : 0)]);
    if (def.g.mir) x = 400 - x;
    if (Math.hypot(x - 180, y - 145) > 102) return Math.hypot((x - 275) / 110, (y - 247) / 28) <= 1 ? 'portee' : null;
    return ['lumiere', 'demi', 'propre', 'reflet'].sort(function (a, b) { return Math.hypot(x - BOULE[a][0], y - BOULE[a][1]) - Math.hypot(x - BOULE[b][0], y - BOULE[b][1]); })[0];
  }
  var OPTIONS = {
    boite: function (v) {      // v : 1 sous les yeux, 0 à leur hauteur, -1 au-dessus ; le point de fuite est en [128, 80]
      var V = [128, 80], cy = 80 + v * 40, c = [[26, cy - 27], [80, cy - 27], [80, cy + 27], [26, cy + 27]], d = c.map(function (p) { return mil(p, V, 0.42); }), S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round"';
      return '<rect width="160" height="160" fill="#eaf4fb"/>' + pol([c[1], d[1], d[2], c[2]], '#b9793f', S) + (v > 0 ? pol([c[0], c[1], d[1], d[0]], '#ffdca8', S) : v < 0 ? pol([c[3], c[2], d[2], d[3]], '#7d4a22', S) : '') + pol(c, '#e8a35a', S);
    },
    silhouette: function (t) { var H = 140, m = 10 + H / t; return '<rect width="160" height="160" fill="#fffdf6"/>' + homme(80, 10, 150, m, 10 + H * { 8: 0.5, 6: 0.55, 4: 0.64 }[t], '#7a6fa8', { 8: 36, 6: 44, 4: 52 }[t]); }
  };
  // les faces visibles d'un bloc : leur normale, et ce que la lumière en fait (0 clair, 1 moyen, 2 foncé)
  var FACES = [{ n: 'dessus', v: [0, 1, 0], p: [[0, -90], [90, -45], [0, 0], [-90, -45]] }, { n: 'gauche', v: [-0.7071, 0, 0.7071], p: [[-90, -45], [0, 0], [0, 95], [-90, 50]] }, { n: 'droite', v: [0.7071, 0, 0.7071], p: [[90, -45], [0, 0], [0, 95], [90, 50]] }];
  function eclat(L, v) { return L[0] * v[0] + L[1] * v[1] + L[2] * v[2]; }
  function valeur(L, i) { var e = FACES.map(function (f) { return eclat(L, f.v); }); return e.filter(function (x) { return x > e[i] + 1e-9; }).length; }
  function lampeDe(L) { return [L[0] < 0 ? 36 : 364, L[1] > 0.5 ? 34 : 92]; }
  // un croisement de la grille à recopier : droite, ou de plus en plus large vers le bas
  function croisement(def, i, j) { return def.grille === 'droite' ? [30 + i * 43, 26 + j * 43] : [205 + (i - 2.5) * (45 + 5 * j), 26 + j * 50]; }
  function ecart(def, p) { return Math.min.apply(null, def.bons.map(function (b) { return Math.hypot(def.axe === 'y' ? 0 : p[0] - b[0], def.axe === 'x' ? 0 : p[1] - b[1]); })); }
  function S(d) { return '<svg viewBox="0 0 40 40" aria-hidden="true">' + d + '</svg>'; }
  var ICONES = {
    fuite: S('<path d="M2 4h36v32H2z" fill="#e6bd90"/><path d="M2 36l18-17 18 17z" fill="#b98455"/><path d="M2 4l18 15L38 4M2 36l18-17 18 17" fill="none" stroke="#2b2540" stroke-width="2"/><circle cx="20" cy="19" r="3.4" fill="#e23d3d"/>'),
    oeil: S('<path d="M2 20Q20 4 38 20 20 36 2 20z" fill="#fff" stroke="#2b2540" stroke-width="2.6"/><circle cx="20" cy="20" r="7" fill="#2a4fb8"/><circle cx="20" cy="20" r="3" fill="#2b2540"/><path d="M0 20h6M34 20h6" stroke="#e23d3d" stroke-width="2.6"/>'),
    corps: S('<circle cx="24" cy="6.5" r="4.5" fill="#f3cba4"/><path d="M18 12h12l-2 11h-8z" fill="#2a4fb8"/><path d="M20 23h8v14h-3l-1-9-1 9h-3z" fill="#3f4a78"/><path d="M6 2v35M6 2h6M6 11h4M6 20h6M6 29h4M6 37h6" stroke="#2b2540" stroke-width="2"/>'),
    carreau: S('<rect x="3" y="3" width="34" height="34" fill="#fffdf6"/><path d="M3 14h34M3 26h34M14 3v34M26 3v34" stroke="#9aa6c8" stroke-width="1.6"/><path d="M14 26V14l12-11 11 11v12z" fill="#f4b72b" stroke="#2b2540" stroke-width="2"/>'),
    ombre: S('<rect y="29" width="40" height="11" fill="#c9b28a"/><path d="M18 31h17" stroke="#2b2540" stroke-width="4" stroke-linecap="round"/><rect x="15" y="13" width="5" height="18" fill="#e8a35a"/><circle cx="6" cy="6" r="4.5" fill="#ffd92e" stroke="#2b2540" stroke-width="1.6"/><path d="M9 9l25 20" stroke="#f58a1f" stroke-width="1.8" stroke-dasharray="2 3"/>'),
    valeurs: S('<path d="M20 3l15 8-15 8-15-8z" fill="#ffe6bd"/><path d="M5 11l15 8v18L5 29z" fill="#d08a45"/><path d="M35 11l-15 8v18l15-8z" fill="#5f3417"/>'),
    tiers: S('<rect x="2" y="5" width="36" height="30" fill="#ffd9a0"/><rect x="2" y="25" width="36" height="10" fill="#2f86b8"/><path d="M14 5v30M26 5v30M2 15h36M2 25h36" stroke="#fff" stroke-width="1.6"/><circle cx="26" cy="15" r="4" fill="#e23d3d"/>')
  };

  var avant = D.serie; D.serie = function (age, n) { return String(age) === '9' ? neuf(n || 0) : avant(age, n); };
  D.G = { PLANS: PLANS, SCENES: SCENES, OPTIONS: OPTIONS, FACES: FACES, ICONES: ICONES, points: points, zone: zone, valeur: valeur, eclat: eclat, lampe: lampeDe, croisement: croisement, ecart: ecart };
  if (node) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
