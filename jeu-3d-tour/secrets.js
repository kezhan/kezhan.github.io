/* Les secrets de la tour : les faits, les calculs et les textes, sans aucun dessin (verifier.js les relit dans Node).
 * Repère du monde : 1 = un mètre, y vers le haut ; -z la Seine (nord-ouest), +z le Champ-de-Mars (sud-est), +x la Bourdonnais (nord-est), -x Grenelle (sud-ouest).
 * Sources : outils-jeux/sources.md, « Les secrets de la tour ». */
(function (racine) {
  'use strict';
  var R = Math.PI / 180, S = {};
  S.HAUT = 330; S.ETAGES = [57.63, 115.73, 276.13]; S.PIED = 124.9; S.ENTRE = 74.24;

  /* ---------- le soleil d'un jour de juin à Paris : h, en heures après midi (heure du soleil) ---------- */
  S.soleil = function (h) {
    var lat = 48.86 * R, dec = 23.44 * R, H = h * 15 * R, se = Math.sin(lat) * Math.sin(dec) + Math.cos(lat) * Math.cos(dec) * Math.cos(H), el = Math.asin(se);
    var a = Math.atan2(Math.cos(dec) * Math.sin(H) / Math.cos(el), (se * Math.sin(lat) - Math.sin(dec)) / (Math.cos(el) * Math.cos(lat)));      // du sud vers l'ouest ; l'ombre part donc du nord vers l'est
    return { el: el, ombre: 1 / Math.tan(el), x: Math.cos(a - 45 * R), z: Math.sin(a - 45 * R) };      // ombre : sa longueur pour un mètre ; x, z : où elle va
  };
  S.heure = function (ombre) { var a = 0, b = 6; for (var i = 0; i < 50; i++) { var m = (a + b) / 2; if (S.soleil(m).ombre < ombre) a = m; else b = m; } return a; };

  /* ---------- une charpente tient-elle ? n nœuds, des barres : il faut 2n − 3 barres qui servent toutes (rang de la matrice de rigidité) ---------- */
  S.rang = function (noeuds, barres) {
    var M = barres.map(function (b) { var l = noeuds.map(function () { return [0, 0]; }), p = noeuds[b[0]], q = noeuds[b[1]], dx = p[0] - q[0], dy = p[1] - q[1]; l[b[0]] = [dx, dy]; l[b[1]] = [-dx, -dy]; return [].concat.apply([], l); });
    var r = 0, w = noeuds.length * 2; for (var c = 0; c < w && r < M.length; c++) { var k = r; for (var i = r; i < M.length; i++) if (Math.abs(M[i][c]) > Math.abs(M[k][c])) k = i; if (!M[k] || Math.abs(M[k][c]) < 1e-7) continue; var t = M[r]; M[r] = M[k]; M[k] = t; for (i = r + 1; i < M.length; i++) { var f = M[i][c] / M[r][c]; for (var j = c; j < w; j++) M[i][j] -= f * M[r][j]; } r++; }
    return r;
  };
  S.tient = function (noeuds, barres) { return S.rang(noeuds, barres) === 2 * noeuds.length - 3; };
  function polygone(n) { var l = [], d = Math.PI / 2 + Math.PI / n; for (var i = 0; i < n; i++) l.push([Math.cos(d + i * 2 * Math.PI / n), Math.sin(d + i * 2 * Math.PI / n)]); return { n: l, b: l.map(function (p, i) { return [i, (i + 1) % n]; }) }; }
  // y vers le bas, comme à l'écran ; les deux derniers indices de « sol » sont les nœuds posés par terre
  S.CHARPENTES = [
    { n: [[-1, -1], [1, -1], [1, 1], [-1, 1]], b: [[0, 1], [1, 2], [2, 3], [3, 0]], sol: [2, 3], faut: 1 },
    { n: [[-3, -1], [-1, -1], [1, -1], [3, -1], [3, 1], [1, 1], [-1, 1], [-3, 1]], b: [[0, 1], [1, 2], [2, 3], [3, 4], [4, 5], [5, 6], [6, 7], [7, 0], [1, 6], [2, 5]], sol: [4, 7], faut: 3 },
    (function () { var p = polygone(6); return { n: p.n, b: p.b, sol: [], faut: 3 }; })()];
  (function () { var c = S.CHARPENTES[2], bas = c.n.map(function (p, i) { return [p[1], i]; }).sort(function (a, b) { return b[0] - a[0]; }); c.sol = [bas[0][1], bas[1][1]]; })();

  /* ---------- les 72 noms, côté par côté, comme sur la tour : en capitales et sans accents ---------- */
  S.NOMS = {
    seine: 'SEGUIN LALANDE TRESCA PONCELET BRESSE LAGRANGE BELANGER CUVIER LAPLACE DULONG CHASLES LAVOISIER AMPERE CHEVREUL FLACHAT NAVIER LEGENDRE CHAPTAL'.split(' '),
    grenelle: 'JAMIN|GAY-LUSSAC|FIZEAU|SCHNEIDER|LE CHATELIER|BERTHIER|BARRAL|DE DION|GOUIN|JOUSSELIN|BROCA|BECQUEREL|CORIOLIS|CAIL|TRIGER|GIFFARD|PERRIER|STURM'.split('|'),
    champ: 'CAUCHY|BELGRAND|REGNAULT|FRESNEL|DE PRONY|VICAT|EBELMEN|COULOMB|POINSOT|FOUCAULT|DELAUNAY|MORIN|HAUY|COMBES|THENARD|ARAGO|POISSON|MONGE'.split('|'),
    bourdonnais: 'PETIET|DAGUERRE|WURTZ|LE VERRIER|PERDONNET|DELAMBRE|MALUS|BREGUET|POLONCEAU|DUMAS|CLAPEYRON|BORDA|FOURIER|BICHAT|SAUVAGE|PELOUZE|CARNOT|LAME'.split('|') };
  S.QUI = ['mathématicien', 'ingénieur : l’eau de Paris', 'chimiste et physicien', 'physicien : la lumière', 'ingénieur', 'ingénieur : le ciment', 'chimiste', 'physicien : l’électricité', 'mathématicien', 'physicien : son pendule montre que la Terre tourne', 'astronome', 'ingénieur', 'il a compris les cristaux', 'ingénieur', 'chimiste', 'astronome et physicien', 'mathématicien', 'mathématicien : la géométrie'];

  /* ---------- les trois secrets ---------- */
  S.LISTE = [
    { id: 'ombre', lieu: 'Le bâton', nom: 'Le secret de l’ombre', signe: 'Un bâton tout seul, planté dans l’herbe. Pourquoi ?', bouton: 'Regarder le bâton',
      formule: 'hauteur de la tour ÷ hauteur du bâton = ombre de la tour ÷ ombre du bâton', sert: 'Un arbre, un clocher, un immeuble : tout ce qui a une ombre se mesure sans monter dessus.',
      vrai: 'Essaie dehors : plante un bâton d’un mètre bien droit. Quand son ombre fait un mètre aussi, mesure l’ombre d’un arbre avec un grand.',
      niveaux: [
        { q: 'Le bâton et son ombre sont aussi longs l’un que l’autre. Pour la tour, c’est pareil. L’ombre de la tour mesure 330 mètres. Quelle est la hauteur de la tour ?', choix: [165, 330, 660], bon: 330, unite: 'm',
          aide: 'À cette heure-là, chaque chose est aussi haute que son ombre est longue. L’ombre fait 330 mètres : la tour aussi.',
          histoire: 'On raconte que Thalès, un savant grec, a mesuré ainsi une grande pyramide d’Égypte, il y a environ 2 600 ans. Il a attendu l’heure où une ombre est égale à la chose.' },
        { q: 'Il est plus tôt, le soleil est plus haut. Le bâton de 1 mètre fait une ombre de 50 centimètres. La tour mesure 330 mètres. Quelle est la longueur de son ombre ?', bon: 165, unite: 'm',
          aide: '50 centimètres, c’est la moitié d’un mètre. L’ombre est la moitié de la chose : la moitié de 330, c’est 165.',
          histoire: 'Le soleil éclaire le bâton et la tour avec la même pente. Le petit triangle et le grand ont la même forme : c’est tout le secret.' },
        { q: 'Un bâton de 1,50 mètre fait une ombre de 1,20 mètre. L’ombre de l’arbre mesure 9,60 mètres. Quelle est la hauteur de l’arbre ?', bon: 12, unite: 'm',
          aide: '9,60 ÷ 1,20 = 8 : l’arbre est 8 fois plus grand que le bâton. Alors 8 × 1,50 = 12 mètres.',
          histoire: 'Au collège, cette égalité s’appelle le théorème de Thalès. Tu viens de t’en servir dehors, là où elle est utile.' }] },
    { id: 'triangle', lieu: 'Le cadre qui bouge', nom: 'Le secret du triangle', signe: 'Ce cadre se tord tout seul. La tour, elle, ne se tord pas.', bouton: 'Réparer le cadre',
      formule: 'barres à ajouter = nombre de côtés − 3', sert: 'Les grues, les vélos, les toits et les ponts sont pleins de triangles pour la même raison.',
      vrai: 'Essaie avec des pailles et de la ficelle : un carré s’aplatit, un triangle non.',
      niveaux: [
        { q: 'Pousse le cadre : il se tord. Ajoute une seule barre pour qu’il tienne. Touche deux boulons pour poser une barre.', forme: 0,
          aide: 'Relie deux coins opposés. La barre coupe le carré en deux triangles, et un triangle ne se tord pas.',
          histoire: 'Regarde la tour : du bas jusqu’en haut, ses poutres font des triangles. Et entre les barres, le vent passe.' },
        { q: 'Voici un pont de trois cadres. Fais-le tenir avec le moins de barres possible.', forme: 1,
          aide: 'Chaque carré a besoin de sa diagonale. Trois carrés, trois barres.',
          histoire: 'La tour est faite de 18 038 pièces de fer, tenues par 2 500 000 rivets. Rien de trop : sa charpente pèse 7 300 tonnes.' },
        { q: 'Un hexagone : six côtés. Fais-le tenir avec le moins de barres possible.', forme: 2, puis: { q: 'Triangle : 0 barre. Carré : 1. Six côtés : 3. Et pour une forme à 10 côtés, combien de barres faut-il ajouter ?', bon: 7, unite: 'barres' },
          aide: 'Pars d’un seul boulon et relie-le aux autres : tu découpes tout en triangles. Il faut toujours 3 barres de moins que de côtés : 10 − 3 = 7.',
          histoire: 'Compter les barres avant de construire : c’est ce que font les ingénieurs pour savoir si une charpente tiendra.' }] },
    { id: 'noms', lieu: 'La longue-vue', nom: 'Le secret des noms', signe: 'La longue-vue vise le premier étage. Quelque chose y est écrit en or.', bouton: 'Regarder dedans',
      formule: 'taille vue à 1 mètre = taille vraie ÷ distance en mètres', sert: 'C’est pour cela que la Lune se cache derrière ton pouce.',
      vrai: 'Tends le bras et cache une maison lointaine avec ton pouce. Est-elle plus petite que ton pouce ?',
      niveaux: [
        { q: 'Des noms en lettres d’or ! Glisse pour lire tout ce côté, et touche les noms pour les compter. Combien y en a-t-il ?', choix: [16, 18, 20], bon: 18, unite: 'noms',
          formule: 'nombre en tout = nombre dans un morceau × nombre de morceaux', sert: 'Des fenêtres, des carreaux, des places dans un stade : compte un morceau, puis multiplie.', vrai: 'Essaie : combien de fenêtres sur une façade ? Compte un étage, puis multiplie par le nombre d’étages.',
          aide: 'Touche les noms un par un, de gauche à droite : le numéro s’affiche. Le dernier est MONGE, le numéro 18.',
          histoire: 'Ce sont des savants et des ingénieurs. Gustave Eiffel les a fait écrire tout autour de sa tour pour remercier la science.' },
        { q: 'La tour a quatre côtés, et 18 noms sur chacun. Combien de savants en tout ?', bon: 72, unite: 'noms',
          formule: 'nombre en tout = nombre dans un morceau × nombre de morceaux', sert: 'Des fenêtres, des carreaux, des places dans un stade : compte un morceau, puis multiplie.', vrai: 'Essaie : combien de fenêtres sur une façade ? Compte un étage, puis multiplie par le nombre d’étages.',
          aide: '4 × 18, c’est 4 × 20 moins 4 × 2 : 80 − 8 = 72.',
          histoire: 'Ces 72 savants sont tous des hommes. Sophie Germain, une mathématicienne, n’y était pas. En janvier 2026, Paris a présenté une liste de 72 femmes de science pour écrire aussi leurs noms.' },
        { q: 'Chaque lettre mesure 60 centimètres de haut. Elle est à environ 100 mètres de toi. Sur une vitre à 1 mètre de ton œil, quelle taille aurait-elle ?', bon: 6, unite: 'mm',
          aide: 'La vitre est 100 fois plus près, la lettre y est 100 fois plus petite. 60 centimètres, c’est 600 millimètres : 600 ÷ 100 = 6 millimètres.',
          histoire: 'C’est encore le secret de l’ombre : deux triangles de la même forme, un petit et un grand. Les peintres s’en servent pour dessiner le lointain.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
