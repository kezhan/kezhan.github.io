// Le jardin des énigmes : la liste des parterres de chaque âge, du plus simple au plus corsé. Chaque parterre dit quel
// casse-tête fabriquer et avec quels réglages ; « manches » = combien il faut en réussir pour fleurir le parterre.
(function (racine) {
  'use strict';
  var N = {};
  N[4] = [
    { type: 'grille', nom: 'Les trois amis', spec: { n: 3, rw: 0, rh: 0 }, trous: 3, tech: 1, jetons: 'animaux', manches: 2 },
    { type: 'tableau', nom: 'Formes et couleurs', lignes: 2, colonnes: 3, trous: 3, leurres: 2, manches: 2 },
    { type: 'laby', nom: 'La carotte du lapin', w: 5, h: 4, min: 7 },
    { type: 'maisons', nom: 'Qui habite où ?', n: 3, forme: ['oui', 'oui'], manches: 2 },
    { type: 'grille', nom: 'Le parterre de fleurs', spec: { n: 3, rw: 0, rh: 0 }, trous: 4, tech: 1, jetons: 'fleurs', manches: 2 },
    { type: 'tableau', nom: 'Le grand tableau', lignes: 3, colonnes: 3, trous: 4, leurres: 2 },
    { type: 'laby', nom: 'Le chemin des haies', w: 6, h: 5, min: 10 },
    { type: 'maisons', nom: 'Les voisins', n: 3, forme: ['oui', 'non'], manches: 2 },
    { type: 'grille', nom: 'Les quatre amis', spec: { n: 4, rw: 0, rh: 0 }, trous: 5, tech: 1, jetons: 'animaux' },
    { type: 'tableau', nom: 'Le tableau du jardinier', lignes: 3, colonnes: 4, trous: 5, leurres: 1 },
    { type: 'laby', nom: 'Le grand labyrinthe', w: 7, h: 5, min: 13 },
    { type: 'grille', nom: 'Défi : le grand parterre', spec: { n: 4, rw: 0, rh: 0 }, trous: 6, tech: 2, facile: true, jetons: 'fleurs' }
  ];
  N[7] = [
    { type: 'grille', nom: 'Les quatre carrés', spec: { n: 4, rw: 2, rh: 2 }, trous: 8, tech: 2, jetons: 'animaux' },
    { type: 'formes', nom: 'La suite des dalles', manches: 3, reglages: [
      { attrs: { f: 4, c: 4 }, periodes: [2, 3], longueur: 8, trou: 'fin' },
      { attrs: { f: 4, c: 4 }, periodes: [2, 3], longueur: 9, trou: 'milieu' },
      { attrs: { f: 4, c: 4, t: 2 }, periodes: [2, 3, 2], longueur: 9, trou: 'milieu', choix: 6 }] },
    { type: 'pesees', nom: 'Les deux pesées', manches: 3, reglages: [{ question: 'lourd' }, { question: 'leger' }, { question: 'ordre' }] },
    { type: 'deduction', nom: 'La rue des trois maisons', n: 3, types: ['oui', 'non', 'voisin', 'gauche', 'bout'], min: 2, max: 4, maxOui: 1, manches: 2 },
    { type: 'laby', nom: 'La clé du portillon', w: 8, h: 6, cles: 1, min: 14 },
    { type: 'grille', nom: 'Le carré de fleurs', spec: { n: 4, rw: 0, rh: 0 }, trous: 10, tech: 3, jetons: 'fleurs' },
    { type: 'nombres', nom: 'Les pas japonais', manches: 3, reglages: [
      { regles: ['plus', 'moins'], longueur: 6, trou: 'fin', max: 99 },
      { regles: ['croit', 'fois'], longueur: 6, trou: 'fin', max: 99 },
      { regles: ['alterne', 'somme', 'croit'], longueur: 7, trou: 'milieu', max: 99 }] },
    { type: 'grille', nom: 'Le potager aux six rangs', spec: { n: 6, rw: 3, rh: 2 }, trous: 16, tech: 2, jetons: 'animaux' },
    { type: 'deduction', nom: 'La rue des quatre maisons', n: 4, types: ['oui', 'non', 'voisin', 'gauche', 'bout', 'pasbout'], min: 3, max: 5, maxOui: 1, varie: 3 },
    { type: 'laby', nom: 'Les deux portillons', w: 9, h: 6, cles: 2, min: 16 },
    { type: 'matrice', nom: 'Le carré mystère', manches: 2, reglages: [{ trou: 'coin', modes: ['lig', 'col', 'dia'] }, { trou: 'hasard' }] },
    { type: 'balance', nom: 'Défi : la pomme d’or', manches: 2, reglages: [{ n: 3, pesees: 1 }, { n: 9, pesees: 2 }] },
    { type: 'deduction', nom: 'Défi : l’enquête du jardinier', n: 4, types: ['non', 'voisin', 'pasvoisin', 'gauche', 'avant', 'bout', 'pasbout'], min: 4, max: 6, maxOui: 0, varie: 3 },
    { type: 'grille', nom: 'Défi : le grand potager', spec: { n: 6, rw: 3, rh: 2 }, trous: 21, tech: 3, jetons: 'animaux' }
  ];
  // les grandes énigmes, de 9 à 12 ans : elles prolongent la liste des 7 ans, pour un joueur dont l'âge (ou les réussites) s'y prête
  N.grands = [
    { type: 'grille', nom: 'Le carré de cinq', spec: { n: 5, rw: 0, rh: 0 }, trous: 15, tech: 3, jetons: 'animaux' },
    { type: 'nombres', nom: 'Les grands pas', manches: 3, reglages: [
      { regles: ['fois', 'croit'], longueur: 6, trou: 'milieu', max: 999, grand: true },
      { regles: ['affine'], longueur: 6, trou: 'fin', max: 999, grand: true },
      { regles: ['affine', 'somme'], longueur: 7, trou: 'milieu', max: 999, grand: true }] },
    { type: 'pesees', nom: 'Les quatre fruits', manches: 2, reglages: [{ question: 'ordre', n: 4, pesees: 3 }] },
    { type: 'deduction', nom: 'La rue sans numéros', n: 4, types: ['voisin', 'pasvoisin', 'gauche', 'avant', 'pasbout'], min: 3, max: 5, maxOui: 0, varie: 3, manches: 2 },
    { type: 'matrice', nom: 'Le carré qui tourne', manches: 3, reglages: [{ trou: 'hasard', modes: ['dia', 'dib'] }] },
    { type: 'laby', nom: 'Le labyrinthe du château', w: 10, h: 7, cles: 2, min: 24 },
    { type: 'formes', nom: 'La suite emmêlée', manches: 3, reglages: [
      { attrs: { f: 4, c: 4 }, periodes: [3, 4], longueur: 10, trou: 'milieu', choix: 6 },
      { attrs: { f: 4, c: 4, t: 2 }, periodes: [3, 4, 2], longueur: 10, trou: 'milieu', choix: 6 }] },
    { type: 'balance', nom: 'La pépite bien cachée', manches: 2, reglages: [{ n: 8, pesees: 2 }, { n: 12, pesees: 3 }] },
    { type: 'deduction', nom: 'La rue des cinq maisons', n: 5, types: ['non', 'voisin', 'pasvoisin', 'gauche', 'avant', 'bout', 'pasbout'], min: 4, max: 6, maxOui: 0, varie: 3 },
    { type: 'grille', nom: 'Défi : le potager du maître', spec: { n: 6, rw: 3, rh: 2 }, trous: 24, tech: 3, jetons: 'animaux' }
  ];
  // l'âge habituel de chaque parterre : choisit le départ d'un joueur sur le plan
  N.ages = { 4: [3, 3.3, 3.7, 4.1, 4.3, 4.5, 4.7, 4.9, 5.1, 5.3, 5.6, 5.9],
    7: [6.2, 6.5, 6.7, 6.9, 7, 7.1, 7.25, 7.4, 7.5, 7.6, 7.7, 7.85, 8, 8.4, 9.2, 9.5, 9.8, 10, 10.2, 10.5, 10.8, 11.1, 11.4, 11.7] };
  // à trois ans : le même parterre, en tout petit et en une seule manche
  N.petit = function (niv) {
    var r = { type: niv.type, nom: niv.nom };
    if (niv.type === 'grille') { r.spec = { n: 3, rw: 0, rh: 0 }; r.trous = 2; r.tech = 1; r.jetons = niv.jetons; }
    if (niv.type === 'tableau') { r.lignes = 2; r.colonnes = 2; r.trous = 2; r.leurres = 0; }
    if (niv.type === 'laby') { r.w = 4; r.h = 3; r.min = 5; }
    if (niv.type === 'maisons') { r.n = 2; r.forme = ['oui']; }
    return r;
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = N; else racine.Niveaux = N;
})(typeof window !== 'undefined' ? window : this);
