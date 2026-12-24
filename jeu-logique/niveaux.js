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
  if (typeof module !== 'undefined' && module.exports) module.exports = N; else racine.Niveaux = N;
})(typeof window !== 'undefined' ? window : this);
