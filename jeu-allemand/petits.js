// Guten Tag ! à 3 ans : neuf petites gares, deux caisses à ouvrir, deux images à chaque fois, et tout est dit.
// Les réussites de ces gares sont gardées à part (fait[3]) : à 4 ans, les vraies gares attendent, toutes neuves. Les activités sont celles de donnees.js.
(function (racine) {
  'use strict';
  var A = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Allemand;
  var IMG = [['charger', 'cache'], ['charger', 'cache']];
  A.GARES[3] = [
    { id: 'lisiere', nom: 'La lisière', sujet: 'Salut ! Au revoir !', de: 'Hallo!', fixe: [['hallo', 'tschuess'], ['danke', 'gutenacht']], jeux: [['situation'], ['situation']] },
    { id: 'foret', nom: 'La grande forêt', sujet: 'Le renard et ses amis', de: 'Im Wald', fixe: [['fuchs', 'eule'], ['igel', 'frosch']], jeux: IMG },
    { id: 'village', nom: 'Le village', sujet: 'Quatre couleurs', de: 'Im Dorf', fixe: [['rot', 'blau'], ['gelb', 'gruen']], jeux: [['peindre', 'charger'], ['peindre', 'charger']] },
    { id: 'horloge', nom: 'La grand-place', sujet: 'Un, deux, trois', de: 'Eins, zwei, drei', fixe: [['n1', 'n2'], ['n3']], jeux: [['charger'], ['charger']] },
    { id: 'marche', nom: 'Le marché', sujet: 'De bons fruits', de: 'Auf dem Markt', fixe: [['apfel', 'banane'], ['birne', 'erdbeere']], jeux: IMG },
    { id: 'alpage', nom: 'L’alpage', sujet: 'La vache et ses amis', de: 'Auf der Alm', fixe: [['kuh', 'hund'], ['ente', 'schwein']], jeux: IMG },
    { id: 'sommet', nom: 'La montagne', sujet: 'Le nez, la main, le pied', de: 'Auf dem Berg', fixe: [['nase', 'hand'], ['fuss', 'auge']], jeux: [['charger'], ['charger']] },
    { id: 'viaduc', nom: 'Le grand pont', sujet: 'Les jouets', de: 'Mein Zug', fixe: [['zug', 'ball'], ['boot', 'geschenk']], jeux: IMG },
    { id: 'lac', nom: 'Le lac', sujet: 'La famille', de: 'Meine Familie', fixe: [['mutter', 'vater'], ['baby', 'oma']], jeux: IMG }];
  A.QUESTIONS[3] = [2, 2];
})(typeof window !== 'undefined' ? window : globalThis);
