// Les vitesses de « C'est rapide comment ? », en km/h, et les petits calculs qui vont avec. Sources : outils-jeux/sources.md, « Sentir les nombres ». Contrôle : node jeu-aeroport/verifier-vitesse.js
export const VITESSES = [
  ['escargot', 'L’escargot', 0.05, '#8a6d4b'], ['pied', 'À pied', 5, '#2f8f4a'], ['velo', 'Le vélo', 15, '#1c8fa8'], ['guepard', 'Le guépard', 110, '#d98a1f'], ['voiture', 'Sur l’autoroute', 130, '#c93a27'], ['tgv', 'Le TGV', 320, '#5a55b8'],
  ['avion', 'L’avion', 900, '#1c5fa8'], ['son', 'Le son', 1235, '#8d4fae'], ['sol', 'Le sol, à l’équateur', 1670, '#3f7d3a'], ['iss', 'La station spatiale', 27600, '#54616f'], ['terre', 'La Terre autour du Soleil', 107000, '#2b7fd0'], ['lumiere', 'La lumière', 1079252849, '#e0a100']];
export const kmh = id => VITESSES.find(v => v[0] === id)[2];
export const DECOLLE = 270, EQUATEUR = kmh('sol'), CHEMIN = 900, TRAIN = 300, SAUT = 0.5;
export const parSeconde = v => v / 3.6;                                  // des km/h aux mètres par seconde
export const solA = lat => EQUATEUR * Math.cos(lat * Math.PI / 180);     // la vitesse du sol qui tourne : plus on monte vers le pôle, plus le cercle est petit
export const egalite = v => Math.acos(Math.min(1, v / EQUATEUR)) * 180 / Math.PI;      // la latitude où le sol va juste à cette vitesse
export const heureSoleil = (angle) => ((12 + angle * 12 / Math.PI) % 24 + 24) % 24;    // 0 : face au Soleil, il est midi ; en tournant vers l'est, l'après-midi arrive
export const LIEUX = [[0, 'Vers l’équateur'], [15, 'Vers Dakar'], [30, 'Vers Le Caire'], [42, 'Vers Rome'], [50, 'Vers Luxembourg'], [56, 'Vers Édimbourg'], [64, 'Vers Reykjavik'], [70, 'Vers Tromsø'], [80, 'Près du pôle Nord']];
export const lieu = lat => LIEUX.reduce((a, b) => Math.abs(b[0] - lat) < Math.abs(a[0] - lat) ? b : a)[1];
