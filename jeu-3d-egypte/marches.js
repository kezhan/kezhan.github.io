// Les secrets de la pyramide — les six marches : ★ pour qui ne lit pas, puis de 1 à 5. L'enfant voit ★ 1 2 3 4 5 ; dans le code, ce sont 4, 6, 7, 8, 9 et 11.
// Chaque mission garde sa place d'origine dans la sauvegarde (cle : [liste, rang]) : ce qui est déjà réussi le reste, même quand la mission change de marche.
import { MISSIONS as ANCIENNES } from './missions.js';
import { M9 } from './missions9.js';
import { NEUVES } from './missions-neuves.js';

const D = { 4: [...ANCIENNES[4], NEUVES.avant], 6: [NEUVES.blocs, NEUVES.partage, NEUVES.signes, NEUVES.mots], 7: ANCIENNES[7], 9: M9, 11: [NEUVES.avis] };
for (const k in D) D[k].forEach((m, i) => { m.cle = [+k, i]; });
const de = (k, ...l) => l.map(i => D[k][i]);
export const SERIES = [4, 6, 7, 8, 9, 11];
export const MISSIONS = {
  4: D[4],
  6: D[6],
  7: de(7, 2, 5, 6, 8),                                      // tirer les blocs, le prénom, les dieux, la fouille
  8: de(7, 0, 1, 3, 4, 9),                                   // la crue, le cœur de la pyramide, les bâtisseurs, compter, le labyrinthe du scribe
  9: [...de(7, 7), ...de(9, 0, 1, 2, 7)],                    // la pierre de Rosette, le million, les échanges, doubler, le temps
  11: [...de(9, 3, 4, 5, 6), ...D[11]]                       // les pains, mesurer, l'ombre, vingt ans, deux avis
};
/** La marche où l'enfant commence : la porte touchée (4 ou 7), son niveau (0 sans joueur), et ce qui est déjà fini. */
export function marche0(porte, niveau, finie) {
  let a = porte === 4 ? 4 : !niveau ? 7 : niveau >= 10.5 ? 11 : niveau >= 9 ? 9 : niveau >= 8 ? 8 : niveau >= 7 ? 7 : 6;
  if (a === 4 && niveau < 5) return 4;
  while (a !== 11 && finie(a)) a = SERIES[SERIES.indexOf(a) + 1];
  return finie(a) ? (porte === 4 ? 4 : 11) : a;
}
