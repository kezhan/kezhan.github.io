// Le château fort — les six marches : ★ pour qui ne lit pas, puis de 1 à 5. L'enfant voit ★ 1 2 3 4 5 ; dans le code, ce sont 4, 6, 7, 8, 9 et 11.
// Chaque mission garde sa place d'origine dans la sauvegarde (cle : [liste, rang]) : ce qui est déjà réussi le reste, même quand la mission change de marche.
import { MISSIONS as ANCIENNES } from './donnees.js';
import { M9 } from './donnees9.js';
import { NEUVES as N } from './donnees-neuves.js';

const D = { 4: [...ANCIENNES[4], N.avant], 6: [N.garde, N.farine, N.mots, N.haut], 7: [...ANCIENNES[7], N.fleches, N.repas], 9: M9, 11: [N.avis] };
for (const k in D) D[k].forEach((m, i) => { m.cle = [+k, i]; });
const de = (k, ...l) => l.map(i => D[k][i]);
export const SERIES = [4, 6, 7, 8, 9, 11];
export const MISSIONS = {
  4: D[4],
  6: D[6],
  7: de(7, 0, 2, 3, 8),                          // la visite, les gens, le chantier, les flèches
  8: de(7, 1, 4, 5, 6, 9),                       // à quoi ça sert, la vie, la défense, de la motte au château, le repas
  9: [...de(7, 7), ...de(9, 0, 1, 5, 7)],        // le défi, le plan, le tour et la surface, le siège, pourquoi les châteaux changent
  11: [...de(9, 2, 3, 4, 6), ...D[11]]           // la corde, l'échelle, le chantier en chiffres, le trébuchet, deux avis
};
/** La marche où l'enfant commence : la porte touchée (4 ou 7), son niveau (0 sans joueur), et ce qui est déjà fini. */
export function marche0(porte, niveau, finie) {
  let a = porte === 4 ? 4 : !niveau ? 7 : niveau >= 10.5 ? 11 : niveau >= 9 ? 9 : niveau >= 8 ? 8 : niveau >= 7 ? 7 : 6;
  if (a === 4 && niveau < 5) return 4;
  while (a !== 11 && finie(a)) a = SERIES[SERIES.indexOf(a) + 1];
  return finie(a) ? (porte === 4 ? 4 : 11) : a;
}
