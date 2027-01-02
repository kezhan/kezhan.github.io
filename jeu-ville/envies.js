/* What the player spends the curios on, and what it may say. For every player, child or adult.
 * It speaks of purchases, never of what somebody « is »: no label, always the numbers behind a sentence, and the player can say « that's not me ». Nothing leaves the device ; the parents' page shows the same portrait.
 * noter(M, kind, cents, what) keeps the last 300 purchases in M.depenses: [day, kind, cents, what] ; portrait(M, purse, level) → { n, parts: [[kind, cents, share of 100]], mots: [[id, sentence, numbers]], question } or { n, manque } while there are fewer than MIN. */
export const GENRES = { manger: ['Manger', '#e0a254'], habits: ['S’habiller', '#5a7fd6'], bouger: ['Se déplacer', '#4aa3a0'], voyager: ['Voyager', '#7d5bd0'], culture: ['Livres, musique, images', '#c8553d'], jouer: ['Jouer, faire du sport', '#58a65c'], maison: ['Fleurs et petites choses', '#d27aa8'], offrir: ['Offrir', '#d8453b'], reparer: ['Réparer', '#8a6a44'] };
const DE = { pain: 'manger', epicerie: 'manger', fromage: 'manger', chocolat: 'manger', glace: 'manger', resto: 'manger', cafe: 'manger', livres: 'culture', musique: 'culture', galerie: 'culture', jouets: 'jouer', sport: 'jouer', habits: 'habits', chaussures: 'habits', lunettes: 'habits', bijoux: 'habits', coiffeur: 'habits', fleurs: 'maison', pharmacie: 'maison' };
export const genre = K => DE[K] || 'maison', MIN = 5, RECENT = 30;
export const jourDe = t => Math.floor((t === undefined ? Date.now() : t) / 864e5);
export function noter(M, g, c, quoi, jour = jourDe()) { if (!GENRES[g] || !(c > 0)) return; const l = Array.isArray(M.depenses) ? M.depenses : (M.depenses = []); l.push([jour, g, c, quoi || '']); if (l.length > 300) l.splice(0, l.length - 300); }
const lues = M => (Array.isArray(M && M.depenses) ? M.depenses : []).filter(d => Array.isArray(d) && GENRES[d[1]] && d[2] > 0);
function parts(l) { const t = {}, s = l.reduce((a, d) => { t[d[1]] = (t[d[1]] || 0) + d[2]; return a + d[2]; }, 0); return Object.keys(t).map(k => [k, t[k], Math.round(t[k] / s * 100)]).sort((a, b) => b[1] - a[1]); }
export function portrait(M, bourse = 0, n = 2, jour = jourDe()) {
  let l = lues(M).filter(d => jour - d[0] <= RECENT); if (l.length < MIN) l = lues(M).slice(-20); if (l.length < MIN) return { n: l.length, manque: MIN - l.length };
  // one dear journey would hide twenty croissants: the favourite must lead by the number of purchases as well as by the money
  const P = parts(l), fois = {}, objets = {}; l.forEach(d => { fois[d[1]] = (fois[d[1]] || 0) + 1; if (d[3]) objets[d[3]] = (objets[d[3]] || 0) + 1; });
  const mots = [], k = P[0][0], souvent = Object.keys(fois).sort((a, b) => fois[b] - fois[a])[0], somme = l.reduce((a, d) => a + d[2], 0), genres = P.length, noms = Object.keys(objets), rep = noms.sort((a, b) => objets[b] - objets[a])[0];
  if (k === souvent && P[0][2] >= 40) mots.push(['prefere', { k, n: P[0][2] }]); else if (k !== souvent && fois[souvent] >= 3) mots.push(['petits', { k: souvent, n: fois[souvent] }]);
  if (genres >= 4 && P[0][2] < 50) mots.push(['varie', { n: genres }]);
  if ((fois.offrir || 0) >= 2) mots.push(['offre', { n: fois.offrir }]);
  if (bourse > somme) mots.push(['garde', {}]);
  if (rep && objets[rep] >= 3 && objets[rep] / l.length >= .3) mots.push(['fidele', { n: objets[rep] }]); else if (l.length >= 6 && noms.length / l.length >= .85) mots.push(['nouveau', { n: noms.length }]);
  if (l.length >= 12) { const m = l.length >> 1, a = parts(l.slice(0, m))[0], b = parts(l.slice(m))[0]; if (a[0] !== b[0] && a[2] >= 45 && b[2] >= 45) mots.unshift(['change', { k: a[0], j: b[0] }]); }
  if (!mots.length) mots.push(['partage', {}]); return { n: l.length, somme, parts: P, mots: mots.slice(0, n < 1 ? 1 : 3) };
}
// one sentence a finding: for the player [small, big], and the question that goes further
export const MOTS = {
  prefere: ['En ce moment, tu achètes surtout ceci : {k}.', 'En ce moment, {n} curios sur 100 partent ici : {k}.', 'Si c’était deux fois plus cher, en achèterais-tu encore ?'],
  petits: ['Tu reviens souvent ici : {k}.', 'Beaucoup de petits achats ici : {k}, {n} fois. Un petit prix, répété, finit par compter.', 'Combien cela fait-il en un mois ? Et en un an ?'],
  varie: ['Tu goûtes à tout !', 'Tu dépenses pour {n} sortes de choses : tu essaies un peu de tout.', 'Laquelle garderais-tu, s’il n’en restait qu’une ?'],
  offre: ['Tu aimes offrir.', 'Tu as fait {n} cadeaux. Rien ne t’y obligeait.', 'Quel cadeau ne coûte rien du tout ?'],
  garde: ['Tu gardes des curios pour plus tard.', 'Il te reste plus que tu n’as dépensé : tu gardes pour plus tard.', 'Pour quoi les gardes-tu ? Un but rend l’attente plus facile.'],
  fidele: ['Tu reprends souvent la même chose.', 'Tu as repris {n} fois la même chose : quand tu aimes, tu y reviens.', 'Et si tu essayais l’étagère d’à côté, une fois ?'],
  nouveau: ['Tu choisis souvent du nouveau.', 'Presque chaque fois, tu choisis autre chose : la nouveauté t’attire.', 'Qu’aimerais-tu reprendre, parce que c’était vraiment bien ?'],
  change: ['Tes envies ont changé !', 'Tes envies ont changé. Avant : {k}. Maintenant : {j}.', 'Que s’est-il passé entre les deux ?'],
  partage: ['Tu choisis un peu de ceci, un peu de cela.', 'Aucune envie ne gagne nettement : tes choix se partagent.', 'Quel achat te plaît le plus, encore aujourd’hui ?']
};
// journeys: [name, price in cents there and back (rough, from Paris or Luxembourg), how, what one learns there]
export const VOYAGES = {
  londres: ['Londres', 12000, 'En train, en 2 heures et demie environ', 'Le train passe sous la mer pendant près de 40 kilomètres. Au-dessus de ta tête : des bateaux, et des poissons qui ne se doutent de rien.'],
  rome: ['Rome', 15000, 'En avion, en 2 heures environ', 'Le Colisée a presque 2 000 ans. Quand on jette une pièce dans la fontaine de Trevi, on dit qu’on reviendra. Les pièces, elles, servent à aider des gens pauvres.'],
  dakar: ['Dakar', 50000, 'En avion, en 6 heures environ', 'En wolof, merci se dit « jërëjëf ». Au Sénégal, on partage souvent le repas autour d’un seul grand plat : chacun mange devant soi, et on laisse les bons morceaux aux autres.'],
  newyork: ['New York', 55000, 'En avion, en 8 heures environ', 'Quand il est midi à Paris, il est le plus souvent 6 heures du matin à New York. La Terre tourne, et le Soleil ne peut pas être partout.'],
  pekin: ['Pékin', 70000, 'En avion, en 11 heures environ', 'Bonjour se dit « nǐ hǎo » : mot à mot, « toi, bien ». Au nord de la ville, la Grande Muraille suit la crête des montagnes.'],
  tokyo: ['Tokyo', 90000, 'En avion, en 14 heures environ', 'Le Japon compte plus de 14 000 îles. Avant de manger, on dit « itadakimasu » : je reçois. C’est un merci à tous ceux qui ont préparé le repas.']
};

/* ---- More real choices (ticket GR64). Every price here is invented for the game, and the cards say so.
 * choixDe(M) → M.choix { sac: { k visits, r repairs on this bag }, j: [day, tears settled that day], lecons, instrument }. */
export const SAC = { neuf: 2000, ans: 4, tient: 2, fois: 2, reparer: [300, 800, 1500], annees: 8 };      // eight years: two mends then a new bag, or two new bags, end on the same day
export function choixDe(M) { const c = M.choix && typeof M.choix === 'object' ? M.choix : (M.choix = {}); if (!c.sac || typeof c.sac !== 'object') c.sac = { k: 0, r: 0 }; c.sac.k = Math.max(0, +c.sac.k || 0); c.sac.r = Math.max(0, Math.min(SAC.fois, +c.sac.r || 0)); if (!Array.isArray(c.j)) c.j = [0, 0]; c.lecons = Math.max(0, +c.lecons || 0); c.instrument = c.instrument ? 1 : 0; return c; }
// the torn strap of this visit: what mending costs and how long it holds, against a new bag ; the dearest per year of use is not always the new one
export function panne(k, niv, r = 0) { const prix = niv < 1 ? SAC.reparer[0] : SAC.reparer[k % SAC.reparer.length], peut = r < SAC.fois, a = Math.round(prix / SAC.tient), b = Math.round(SAC.neuf / SAC.ans); return { prix, tient: SAC.tient, neuf: SAC.neuf, ans: SAC.ans, peut, parAn: [a, b], moins: !peut || b < a ? 'neuf' : 'reparer' }; }
// the same choice kept up for years: [[year, 'neuf' | 'reparer', cents]] and the total. 'reparer' mends while the fabric allows it, then buys ; r: mends already on the bag of today
export function aLaLongue(annees, prix, mode, r = 0) { const l = []; let t = 0, total = 0; while (t < annees) { if (mode === 'reparer' && r < SAC.fois) { l.push([t, 'reparer', prix]); total += prix; r++; t += SAC.tient; } else { l.push([t, 'neuf', SAC.neuf]); total += SAC.neuf; r = 0; t += SAC.ans; } } return { l, total }; }
export const sacDuJour = (c, jour = jourDe()) => c.j[0] === jour && c.j[1] >= 1;      // one tear a day is paid ; after that one helps at the workshop, without curios
export function reglerSac(c, quoi, jour = jourDe()) { if (quoi === 'reparer') c.sac.r = Math.min(SAC.fois, c.sac.r + 1); else if (quoi === 'neuf') c.sac.r = 0; else return; c.sac.k++; c.j = c.j[0] === jour ? [jour, c.j[1] + 1] : [jour, 1]; }
// a lesson each time, or an instrument once. Five bars, five notes ; the little phrases are made up for the game
export const MUSIQUE = { lecon: 500, instrument: 3000, notes: [262, 294, 330, 392, 440] };
const PHRASES = [[0, 1, 2], [2, 1, 0, 1], [0, 2, 4, 2], [0, 1, 2, 3, 4], [4, 2, 0, 2, 4], [0, 0, 2, 2, 4, 4], [4, 3, 2, 1, 0, 2], [0, 2, 1, 3, 2, 4]];
export const phrase = (k, niv) => { const p = PHRASES[k % PHRASES.length]; return niv < 1 ? p.slice(0, 3) : p; }, autantQue = () => Math.round(MUSIQUE.instrument / MUSIQUE.lecon);

/* ---- Choices that cost nothing (GR64, point 3): what one did in the city without buying anything, counted from the journal of discoveries (each thing once).
 * sansArgent(faits, level) → { n, manque } or { n, parts: [[kind, count, share of 100]], mots: [[id, numbers]] } ; the same care as for the purchases: what was done, never what somebody is. */
export const SANS = { aider: ['Aider quelqu’un', '#d8453b', ['fete-', 'visite-']], soin: ['Prendre soin de la rue', '#58a65c', ['dechet-']], decouvrir: ['Visiter, lire, découvrir', '#7d5bd0', ['epoque-', 'panneau-', 'soiree-', 'train-', 'biblio-', 'enseigne-']], metiers: ['Essayer des métiers', '#5a7fd6', ['trajet-', 'metier-']], ecrire: ['Écrire à quelqu’un', '#e0a254', ['poste-']] };
export function sansArgent(faits, n = 2, metiers = 17) {
  const t = {}, cles = Object.keys(faits && typeof faits === 'object' ? faits : {}).filter(k => faits[k]); let jours = 0; cles.forEach(k => { for (const g in SANS) if (SANS[g][2].some(p => k.startsWith(p))) { t[g] = (t[g] || 0) + 1; break; } if (k.startsWith('trajet-')) jours++; });
  const somme = Object.values(t).reduce((a, b) => a + b, 0); if (somme < MIN) return { n: somme, manque: MIN - somme };
  const P = Object.keys(t).map(k => [k, t[k], Math.round(t[k] / somme * 100)]).sort((a, b) => b[1] - a[1]), mots = [];
  if (P[0][2] >= 40 && (P.length < 2 || P[0][1] > P[1][1])) mots.push(['surtout', { k: P[0][0], n: P[0][1], n2: somme }]);
  if (P.length >= 4) mots.push(['varie', { n: P.length }]);
  if (jours >= 2) mots.push(['metiers', { n: jours, n2: metiers }]);
  if ((t.aider || 0) >= 2 && P[0][0] !== 'aider') mots.push(['aide', { n: t.aider }]);
  if (!mots.length) mots.push(['partage', { n: somme }]); return { n: somme, parts: P, mots: mots.slice(0, n < 1 ? 1 : 3) };
}
export const MOTS_SANS = {
  surtout: ['Sans rien acheter, tu fais surtout ceci : {k}.', 'Sans rien acheter, tu as surtout fait ceci : {k}, {n} fois sur {n2}.', 'Qu’est-ce qui te plaît là-dedans ?'],
  varie: ['Tu essaies plein de choses !', 'Tu as fait {n} sortes de choses sans rien acheter.', 'Laquelle referais-tu demain ?'],
  metiers: ['Tu as essayé des métiers.', 'Tu as essayé {n} métiers sur {n2}, une journée chacun.', 'Lequel aimerais-tu essayer une deuxième journée ?'],
  aide: ['Tu as aidé des gens.', 'Tu as aidé {n} fois quelqu’un qui te le demandait.', 'Et toi, qui t’a aidé dernièrement ?'],
  partage: ['Tu fais un peu de ceci, un peu de cela.', 'Rien ne domine dans ce que tu as fait : {n} choses, de plusieurs sortes.', 'Qu’as-tu préféré, encore aujourd’hui ?']
};
