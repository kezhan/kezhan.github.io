/* Where the money of the city comes from, and what one can do with it (ticket K51). Rules only, no screen: sous-cartes.js draws them.
 * One purse, the one of garderobe.js: M.bourse { n: in the purse, e: earned, s: spent, t: set aside in the jar }, in hundredths of a curio. Nothing here is real money, nothing is bought with real money.
 * Children have pocket money: it comes from what they learn (the points of the games, at the bank) and from what a parent confirmed they did for real. Adults (18 and over) have a wage besides.
 * The figures of the game (wage, share for the common box, prices of the stand) are invented, and the game says so. A real first pay, when shown, is the one of journees.js, with its source.
 * M.sous { rec: sales of the stand, cout: what the stand cost, fois: stands held, j: [day, stands that day], sal: wages received, imp: put in the common box, depuis: { job: day hired }, paye: day of the last pay, n: pays received } */
const { min, max, floor, round, ceil } = Math;
export const CURIO = 100, DEPART = 3000, JOURNEE = 1000, ADULTE = 18;
export const jourDe = t => floor((t === undefined ? Date.now() : t) / 864e5);
export const etat = M => { const s = M.sous || (M.sous = {}); ['rec', 'cout', 'fois', 'sal', 'imp', 'n'].forEach(k => { s[k] = max(0, +s[k] || 0); }); if (!s.depuis || typeof s.depuis !== 'object') s.depuis = {}; if (!Array.isArray(s.j)) s.j = [0, 0]; return s; };

/* Where it came from and where it went. b: the purse ; faits: what was done in the city ; pts: { jeux, vrai, parents, retraits } the points of the player's book (joueurs.js), or null without a player.
 * → { vient: [[id, hundredths]], va: [[id, hundredths]] }, only the lines that are not empty. */
export function comptes(b, faits, s, pts) {
  const travail = Object.keys(faits || {}).filter(k => /^trajet-/.test(k)).length * JOURNEE, banque = pts ? pts.retraits * CURIO : 0, depart = min(DEPART, b.e), trouve = max(0, b.e - depart - travail - banque - s.rec - s.sal);
  const vient = [['appris', pts ? pts.jeux * CURIO : 0], ['vrai', pts ? pts.vrai * CURIO : 0], ['parents', pts ? pts.parents * CURIO : 0], ['trouve', trouve], ['travail', min(travail, max(0, b.e - depart))], ['stand', s.rec], ['salaire', s.sal], ['depart', depart]];
  const va = [['achats', max(0, b.s - s.cout)], ['citrons', s.cout], ['tirelire', b.t || 0], ['poche', b.n], ['banque', pts ? pts.solde * CURIO : 0]];
  return { vient: vient.filter(l => l[1] > 0), va: va.filter(l => l[1] > 0) };
}
// the points of a player's book: what was learnt in the games, what was done for real and confirmed, what a parent gave, what went to the purse
export function points(c) {
  const r = { jeux: 0, vrai: 0, parents: 0, retraits: 0, solde: c.solde, par: {} };
  (c.lignes || []).forEach(x => { if (x.annulee || x.q === 'annule') return; if (x.q === 'jeu') { r.jeux += x.p; if (x.j) r.par[x.j] = (r.par[x.j] || 0) + x.p; } else if (x.p > 0 && x.v) r.vrai += x.p; else if (x.p > 0) r.parents += x.p; else if (x.u === 'achat' && /^Retrait/.test(x.m || '')) r.retraits -= x.p; });
  const o = c.report || {}; r.jeux += o.jeu || 0; r.parents += o.plus || 0; return r;
}

/* The jar: what is set aside for something dear. A unit is the coin or the note one moves with the finger. */
export const unite = but => but <= 2000 ? 100 : but <= 5000 ? 500 : 1000;
export function mettre(b, u) { if (b.n < u) return false; b.n -= u; b.t = (b.t || 0) + u; return true; }
export function reprendre(b, u) { u = min(u, b.t || 0); if (!u) return false; b.t -= u; b.n += u; return true; }
export const manque = (b, but) => max(0, but - (b.t || 0));

/* The wage of the adults. A job is held once its day has been done ; it pays more with each game of its places in which the player earned points (joueurs.js): what one knows, not the time spent.
 * A rule of the game, and the game says so. What is due counts by the day and waits: nothing is lost by staying away. */
export const METIERS = { boulangerie: ['pain', 'epicerie'], police: ['mairie', 'route'], pompiers: ['caserne'], hopital: ['docteur', 'pharmacie'], poste: ['poste'], cuisine: ['resto', 'marche'], ecole: ['ecole'], garage: ['route', 'atelier'], jardin: ['parc', 'fleurs'], bus: ['station', 'route'], chantier: ['chantier', 'pont'], ferme: ['marche', 'epicerie'], labo: ['labo', 'decouvertes'], concert: ['musique', 'ecolemusique'], logiciel: ['atelier', 'echecs'], journal: ['biblio', 'cafe'], epicier: ['epicerie', 'banque'] };
export const BASE = 2000, PAR_SAVOIR = 500, SAVOIRS = 8, COMMUNE = 2;      // a month: 20 curios, and 5 more for each thing known, up to 8 ; 2 coins out of 10 go to the common box
export const tenus = faits => Object.keys(METIERS).filter(k => (faits || {})['trajet-' + k]);
export function savoirs(job, LIENS, par) { const l = []; (METIERS[job] || []).forEach(g => Object.keys(LIENS[g] || {}).forEach(d => { if (!l.includes(d)) l.push(d); })); return { sus: l.filter(d => par && par[d] > 0), reste: l.filter(d => !(par && par[d] > 0)) }; }
export const mensuel = n => BASE + PAR_SAVOIR * min(SAVOIRS, max(0, n));
// what is due today: a whole number of curios that shares in ten coins, a day at least the first time
export function du(s, jobs, jour = jourDe()) {
  let c = 0, jours = 0; jobs.forEach(([k, n]) => { const d0 = s.depuis[k] === undefined ? jour - 1 : s.depuis[k], j = max(0, jour - max(d0, s.paye === undefined ? d0 : s.paye)); jours = max(jours, j); c += mensuel(n) * j / 30; });
  return { jours, brut: c > 0 ? max(1000, round(c / 1000) * 1000) : 0 };
}
export function fiche(brut) { const part = brut / 10, commune = part * COMMUNE; return { brut, part, commune, net: brut - commune }; }
export const PAYE = ['ecole', 'hopital', 'route', 'pompiers', 'parc', 'bus'];      // what the common box pays for, one shown each time

/* The lemonade stand. A lemon costs a curio and gives two glasses. The weather is known before one buys, and so are the passers-by: each carries the most he would pay.
 * Nothing is drawn by lot: the risk is the number of lemons and the price, both chosen. jour(k, niv) is never the same two times running. */
export const CITRON = 100, VERRES = 2, PLACE = 200, PAR_JOUR = 3;
const FOULE = { soleil: [2, 1, 3, 2, 3, 4, 3, 5], nuage: [2, 3, 1, 3, 4, 2], pluie: [3, 2, 4] };
export const TEMPS = ['soleil', 'nuage', 'pluie'];
export function jour(k, niv) {
  const temps = TEMPS[k % 3], d = floor(k / 3) % 3, haut = niv < 1 ? 3 : 5;
  const gens = FOULE[temps].map((v, i) => { let x = min(haut, max(1, v + ((i + d) % 3 === 0 ? d - 1 : 0))); if (niv > 1 && (i + d) % 2) x += .5; return round(x * 100); });
  return { temps, gens, place: niv > 1 ? PLACE : 0, prix: niv < 1 ? [100, 200, 300] : niv < 2 ? [100, 200, 300, 400, 500] : [50, 100, 150, 200, 250, 300, 350, 400, 450, 500, 550], citrons: ceil(gens.length / VERRES) + 2 };
}
// in the order of the queue: who buys, who finds it too dear, who comes too late
export function vendre(gens, prix, verres) { const r = { vendus: 0, recette: 0, chers: 0, tard: 0, qui: [] }; gens.forEach(m => { if (m < prix) { r.chers++; r.qui.push('cher'); } else if (r.vendus >= verres) { r.tard++; r.qui.push('tard'); } else { r.vendus++; r.recette += prix; r.qui.push('oui'); } }); return r; }
export function bilan(J, citrons, prix, avance) {
  const verres = citrons * VERRES, v = vendre(J.gens, prix, verres), frais = citrons * CITRON + J.place, cout = avance ? min(frais, v.recette) : frais;
  return { ...v, verres, restes: verres - v.vendus, cout, frais, gain: v.recette - cout, mot: !citrons ? 'rien' : verres - v.vendus > 1 && v.chers ? 'cher' : verres - v.vendus > 1 ? 'trop' : v.tard ? 'peu' : v.recette - cout < 0 ? 'perte' : 'bien' };
}
// the best one could do that day: the robot checks that thinking pays, and that a loss is possible
export function meilleur(J) { let b = null; for (let c = 0; c <= J.citrons; c++) J.prix.forEach(p => { const r = bilan(J, c, p); if (!b || r.gain > b.gain) b = { ...r, citrons: c, prix: p }; }); return b; }
// the purse after a stand: sales come in, lemons go out ; never below what one had before the lemons were lent
export function regler(b, s, r, jourJ = jourDe()) { b.n += r.gain; b.e += r.recette; b.s += r.cout; s.rec += r.recette; s.cout += r.cout; s.fois++; if (s.j[0] !== jourJ) s.j = [jourJ, 0]; s.j[1]++; }
export const exercice = (s, jourJ = jourDe()) => s.j[0] === jourJ && s.j[1] >= PAR_JOUR;
export const peutMettre = (b, J) => min(J.citrons, max(0, floor((b.n - J.place) / CITRON)));
