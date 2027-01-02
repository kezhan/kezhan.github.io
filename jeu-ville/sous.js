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

/* Two other things to sell, each with its own lesson.
 * Portraits: paper costs almost nothing, but the hour is short: three portraits and it is over. The price decides who sits down ; what the hour brought is the price of one's time.
 * portraits(k, niv) gives the same kind of day as jour(): { temps, gens, place, prix, places: how many portraits fit in the hour, papier } */
export const PORTRAITS = 3, PAPIER = 50, MINUTES = 20;
export function portraits(k, niv) { const J = jour(k + 1, niv), haut = J.prix[J.prix.length - 1]; return { ...J, gens: J.gens.map((g, i) => Math.min(haut, g + ((i + k) % 3 === 1 ? 100 : 0))), citrons: 0, places: PORTRAITS, papier: PAPIER }; }
export function bilanPortraits(J, prix) {
  const v = vendre(J.gens, prix, J.places), frais = v.vendus * J.papier + J.place, plein = v.vendus >= J.places;
  return { ...v, verres: J.places, restes: J.places - v.vendus, cout: frais, frais, gain: v.recette - frais, minutes: v.vendus * MINUTES, mot: plein && v.tard ? 'peu' : !plein && v.chers ? 'cher' : v.recette - frais < 0 ? 'perte' : 'bien' };
}
export function meilleurPortraits(J) { let b = null; J.prix.forEach(p => { const r = bilanPortraits(J, p); if (!b || r.gain > b.gain) b = { ...r, prix: p }; }); return b; }

/* The cake: the recipe is written for a few, and more people have ordered a slice. Each thing is put in the bowl by the finger ; the cake tells whether the proportions were kept.
 * gateau(k, niv) → { pour, recette: { oeuf, pomme, farine }, veut: slices ordered, prix: of a slice, chose: what one thing costs }. Never the same order two times running. */
export const CHOSES = ['oeuf', 'pomme', 'farine'], PART = 200, CHOSE = 50;
export function gateau(k, niv) { const pour = niv < 1 ? 2 : 4, recette = niv < 1 ? { oeuf: 1, pomme: 2, farine: 1 } : { oeuf: 2, pomme: 4, farine: 2 }, veut = (niv < 1 ? [4, 6, 4, 8, 6, 4, 8, 6] : niv < 2 ? [8, 6, 12, 6, 10, 8, 6, 12] : [6, 10, 14, 10, 6, 14, 6, 10])[k % 8]; return { pour, recette, veut, prix: PART, chose: CHOSE, place: 0 }; }
export const faut = (G, c) => G.recette[c] * G.veut / G.pour;
// what comes out of the oven: as many slices as the scarcest thing allows ; good only if the three things keep the proportions of the recipe
export function cuire(G, mis) {
  const p = CHOSES.map(c => (mis[c] || 0) * G.pour / G.recette[c]), parts = Math.floor(Math.min(...p)), bon = parts > 0 && p.every(x => x === p[0]); let ecart = null, d = 0;
  CHOSES.forEach((c, i) => { const e = p[i] - G.veut; if (Math.abs(e) > Math.abs(d)) { d = e; ecart = c; } });
  const cout = CHOSES.reduce((s, c) => s + (mis[c] || 0) * G.chose, 0), vendus = Math.min(parts, G.veut), prix = bon ? G.prix : G.prix / 2, recette = vendus * prix;
  return { parts, bon, ecart, sens: d > 0 ? 'trop' : 'peu', faut: ecart ? faut(G, ecart) : 0, mis: ecart ? mis[ecart] || 0 : 0, vendus, recette, cout, frais: cout, gain: recette - cout, restes: Math.max(0, parts - G.veut), tard: G.veut - vendus, mot: !parts ? 'rien' : !bon ? 'rate' : parts > G.veut ? 'trop' : parts < G.veut ? 'peu' : 'bien' };
}

/* ---- A stand owned by several, and the same coins in one stand or in three (ticket K50, the part of the youngest). Every number is invented for the game.
 * The big stand opens with ten coins of one curio: the player puts some, two friends the rest. At the end of the day ten coins come back, each worth more or less than one curio:
 * each child takes back as many coins as they put in. grandStand(k) → { temps, piece: what one coin comes back as } ; partager(G, p) → what each put, what each gets, and the player's gain. */
export const POT = 10, MISE = [1, 6];
const RETOURS = [200, 50, 100, 150, 50, 300, 100, 50];
export const grandStand = k => { const piece = RETOURS[((k % 8) + 8) % 8]; return { piece, temps: piece > 100 ? 'soleil' : piece < 100 ? 'pluie' : 'nuage' }; };
export const amis = p => { const r = POT - p; return [Math.ceil(r / 2), Math.floor(r / 2)]; };
export function partager(G, p) { p = Math.max(MISE[0], Math.min(MISE[1], p)); const mises = [p, ...amis(p)]; return { mises, piece: G.piece, parts: mises.map(m => m * G.piece), recette: p * G.piece, cout: p * 100, gain: p * (G.piece - 100), tout: POT * G.piece }; }
/* Three stands for six coins, over five days: lemonade likes the sun, umbrellas the rain (one goes up when the other goes down), cakes hardly move. semaine(k) → the five skies ; suivre(W, [a, b, c]) → what the coins are worth each evening. */
export const TROIS = ['citronnade', 'parapluies', 'gateaux'], PIECES3 = 6;
export const CHAQUE_JOUR = { citronnade: { soleil: 50, nuage: 0, pluie: -50 }, parapluies: { soleil: -50, nuage: 0, pluie: 50 }, gateaux: { soleil: 0, nuage: 50, pluie: 0 } };
const SEMAINES = ['SSPNS', 'PPNSP', 'SNPSP', 'PSPNP', 'NSSPS', 'PNSPN'], CIELS = { S: 'soleil', N: 'nuage', P: 'pluie' };
export const semaine = k => ({ jours: [...SEMAINES[((k % 6) + 6) % 6]].map(c => CIELS[c]) });
export function suivre(W, mises) { let v = mises.map(m => m * 100); const valeurs = [v.reduce((a, b) => a + b, 0)]; W.jours.forEach(t => { v = v.map((x, i) => Math.max(0, x + mises[i] * CHAQUE_JOUR[TROIS[i]][t])); valeurs.push(v.reduce((a, b) => a + b, 0)); }); const fin = valeurs[valeurs.length - 1], mis = mises.reduce((a, b) => a + b, 0) * 100; return { valeurs, fin, bas: Math.min(...valeurs), haut: Math.max(...valeurs), recette: fin, cout: mis, gain: fin - mis }; }
export const toutDans = (W, i) => suivre(W, TROIS.map((x, j) => j === i ? PIECES3 : 0));
