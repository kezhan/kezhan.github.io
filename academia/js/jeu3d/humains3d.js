/* Académia en 3D : les humains (héros, habitants, visiteurs de décembre). Contrat : voir commun3d.js.
     import {creerHumain, HUMAINS3D} from "./humains3d.js";   const h = await creerHumain("hugo");  scene.add(h.objet);  h.temps(dt);  h.jouer("marche");
   Les formes viennent de assets/3d/humain_*.glb (sculptées par outils3d/humains.py) : des pièces sans couleur, partagées par tous.
   Une fiche dit quelles pièces porte chacun et de quelles couleurs, celles des dessins 2D. Les pièces d'un même membre sont soudées
   en un seul maillage, une fois par personnage : une dizaine d'objets à dessiner, et deux exemplaires partagent leurs formes. */
import {THREE, charger, matiere, calme3D, mergeGeometries} from "./commun3d.js";

/* ---------- les fiches ---------- */
const CLAIRE = {peau: "#fdd3ab", fonce: "#e8b184", joue: "#ff9d92", nez: "#e3aa7c"}, BEIGE = {peau: "#f3c79d", fonce: "#dfa87c", joue: "#f79a8c", nez: "#d48e6a"}, DOREE = {peau: "#d9a273", fonce: "#bd8357", joue: "#ea8672", nez: "#b67c50"},
  CUIVREE = {peau: "#bd7552", fonce: "#9f5a39", joue: "#da5f58", nez: "#97512f"}, BRUNE = {peau: "#87502f", fonce: "#693a20", joue: "#b04a42", nez: "#643621"};
const ROUX = ["#bb7350", "#dd855a"], NOIR = ["#322d2d", "#4d4644"], JAIS = ["#3b3d41", "#52565d"], BLOND = ["#e8b246", "#f7d272"], BRUN = ["#6b4027", "#8a5939"];
const gilet = (veste, bas, chemise, revers) => ({haut: "gilet", veste, bas, chemise, revers});
const tee = (haut, revers, ceinture, plus = {}) => ({haut: "tee", chemise: haut, revers, ceinture, ...plus});
const polo = (haut, revers, bretelles, ceinture) => ({haut: "polo", chemise: haut, revers, bretelles, ceinture});
const bas = (pantalon, ourlet, chaussure, semelle, botte) => ({pantalon, ourlet, chaussure, semelle, botte});
const court = (short, chaussure, semelle, botte) => ({short, chaussure, semelle, botte});
const FICHES = {
  heros_garcon: {peau: CLAIRE, coif: "meche", poils: ROUX, yeux: "#a2603f", bouche: 1, ...polo("#3fbf7b", "#27a763", "#bd7755", "#bd7755"), ...bas("#eea05e", "#d68a45", "#bb7552", "#8f5236")},
  heros_fille: {tete: "f", peau: CLAIRE, coif: "long", poils: ROUX, yeux: "#a2603f", bandeau: "#6ba0c0", ...tee("#7aaccd", "#5893b8", "#bd7755", {bandouliere: "#bd7755"}), ...court("#eea05e", "#bb7552", "#8f5236", 1)},
  heros_3: {tete: "f", peau: CUIVREE, coif: "evase", poils: JAIS, yeux: "#33363a", bandeau: "#ffca4a", boucles: "#ff8fc6", ...tee("#ff7fa1", "#e65f83", "#3b3d41", {rond: "#ffffff"}), ...court("#4a7dd4", "#ffffff", "#ff7fa1")},
  heros_4: {peau: BRUNE, coif: "afro", poils: NOIR, yeux: "#2b2626", ...gilet("#f0534e", "#cf3f3b", "#ffffff", "#d9e4f0"), ...bas("#3f65b8", "#33529a", "#ffffff", "#ef4d49")},
  heros_5: {tete: "f", peau: CLAIRE, coif: "couettes", poils: BLOND, yeux: "#b06a47", cils: "#8a5230", bandeau: "#ff79ae", noeuds: "#ff79ae", ...tee("#5fd8c1", "#42c0a9", "#bd7755", {bandouliere: "#bd7755"}), ...court("#3e4f92", "#ff79ae", "#e0558f", 1)},
  heros_6: {peau: {...BEIGE, peau: "#f0c593"}, coif: "bol", poils: NOIR, yeux: "#2e2828", ...polo("#51a4f7", "#3a87d8", "#e8544b", "#e8544b"), ...bas("#3e4b8e", "#303b76", "#e8544b", "#b93a34")},
  heros_7: {tete: "f", peau: {...CLAIRE, peau: "#f8cdab"}, coif: "chignon", poils: ["#583626", "#774a34"], yeux: "#4a2c1e", bandeau: "#ff6b69", noeuds: "#ff6b69", boucles: "#ffca4a", ...tee("#ffb13d", "#f29a21", "#583626", {rond: "#ffffff"}), ...court("#2fc6b7", "#ffffff", "#ff6b69")},
  sage: {adulte: 1, peau: BEIGE, coif: "brosse", poils: ["#f4f1ea", "#ddd7cb"], yeux: "#3b3d41", barbe: "ronde", barbeT: ["#fbf9f4", "#e2ddd2"], ...gilet("#d8504a", "#b83e3a", "#fff3de", "#e9d6b3"), ...bas("#bf3f3d", "#94302f", "#8a5a39", "#6b422a"), short: "#8a5a39"},
  hugo: {adulte: 1, peau: CUIVREE, coif: "brosse", poils: JAIS, yeux: "#3b3d41", moustache: 1, ...gilet("#5b9fd4", "#4085b9", "#e8f3fc", "#bfd5e8"), ...bas("#6a6bc9", "#4f4fae", "#ffffff", "#eea05e")},
  paco: {peau: DOREE, coif: "meche", poils: NOIR, yeux: "#2e2828", ...polo("#f3c339", "#d9a51f", "#bd7755", "#bd7755"), ...bas("#5d6fba", "#4a5aa1", "#322d2d", "#1f1b1b", 1), short: "#eea05e"},
  marchand: {adulte: 1, peau: BEIGE, coif: "court", poils: ["#c4622b", "#c4622b"], yeux: "#3b3d41", moustache: 1, poilsM: "#a64f20", chapeau: ["canotier", {paille: ["#f3c96a", "#ffe4a0"], ruban: "#e8484c", noeud: "#cf383d"}], ...gilet("#2fb8cb", "#2090a1", "#fff3de", "#e9d6b3"), ...bas("#7d5236", "#62402a", "#4b3324", "#2f1f16")},
  passeur: {adulte: 1, peau: BEIGE, coif: "couronne", poils: ["#908fa5", "#a7a6ba"], poilsM: "#77768d", yeux: "#3b3d41", barbe: "courte", barbeT: ["#908fa5", "#77768d"], chapeau: ["marin", {coiffe: ["#2f4f90", "#4a6bb0"], bande: "#1c1a44", visiere: "#1c1a44", motif: "#ffca3a"}], ...gilet("#2f4f90", "#243b70", "#ffffff", "#d5e0f0"), ...bas("#4c4066", "#3c3252", "#3c2a24", "#281b17")},
  cheffe: {adulte: 1, tete: "f", peau: CUIVREE, coif: "evase_bas", poils: ["#3f2c26", "#594037"], yeux: "#3a241b", boucles: "#ffca4a", chapeau: ["casque", {coque: ["#ffc93c", "#ffe07a"], arete: "#e0a324"}], ...tee("#ff8c2e", "#e27118", "#fff0a8", {rond: "#ffffff"}), ...court("#3f65b8", "#7d5236", "#5b3a25", 1)},
  kleeschen: {adulte: 1, peau: BEIGE, coif: "court", poils: ["#fbf9f4", "#e8e4da"], yeux: "#3b3d41", barbe: "longue", barbeT: ["#fdfbf7", "#e2ddd2"], chapeau: ["mitre", {coiffe: ["#cd2230", "#de3f48"], bande: "#f7bd35", croix: "#ffcb45", fanons: "#c71f2d", bouts: "#f7bd35"}], haut: "manteau", chemise: "#cd2230", revers: "#a51a27", bas: "#a51a27", ceinture: "#f7bd35", boucle: "#ffe08a", gants: "#fff8ec", crosse: "#e9b036", ...bas("#cd2230", "#a51a27", "#5b3a25", "#402717", 1)},
  houseker: {adulte: 1, peau: BEIGE, coif: "court", poils: NOIR, yeux: "#3b3d41", barbe: "ronde", barbeT: ["#322d2d", "#47403f"], levres: "#ffffff", chapeau: ["capuche", {capuche: ["#80603f", "#9a7650"], bord: "#5f4530"}], haut: "manteau", chemise: "#80603f", revers: "#5f4530", bas: "#5f4530", ceinture: "#f3dfb0", fagot: "#ad7a50", ...bas("#6e4d31", "#4d3524", "#3c2a24", "#281b17", 1)},
  marin: {adulte: 1, peau: BEIGE, coif: "brosse", poils: ["#b65829", "#d2703a"], yeux: "#3b3d41", moustache: 1, ...gilet("#d8403a", "#b12d2b", "#ffffff", "#dbe5f3"), ...bas("#2f4f90", "#243b70", "#3c2a24", "#281b17")},
  horlogere: {adulte: 1, tete: "f", peau: BEIGE, coif: "evase", poils: ["#7c2f23", "#994332"], yeux: "#7a3020", bandeau: "#439050", boucles: "#ffca3a", ...tee("#307d47", "#236336", "#ffca3a", {rond: "#ffffff"}), ...court("#7d5236", "#3c2a24", "#62402a", 1)},
  boulangere: {adulte: 1, tete: "f", peau: BEIGE, coif: "evase", poils: BRUN, yeux: "#66402a", bandeau: "#59b6ea", boucles: "#e2303c", ...tee("#fff3d6", "#e9d8b2", "#59b6ea", {rond: "#ffffff"}), ...court("#3f72d8", "#b8242f", "#e2303c", 1)},
  maitresse: {adulte: 1, tete: "f", peau: CUIVREE, coif: "evase", poils: NOIR, yeux: "#2e2828", bandeau: "#ffca3a", boucles: "#ffca3a", ...tee("#8d6cbd", "#6e4e9e", "#fff3d6", {rond: "#ffffff"}), ...court("#363374", "#7d5236", "#5b3a25", 1)},
  maraicher: {adulte: 1, peau: BEIGE, coif: "brosse", poils: BRUN, yeux: "#3b3d41", moustache: 1, ...gilet("#40a650", "#2f8a40", "#ffffff", "#dbe5f3"), ...bas("#7d5236", "#5b3a25", "#3c2a24", "#281b17")},
  fermiere: {adulte: 1, tete: "f", peau: BEIGE, coif: "evase", poils: ["#e0a838", "#f2cb62"], yeux: "#a8731c", cils: "#94631c", bandeau: "#e2303c", boucles: "#ffca3a", ...tee("#d8403a", "#b12d2b", "#fff3d6", {rond: "#ffffff"}), ...court("#3f65b8", "#7d5236", "#5b3a25", 1)},
  forestier: {adulte: 1, peau: CUIVREE, coif: "brosse", poils: NOIR, yeux: "#3b3d41", moustache: 1, ...gilet("#307d47", "#236336", "#f5ebd0", "#dccfac"), ...bas("#6e4b30", "#543722", "#3c2a24", "#281b17")},
  pecheur: {adulte: 1, peau: BEIGE, coif: "brosse", poils: ["#908fa5", "#a9a8bd"], yeux: "#3b3d41", moustache: 1, ...gilet("#ffc93c", "#e0a324", "#2f4f90", "#243b70"), ...bas("#3f65b8", "#33529a", "#3c2a24", "#281b17")},
  boulanger: {adulte: 1, peau: BEIGE, coif: "couronne", poils: BRUN, yeux: "#3b3d41", moustache: 1, chapeau: ["toque", {bouffant: ["#ffffff", "#ffffff"], bande: "#ffffff", lisere: "#dfe7f0"}], haut: "chemise", chemise: "#ffffff", revers: "#d3dfec", bas: "#e0e7f0", ...bas("#5f7391", "#4c5d78", "#3c2a24", "#281b17")},
  gardienne: {adulte: 1, tete: "f", peau: CUIVREE, coif: "evase_bas", poils: NOIR, yeux: "#2e2828", boucles: "#ffca3a", chapeau: ["bonnet", {coiffe: ["#2f4f90", "#4a6bb0"], bande: "#243b70", pompon: ["#e2413b", "#ff7a70"]}], ...tee("#e2413b", "#b72e2c", "#ffffff", {rond: "#ffffff"}), ...court("#2f4f90", "#322d2d", "#1f1b1b", 1)},
  meunier: {adulte: 1, peau: BEIGE, coif: "couronne", poils: ["#5c3828", "#73493a"], yeux: "#3b3d41", moustache: 1, chapeau: ["beret", {beret: ["#7d5236", "#98694a"], tige: "#5c3828"}], ...gilet("#6b90c9", "#5078b3", "#fff3d6", "#e9d6b3"), ...bas("#7d5236", "#5b3a25", "#3c2a24", "#281b17")},
  bibliothecaire: {adulte: 1, tete: "f", peau: BEIGE, coif: "chignon", poils: ["#8b3a26", "#a84c30"], yeux: "#8a4a3a", bandeau: "#30a59c", noeuds: "#30a59c", boucles: "#ffca3a", lunettes: "#322d2d", ...tee("#30a59c", "#25857e", "#fff3d6", {rond: "#ffffff"}), ...court("#6e4b30", "#7d5236", "#5b3a25", 1)},
  jardiniere: {adulte: 1, tete: "f", peau: DOREE, coif: "evase_bas", poils: NOIR, yeux: "#2e2828", boucles: "#ffca3a", chapeau: ["paille", {paille: ["#f3c960", "#ffe298"], ruban: "#349746"}], ...tee("#62b054", "#4a963f", "#7d5236", {rond: "#ffffff"}), ...court("#baa57b", "#41a94f", "#2f8a40", 1)},
  musicien: {adulte: 1, peau: BRUNE, coif: "couronne", poils: NOIR, yeux: "#3b3d41", moustache: 1, chapeau: ["shako", {coiffe: "#d8403a", dessus: "#f0675f", bande: "#f0b42c", visiere: "#1c1a44", motif: "#ffca3a"}], ...gilet("#d8403a", "#aa2c2a", "#ffffff", "#dbe5f3"), ...bas("#322d2d", "#1f1b1b", "#262121", "#4a322a")},
};
export const HUMAINS3D = Object.keys(FICHES);

/* ---------- des pièces aux maillages ---------- */
// la bibliothèque : chaque pièce d'un fichier, remise à l'échelle, prête à être teinte
const pieces = {};
function lire(nom){
  return pieces[nom] || (pieces[nom] = charger("humain_" + nom).then(g => {
    const P = {}; g.scene.updateMatrixWorld(true);
    g.scene.traverse(x => {
      if (!x.isMesh) return;
      const a = x.geometry.attributes, n = a.position.count, v = new THREE.Vector3(), pos = new Float32Array(n * 3), nor = new Float32Array(n * 3), col = new Float32Array(n * 3);
      for (let i = 0; i < n; i++) {
        v.fromBufferAttribute(a.position, i).applyMatrix4(x.matrixWorld).toArray(pos, i * 3);
        v.fromBufferAttribute(a.normal, i).normalize().toArray(nor, i * 3);
        col.set([a.color.getX(i), a.color.getY(i), a.color.getZ(i)], i * 3);
      }
      let o = x; while (o.parent && o.parent !== g.scene) o = o.parent;
      P[o.name] = {pos, nor, col, ind: Uint32Array.from(x.geometry.index.array)};
    });
    return P;
  }).catch(e => { delete pieces[nom]; throw e; }));
}
const teinte = c => new THREE.Color(c);
// une pièce teinte ; cote -1 : retournée pour l'autre côté ; pivot : le point autour duquel elle tourne
function teindre(p, tons, cote, pivot){
  const [a, b, c] = (Array.isArray(tons) ? tons : [tons]).map(teinte), n = p.pos.length / 3, pos = new Float32Array(n * 3), nor = Float32Array.from(p.nor), col = new Float32Array(n * 3), x = new THREE.Color();
  for (let i = 0; i < n; i++) {
    const k = i * 3; pos[k] = cote * p.pos[k] - pivot[0]; pos[k + 1] = p.pos[k + 1] - pivot[1]; pos[k + 2] = p.pos[k + 2] - pivot[2]; nor[k] *= cote;
    x.copy(a); if (b) x.lerp(b, p.col[k + 1]); if (c) x.lerp(c, p.col[k + 2]);
    const o = p.col[k]; col[k] = x.r * Math.pow(o, .88); col[k + 1] = x.g * o; col[k + 2] = x.b * Math.pow(o, 1.02);      // l'ombre reste chaude
  }
  const g = new THREE.BufferGeometry(), ind = p.ind.slice();
  if (cote < 0) for (let i = 0; i < ind.length; i += 3) { const t = ind[i + 1]; ind[i + 1] = ind[i + 2]; ind[i + 2] = t; }
  g.setAttribute("position", new THREE.BufferAttribute(pos, 3)); g.setAttribute("normal", new THREE.BufferAttribute(nor, 3)); g.setAttribute("color", new THREE.BufferAttribute(col, 3)); g.setIndex(new THREE.BufferAttribute(ind, 1));
  return g;
}
const PIVOTS = {corps: [0, .36, 0], tete: [0, .80, 0], brasG: [-.245, .705, 0], brasD: [.245, .705, 0], jambeG: [-.122, .36, 0], jambeD: [.122, .36, 0], couetteG: [-.42, 1.40, -.05], couetteD: [.42, 1.40, -.05], crosse: [-.500, .385, .115]};
const PARENT = {couetteG: "tete", couetteD: "tete", crosse: "brasG"};

// la liste des pièces d'une fiche : os → [fichier, pièce, teintes, côté]
function habiller(f){
  const L = {}, met = (os, ...p) => (L[os] = L[os] || []).push(p), paire = (os, fichier, p, t) => { met(os + "G", fichier, p, t, -1); met(os + "D", fichier, p, t, 1); };
  const T = "tete_" + (f.tete || "m"), F = "fin_visage_" + (f.tete || "m"), M = "manteau", peau = f.peau.peau, C = "corps", poils = f.poils, brun = f.poilsM || poils[0];
  // la tête
  met("tete", T, "peau", [peau, f.peau.fonce, f.peau.joue]); met("tete", T, "nez", f.peau.nez);
  met("tete", "coif_" + f.coif, "cheveux", poils);
  if (f.coif === "long" || f.coif === "couettes") met("tete", "coif_" + f.coif, "meche", [poils[1]]);
  if (f.coif === "bol") met("tete", "coif_bol", "epi", poils[0]);
  if (f.coif === "chignon") { met("tete", "coif_chignon", "boule", poils); met("tete", "coif_chignon", "elastique", f.noeuds); }
  if (f.coif === "couettes") { paire("couette", "coif_couettes", "couette_d", poils); [-1, 1].forEach(c => met("tete", "coif_couettes", "noeud_d", f.noeuds, c)); }
  if (f.bandeau) met("tete", "coif_bandeau", "bandeau", f.bandeau);
  if (f.boucles) [-1, 1].forEach(c => met("tete", T, "boucle_d", f.boucles, c));
  if (f.lunettes) met("tete", F, "lunettes", f.lunettes);
  if (f.barbe) { met("tete", "barbe_" + f.barbe, "barbe", f.barbeT); met("tete", "barbe_" + f.barbe, "moustache", f.poilsM || f.barbeT[0]); }
  if (f.moustache) met("tete", T, "moustache", brun);
  if (f.chapeau) for (const [p, t] of Object.entries(f.chapeau[1])) met("tete", "chap_" + f.chapeau[0], p, t);
  // le haut
  met("corps", C, "torse", f.chemise); met("corps", C, "cou", peau);
  met("corps", C, "bassin", f.short || f.pantalon);
  if (f.ceinture) met("corps", C, "ceinture", f.ceinture);
  if (f.haut === "gilet") { met("corps", C, "gilet", f.veste); met("corps", C, "gilet_bas", f.bas); }
  if (f.haut === "gilet" || f.haut === "polo" || f.haut === "chemise") { met("corps", C, "encolure", peau); met("corps", C, "col", f.revers); }
  if (f.haut === "chemise") met("corps", C, "pan", f.bas);
  if (f.haut === "manteau") { met("corps", M, "boucle", f.boucle || f.revers); }
  if (f.bretelles) met("corps", C, "bretelles", f.bretelles);
  if (f.rond) { met("corps", C, "col_rond", f.rond); met("corps", C, "encolure_ronde", peau); }
  if (f.bandouliere) { met("corps", C, "encolure_ronde", peau); met("corps", C, "bandouliere", f.bandouliere); met("corps", C, "sacoche", f.bandouliere); }
  if (f.fagot) met("corps", M, "fagot", f.fagot);
  // les bras
  if (f.haut === "manteau") { paire("bras", M, "main_d", f.gants || peau); paire("bras", M, "manche_longue_d", f.chemise); paire("bras", M, "revers_long_d", f.gants ? f.gants : f.revers); paire("bras", M, "pli_d", f.revers); }
  else { paire("bras", C, "bras_d", peau); paire("bras", C, "manche_d", f.chemise); paire("bras", C, "revers_d", f.revers); if (f.haut === "polo") paire("bras", C, "sous_manche_d", "#ffffff"); }
  if (f.crosse) { met("crosse", "fin_crosse", "crosse", f.crosse, 0); met("crosse", "fin_crosse", "crosse_noeud", f.crosse, 0); }
  // les jambes
  if (f.pantalon) { paire("jambe", C, "pantalon_d", f.pantalon); paire("jambe", C, "ourlet_d", f.ourlet); }
  else { paire("jambe", C, "cuisse_d", peau); paire("jambe", C, "short_d", f.short); }
  paire("jambe", C, "chaussure_d", f.chaussure); paire("jambe", C, "semelle_d", f.semelle); if (f.botte) paire("jambe", C, "botte_haut_d", f.semelle);
  // le visage : des morceaux à part, pour cligner et parler
  const suf = f.moustache ? "_m" : "", B = f.barbe ? "barbe_" + f.barbe : F, poilu = f.barbe || f.moustache, dedans = f.tete === "f" || !poilu ? "#8e3b34" : "#7a2f2b", trait = f.barbe ? f.levres || "#a8574a" : "#7a3a2c", cil = f.cils || poils[0];
  met("yeux", F, "oeil_blanc", "#ffffff"); met("yeux", F, "oeil_iris", f.yeux); met("yeux", F, "oeil_pupille", teinte(f.yeux).multiplyScalar(.22).getStyle()); met("yeux", F, "oeil_reflet", "#ffffff"); if (f.tete === "f") met("yeux", F, "cils", cil);
  met("clos", F, "oeil_clos", "#4a2c26"); met("rieurs", F, "oeil_joie", "#4a2c26");
  met("sourcils", F, poilu ? "sourcils_epais" : "sourcils", f.sourcils || (f.barbe === "courte" ? brun : poils[0]));
  if (poilu) met("sourire", B, "trait" + suf, trait);
  else { met("sourire", B, "sourire", dedans); met("sourire", B, "sourire_langue", "#e8766c"); met("sourire", B, "sourire_dents", "#ffffff"); }
  met("parle", B, "parle" + suf, dedans); met("parle", B, "parle_langue" + suf, "#e8766c"); met("parle", B, "parle_dents" + suf, "#ffffff");
  met("moue", B, "moue" + suf, trait);
  return L;
}
const VISAGE = {yeux: 1.065, clos: 1.065, rieurs: 1.065, sourcils: 1.2, sourire: .905, parle: .89, moue: .89}, VISAGE_F = {yeux: 1.105, clos: 1.105, rieurs: 1.105, sourcils: 1.25, sourire: .945, parle: .93, moue: .93};
const formes = {};      // clé → os → géométrie, faite une seule fois
async function mailler(cle){
  const f = FICHES[cle], L = habiller(f), noms = [...new Set(Object.values(L).flat().map(p => p[0]))], B = {}, V = f.tete === "f" ? VISAGE_F : VISAGE;
  await Promise.all(noms.map(async n => { B[n] = await lire(n); }));
  const G = {};
  for (const os in L) {
    const piv = PIVOTS[os] || [0, V[os], .30];
    const lots = L[os].map(([fichier, p, t, c = 1]) => {
      const s = B[fichier][p]; if (!s) throw new Error("pièce absente : " + fichier + "/" + p);
      return c === 0 ? teindre(s, t, 1, [0, .385, 0]) : teindre(s, t, c, piv);
    });
    G[os] = mergeGeometries(lots); G[os].computeBoundingSphere(); lots.forEach(g => g.dispose());
  }
  G.haut = G.tete.boundingBox || (G.tete.computeBoundingBox(), G.tete.boundingBox);
  return G;
}

/* ---------- le personnage vivant ---------- */
const DUREE = {joie: .95, touche: .55, attaque: .7}, SEULS = new Set(["repos", "marche", "parle", "fatigue", ...Object.keys(DUREE)]);
const s = Math.sin, borne = (x, a = 0, b = 1) => Math.min(b, Math.max(a, x)), vers = (a, b, k) => a + (b - a) * k;
export async function creerHumain(cle){
  if (!Object.hasOwn(FICHES, cle)) return null;
  const f = FICHES[cle], G = await (formes[cle] || (formes[cle] = mailler(cle).catch(e => { delete formes[cle]; throw e; })));
  const mat = matiere({vertexColors: true, roughness: .68}), brillant = matiere({vertexColors: true, roughness: .16}), objet = new THREE.Group(), axe = new THREE.Group(), buste = new THREE.Group(), P = {};
  objet.name = cle; objet.add(axe); axe.add(buste);
  const piece = (os, m = mat, ombre = true) => { const x = new THREE.Mesh(G[os], m); x.castShadow = ombre; x.receiveShadow = ombre; return x; };
  // le buste tourne autour du bassin ; les jambes restent posées
  buste.position.set(0, .36, 0);
  for (const os of ["corps", "tete", "brasG", "brasD", "jambeG", "jambeD"]) {
    const g = new THREE.Group(), [x, y, z] = PIVOTS[os], jambe = os.startsWith("jambe"); g.name = os; g.position.set(x, jambe ? y : y - .36, z); g.add(piece(os)); (jambe ? axe : buste).add(g); P[os] = g;
  }
  for (const os in PARENT) if (G[os]) {
    const g = new THREE.Group(), [x, y, z] = PIVOTS[os], q = PIVOTS[PARENT[os]]; g.name = os; g.position.set(x - q[0], y - q[1], z - q[2]); g.add(piece(os)); P[PARENT[os]].add(g); P[os] = g;
  }
  const V = f.tete === "f" ? VISAGE_F : VISAGE, visage = {};
  for (const os in V) { const x = piece(os, /yeux|parle/.test(os) ? brillant : mat, false); x.receiveShadow = true; x.position.set(0, V[os] - .80, .30); x.name = os; P.tete.add(x); visage[os] = x; }
  const taille = f.adulte ? 1.09 : 1; axe.scale.setScalar(taille);
  const hauteur = (.80 + G.haut.max.y) * taille;

  let t = Math.random() * 9, geste = "repos", tg = 0, clin = 1 + Math.random() * 3, bouge = 0, calme = calme3D(), revoir = 1;
  const pose = {bGz: 0, bDz: 0, bGx: 0, bDx: 0, tx: 0, ty: 0, tz: 0, cx: 0, cy: 0, cz: 0};      // ce qui glisse d'un geste à l'autre
  function jouer(g){
    if (!SEULS.has(g)) return;
    if (g === geste && !DUREE[g]) return;
    geste = g; tg = 0;
  }
  let phase = Math.random(), vit = 0;
  function temps(dt, chemin){      // chemin : la distance faite depuis la dernière image (sans elle, on marche sur place)
    dt = Math.min(dt, .05); t += dt; tg += dt; clin -= dt; if (clin < -.13) clin = 1.6 + Math.random() * 3.6;
    if (DUREE[geste] && tg >= DUREE[geste]) { geste = "repos"; tg = 0; }
    if ((revoir -= dt) < 0) { revoir = 1; calme = calme3D(); }
    const souffle = calme ? 0 : s(t * 2.2), v = {bGz: .04 + souffle * .03, bDz: .04 + souffle * .03, bGx: 0, bDx: 0, tx: souffle * .012, ty: calme ? 0 : s(t * .45) * .13, tz: calme ? 0 : s(t * .7) * .035, cx: 0, cy: 0, cz: 0};
    let y = 0, ec = 1 + souffle * .008, jG = 0, jD = 0, lG = 0, z = 0, mine = "sourire", oeil = "ouvert", sour = 0, souci = 0, bouche = 1, allonge = 1, vite = 14;
    if (geste === "marche") {
      // chaque pas est compté sur le chemin parcouru : le pied posé ne glisse pas ; plus vite, on court, les deux pieds en l'air entre deux appuis
      const d = (chemin === undefined ? dt * 1.7 : chemin) / taille, L = PIVOTS.jambeG[1], pas = 2 * L * s(.72); vit += ((dt > 0 ? d / dt : 0) - vit) * (1 - Math.exp(-dt * (d ? 14 : 3)));
      const cadence = Math.max(1.3, Math.min(4, vit / (pas / .5))), foulee = Math.max(pas / .56, vit / cadence), appui = pas / foulee; phase += d / foulee;
      const jambe = i => { const f = phase + i - Math.floor(phase + i); if (f < appui) return {pose: true, z: pas * (.5 - f / appui)}; const k = (f - appui) / (1 - appui); return {k, z: pas * (k * k * (3 - 2 * k) - .5)}; }, G = jambe(0), D = jambe(.5), angle = q => -Math.asin(borne(q.z / L, -.98, .98));
      jG = angle(G); jD = angle(D); const bas = q => L * (Math.cos(angle(q)) - 1), vol = .5 - appui;      // le corps descend quand la jambe posée est penchée
      if (G.pose || D.pose) y = Math.max(G.pose ? bas(G) : -1, D.pose ? bas(D) : -1); else { const f = (phase * 2 - Math.floor(phase * 2)) / 2; y = L * (Math.cos(.72) - 1) + s(borne((f - appui) / vol) * Math.PI) * .09 * (calme ? .5 : 1); }
      lG = [G, D].map(q => q.pose ? 1 : 1 - .3 * s(q.k * Math.PI));
      const p = jG / .72; v.bGx = -p * .75; v.bDx = p * .75; v.bGz = v.bDz = .10; v.cz = p * .035; v.cy = -p * .10; v.cx = .06; v.tz = -p * .03; v.ty = p * .06; v.tx = -.02; vite = 40;
    } else if (geste === "joie") {
      const k = tg / DUREE.joie, m = borne(k * 7) * borne((1 - k) * 6), h = Math.abs(s(k * Math.PI * 2)); y = calme ? 0 : h * .20; ec = 1 + (calme ? 0 : (h - .45) * .07); v.bGz = v.bDz = 1.95 * m; v.bGx = v.bDx = -.30 * m; allonge = 1 + .12 * m; v.tx = -.10 * m; v.tz = s(tg * 13) * .07; jG = -h * .20; jD = h * .20; mine = "parle"; oeil = "rieurs"; sour = .02; bouche = 1.12; vite = 26;
    } else if (geste === "parle") {
      const m = borne(tg * 5), a = s(tg * 4.1), b = s(tg * 4.1 + 2.2); v.bGx = -(.55 + .28 * a) * m; v.bDx = -(.55 + .28 * b) * m; v.bGz = (.10 + .16 * borne(a)) * m; v.bDz = (.10 + .16 * borne(b)) * m; v.tx = s(tg * 6.3) * .045; v.tz = s(tg * 2.6) * .06; v.ty = s(tg * 1.7) * .10; v.cz = s(tg * 2.1) * .015;
      const syl = Math.abs(s(tg * 8.7)) * (.55 + .45 * Math.abs(s(tg * 3.1))); mine = syl > .16 ? "parle" : "sourire"; bouche = .45 + .75 * syl; sour = .012 * (1 + a);
    } else if (geste === "touche") {
      const k = tg / DUREE.touche, m = s(borne(k * 1.15) * Math.PI); z = -.10 * m; v.cx = -.20 * m; v.tx = -.14 * m; v.tz = calme ? 0 : s(tg * 46) * .06 * (1 - k); v.bGz = v.bDz = .55 * m; v.bGx = v.bDx = -.35 * m; ec = 1 - .05 * m; mine = "moue"; oeil = "clos"; souci = .20; vite = 34;
    } else if (geste === "fatigue") {
      v.cx = .13; v.tx = .24 + s(t * 1.5) * .03; v.ty = 0; v.tz = s(t * .8) * .05; v.bGx = v.bDx = -.16; v.bGz = v.bDz = -.02; ec = .985 + s(t * 1.5) * .010; mine = "moue"; oeil = "las"; souci = .26; sour = -.006;
    } else if (geste === "attaque") {      // il montre du doigt, d'un grand geste : « à toi ! »
      const k = tg / DUREE.attaque, av = borne(k / .28), fr = borne((k - .28) / .16), re = borne((1 - k) / .28), g = vers(.75 * av, -1.62, fr) * re; v.bDx = g; v.bDz = .10; v.bGx = .35 * fr * re; v.bGz = .22 * re; v.cy = vers(.28 * av, -.34, fr) * re; v.cx = .13 * fr * re; v.ty = -v.cy * .8; z = .10 * fr * re; jG = -.35 * fr * re; jD = .25 * fr * re; mine = "parle"; bouche = .9; sour = -.008; souci = -.10; vite = 45;
    }
    const q = 1 - Math.exp(-dt * vite); for (const n in pose) pose[n] = vers(pose[n], v[n], q);
    if (P.crosse) pose.bGz = Math.min(pose.bGz, 1.25);
    axe.position.set(0, y, z); axe.scale.set(taille / Math.sqrt(ec), taille * ec, taille / Math.sqrt(ec));
    buste.rotation.set(pose.cx, pose.cy, pose.cz); P.tete.rotation.set(pose.tx - pose.cx * .5, pose.ty, pose.tz - pose.cz);
    P.brasG.rotation.set(pose.bGx, 0, -pose.bGz); P.brasD.rotation.set(pose.bDx, 0, pose.bDz); P.brasG.scale.setScalar(allonge); P.brasD.scale.setScalar(allonge);
    P.jambeG.rotation.x = jG; P.jambeD.rotation.x = jD; P.jambeG.scale.y = lG ? lG[0] : 1; P.jambeD.scale.y = lG ? lG[1] : 1;
    if (P.crosse) P.crosse.quaternion.copy(buste.quaternion).multiply(P.brasG.quaternion).invert();      // le bâton reste droit
    if (P.couetteG) { const vent = (geste === "marche" ? s(tg * 21) * .10 : souffle * .025) + (y ? -.25 * s(tg * 13) * .5 : 0); bouge = vers(bouge, vent, q); P.couetteG.rotation.set(-pose.tx * .6, 0, -bouge); P.couetteD.rotation.set(-pose.tx * .6, 0, bouge); }
    // la figure
    const ferme = oeil === "ouvert" || oeil === "las" ? clin < 0 : false, vus = ferme || oeil === "clos" ? "clos" : oeil === "rieurs" ? "rieurs" : "yeux";
    for (const n of ["yeux", "clos", "rieurs"]) visage[n].visible = vus === n;
    visage.yeux.scale.y = oeil === "las" ? .62 : clin < .05 ? .5 : 1;
    for (const n of ["sourire", "parle", "moue"]) visage[n].visible = mine === n;
    visage.parle.scale.y = bouche;
    visage.sourcils.position.y = V.sourcils - .80 + sour - (souci > .1 ? .012 : 0);
  }
  temps(0);
  return {objet, hauteur, temps, jouer, geste: () => geste, parties: P};
}
