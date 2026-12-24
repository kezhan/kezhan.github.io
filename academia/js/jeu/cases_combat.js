/* Académia : les cases de vie collées à leur créature (ticket du graphisme, relevé du 19/11/2026 : la case du
   compagnon était posée à côté de l'Ombre, celle de l'Ombre loin d'elle, en haut à gauche). Chaque case se pose juste
   au-dessus de la tête de sa créature, une pointe tournée vers elle ; quand la place manque au-dessus (une Ombre haute
   sur un écran bas, un chef), elle se met contre sa tête, du côté du milieu de l'arène. Jamais sur l'autre créature ni
   sur l'autre case, toujours dans l'arène, au-dessus du panneau des questions. Le compteur d'étincelles reste en haut
   à gauche, comme la barre du village. En pixels CSS, d'après la disposition de la scène (dispositionCombat,
   js/jeu/scene_combat.js) et la taille de chaque dessin au repos, une fois là ; refait quand l'écran tourne (la scène
   est redessinée) et quand une case change (js/jeu/scene_combat.js, monterArene). */
const CASE_MARGE = 8, CASE_ECART = 12;   // the gap leaves room for the box's point

// a creature at rest on its stand (not where its entrance or a blow puts it), in CSS pixels; null until it is drawn.
// `serre`: its box without the empty edges of the drawing (for what may come close to it)
function creatureAuRepos(S, k, serre = 0){
  const s = S[k], p = S.L[k], r = S.L.r, t = s && s.active && S.textures.exists("hd_" + s.hd) && S.textures.get("hd_" + s.hd);
  if (!t || s.texture.key === "__DEFAULT") return null;
  const f = t.get(t.has(s.vue) ? s.vue : "face"), w = f.width * s.base / r, h = f.height * s.base / r;
  const x = p.x / r, b = (p.y + p.ry * .35) / r, dw = w * serre, dh = h * serre;
  return {l: x - w / 2 + dw, r: x + w / 2 - dw, t: b - h + dh, b: b - dh, x};
}
const croiseCase = (a, b) => !!a && !!b && a.l < b.r && b.l < a.r && a.t < b.b && b.t < a.b;
const borneCase = (v, a, b) => Math.max(a, Math.min(v, Math.max(a, b)));

function placerCasesCombat(S){
  if (!S || !S.L || !S.lui || !S.moi || ecranCourant !== "combat") return;
  const L = S.L, r = L.r, M = CASE_MARGE, G = CASE_ECART;
  // the arena: the whole width (beside the panel on a low screen), down to where the question panel may rise
  const zone = {l: L.zone.x / r + M, r: (L.zone.x + L.zone.w) / r - M, t: M, b: L.zone.h / r - 16 - M};
  const lui = creatureAuRepos(S, "lui"), moi = creatureAuRepos(S, "moi");
  // what a box must not cover: the other creature (its drawing without its empty edges), the other one's stand (a box
  // by it would seem its own), the other box, the counter
  const corps = {lui: creatureAuRepos(S, "lui", .1), moi: creatureAuRepos(S, "moi", .1)};
  const estrade = k => { const p = L[k]; return {l: (p.x - .7 * p.rx) / r, r: (p.x + .7 * p.rx) / r, t: (p.y - p.ry) / r, b: (p.y + 1.55 * p.ry) / r}; };
  const cpt = $("etincellesCombat"), compteur = {l: 12, t: 12, r: 12 + (cpt && cpt.offsetWidth || 90), b: 12 + (cpt && cpt.offsetHeight || 36)};
  const poser = (id, c, vers, obstacles) => {
    const e = $(id); if (!e || !c) return null;
    const w = e.offsetWidth, h = e.offsetHeight, rect = (l, t, cote) => ({l, t, r: l + w, b: t + h, cote});
    const gene = q => obstacles.reduce((s, o) => s + (o.boite ? 20 : 1) * Math.max(0, Math.min(q.r, o.r) - Math.max(q.l, o.l)) * Math.max(0, Math.min(q.b, o.b) - Math.max(q.t, o.t)), 0)
      + 1e4 * (Math.max(0, zone.t - q.t) + Math.max(0, q.b - zone.b));
    // over its head: centred, or slid aside (still over it) away from what is in the way, or pushed down under a box
    // that is there, a fifth of its drawing at most (the top of a drawing is ears and antennae)
    const xs = [c.x - w / 2, ...obstacles.flatMap(o => [o.l - G - w, o.r + G])].map(l => borneCase(l, Math.max(zone.l, c.l - w + 24), Math.min(zone.r - w, c.r - 24)));
    const t = c.t - G - h, bas = Math.max(t, ...obstacles.filter(o => o.boite && o.b > t && o.t < t + h).map(o => o.b + 4));
    // else against its head, on the side of the arena's middle, a little higher than it (clear of the horizon)
    const lc = borneCase(vers < 0 ? c.l - G - w : c.r + G, zone.l, zone.r - w), haut = lc < compteur.r && lc + w > compteur.l ? compteur.b + 6 : zone.t;
    const essais = [...xs.map(l => rect(l, t, "dessus")), ...(bas > t && bas + h <= c.t + .2 * (c.b - c.t) ? xs.map(l => rect(l, bas, "dessus")) : []),
      rect(lc, borneCase(c.t - h / 3, haut, zone.b - h), vers < 0 ? "gauche" : "droite"),
      // or lower against it, clear of what is there: two boxes never hide one another
      ...obstacles.map(o => rect(lc, borneCase(o.b + 6, haut, zone.b - h), vers < 0 ? "gauche" : "droite"))];
    const q = essais.find(x => !gene(x)) || essais.reduce((a, x) => gene(x) < gene(a) ? x : a);   // else the least in the way
    if (e.style.visibility === "hidden") { e.style.animation = "none"; void e.offsetWidth; e.style.animation = ""; }   // it appears in its place
    Object.assign(e.style, {left: Math.round(q.l) + "px", top: Math.round(q.t) + "px", right: "auto", bottom: "auto", visibility: ""});
    e.dataset.cote = q.cote;   // its point toward the creature (style_scenes.css)
    e.style.setProperty("--pointe", Math.round(borneCase(c.x - q.l, 22, w - 22)) + "px");   // under it, toward the creature's middle
    return {...q, boite: true};
  };
  const q = poser("etatLui", lui, -1, [corps.moi, estrade("moi"), compteur].filter(Boolean));
  poser("etatMoi", moi, 1, [corps.lui, estrade("lui"), q, compteur].filter(Boolean));
  placerCompteurCombat();
}

// whether the Ombre's box will stand over its head, its drawing at most L.hLui tall (js/jeu/fond_combat_hd.js then
// puts the region's landmark between the creatures). The backdrop is drawn before the box is filled: its height as
// it will be (a name, then its level and life), measured once it has them
function caseOmbreDessus(L, grand = 1){   // grand: a shining Ombre is bigger (js/jeu/combat_spectacle.js)
  const e = $("etatLui"), h = e && e.textContent.trim() ? e.offsetHeight : L.mode === "cote" ? 44 : 66;
  return (L.lui.y + L.lui.ry * .35 - L.hLui * grand) / L.r - CASE_ECART - h >= CASE_MARGE;
}

// the étincelles counter of the fight, top left like the village's bar; under a life box that would be there
function placerCompteurCombat(){
  const c = $("etincellesCombat");
  if (!c || !c.offsetHeight) return;
  const x = 12, w = c.offsetWidth, h = c.offsetHeight;
  let t = 12;
  ["etatLui", "etatMoi"].forEach(id => {
    const b = $(id); if (!b || !b.offsetHeight) return;
    const q = {l: b.offsetLeft, t: b.offsetTop, r: b.offsetLeft + b.offsetWidth, b: b.offsetTop + b.offsetHeight};
    if (croiseCase({l: x, t, r: x + w, b: t + h}, q)) t = q.b + 8;
  });
  Object.assign(c.style, {left: x + "px", top: t + "px"});
}
