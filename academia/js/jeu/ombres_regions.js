/* Académia : les Ombres des régions et les Ombres brillantes.
   1. Chaque maison teinte ses Ombres : sable au Port d'Albion, bleu à la Montagne de Germania, rose dans la Vallée du
      Grand-Duché, vert au Jardin des Éclats, bleu nuit à l'Observatoire ; le Dojo garde leur couleur. Le dessin d'origine
      (assets/hd ou assets/leger, creatures) est recoloré une fois dans une toile qui devient une texture de Phaser :
      rien à télécharger, tout marche hors ligne. La face tout de suite, les deux autres poses plus tard, l'Ombre entrée
      dans l'arène ; au village, seule la petite face sert et seule elle est peinte. Les yeux, le contour, le blanc,
      l'or et le rose restent ceux du dessin. En 3D, le modèle prend la même couleur (teinteDe).
   2. Une Ombre brillante (une sur vingt environ) : sa teinte plus claire, un reflet et des éclats peints, une lueur
      dorée et des étincelles qui scintillent autour d'elle, au village comme au combat.
   Contrat : ombreTeinte(cle, region, {brillante, petit, ensuite}) rend la clé (sans « hd_ ») de la texture teinte, ou `cle`
   quand le dessin d'origine n'est pas encore là ; scintillerOmbre(scene, sprite) ; tirerBrillante() ; couleurOmbre(region),
   le nom de la couleur d'une maison quand elle est franche, dans sa langue (« blau » à Germania). */
const CHANCE_BRILLANTE = 1 / 20;
// window.__brillantes, set by the recette before the page loads (tests/recette_ombres.py), forces the draw: 1 or 0
const tirerBrillante = () => Math.random() < (typeof window.__brillantes === "number" ? window.__brillantes : CHANCE_BRILLANTE);
const OR_BRILLANT = 0xFFD45C;

// each house: the body's colour (hue, saturation, lightness; null keeps the Ombre's own) and,
// when that colour is a franc one, its name (a key of js/mots_du_jeu.js, then « une Ombre bleue »), said as a fight
// begins (js/combat.js). Seen on the five Ombres drawn in each house: Germania and the Observatoire blue, the Jardin
// green; the light sand of Albion and the salmon pink of the Grand-Duché have no sure name, and the Dojo keeps the
// Ombres' own violet (pale lavender on two of them): nothing said there (conception/apprendre_lot_d_rapport.md)
const TEINTES = {
  dojo:         {corps: null},
  albion:       {corps: [38, .7, .72]},
  germania:     {corps: [212, .42, .62],     couleur: {cle: "bleu", elle: "bleue"}},
  duche:        {corps: [354, .66, .71]},
  jardin:       {corps: [104, .44, .6],    couleur: {cle: "vert", elle: "verte"}},
  observatoire: {corps: [232, .52, .52],   couleur: {cle: "bleu", elle: "bleue"}}
};
// the colour of a house's Ombres in its language (the day's one elsewhere) when it has a franc name and its recording:
// {cle, langue, mot, sens, nom, elle} (« blau », « bleu », « bleue »), else null
function couleurOmbre(region){
  const c = TEINTES[region] && TEINTES[region].couleur;
  const m = c && typeof motDuJeu === "function" ? motDuJeu(c.cle, langueDeMaison(region)) : null;
  return m ? {...m, elle: c.elle} : null;
}
const DORE = [45, .92, .64];          // the body of a shining Ombre

const OMBRES_REGIONS = (() => {
  const borne = v => v < 0 ? 0 : v > 1 ? 1 : v;
  // a colour from its hue, saturation and lightness, written in RGB (0 to 255): no array made per pixel (a fight's
  // three poses are some 400 000 of them, and a tablet must not wait)
  const RGB = new Float32Array(3);
  function versRgb(h, s, l){
    const c = (1 - Math.abs(2 * l - 1)) * s, x = c * (1 - Math.abs((h / 60) % 2 - 1)), m = l - c / 2;
    const r = h < 60 || h >= 300 ? c : h < 120 ? x : h < 240 ? 0 : x;
    const g = h < 60 ? x : h < 180 ? c : h < 240 ? x : 0;
    const b = h < 120 ? 0 : h < 180 ? x : h < 300 ? c : x;
    RGB[0] = (r + m) * 255; RGB[1] = (g + m) * 255; RGB[2] = (b + m) * 255;
  }
  // how much a pixel takes the house's colour: the violets and the greys of the body fully, never the dark of the
  // outline and the eyes, the whites, the golds, the pinks
  function duCorps(h, s, l){
    const wl = l < .2 ? 0 : l < .32 ? (l - .2) / .12 : l > .95 ? 0 : l > .86 ? (.95 - l) / .09 : 1;
    if (s < .2) return wl * .85;
    return wl * (h < 180 || h > 300 ? 0 : h < 200 ? (h - 180) / 20 : h > 285 ? (300 - h) / 15 : 1);
  }
  // a colour of the drawing or of the 3D model (js/jeu3d), in the house's one: r, g, b from 0 to 255, changed in c
  function teindre(c, corps, brillante){
    const r = c[0] / 255, g = c[1] / 255, b = c[2] / 255, mx = Math.max(r, g, b), mn = Math.min(r, g, b), l = (mx + mn) / 2, d = mx - mn;
    let h = 0, s = 0; if (d) { h = 60 * (mx === r ? ((g - b) / d) % 6 : mx === g ? (b - r) / d + 2 : (r - g) / d + 4); if (h < 0) h += 360; s = d / (1 - Math.abs(2 * l - 1)); }
    const w = duCorps(h, s, l); if (!w) return c;
    versRgb(corps[0], corps[1] * (brillante ? 1 : Math.min(1, .55 + s * .6)), borne(l + (corps[2] - .6) * .55 * (1 - Math.abs(2 * l - 1))));
    for (let i = 0; i < 3; i++) c[i] += (RGB[i] - c[i]) * w;
    return c;
  }

  // a shining Ombre: three painted twinkles
  function reflets(c, w, h){
    [[.18, .22, .05], [.84, .34, .035], [.26, .8, .03]].forEach(([fx, fy, fr]) => {
      const x = w * fx, y = h * fy, r = h * fr;
      c.beginPath();
      for (let i = 0; i < 8; i++) { const a = i * Math.PI / 4, rr = i % 2 ? r * .28 : r; c.lineTo(x + Math.cos(a) * rr, y + Math.sin(a) * rr); }
      c.closePath(); c.fillStyle = "#FFF6C0"; c.fill();
    });
  }
  // one frame, recoloured in place (a colour met before is not worked out again)
  function peindre(c, ox, oy, w, h, teinte, brillante, sansReflets){
    const corps = brillante ? DORE : teinte.corps;   // a shining Ombre is golden, whatever its house
    if (corps) {
      const im = c.getImageData(ox, oy, w, h), d = im.data, vus = new Map(), p = [0, 0, 0];
      for (let i = 0; i < d.length; i += 4) {
        if (!d[i + 3]) continue;
        const k = d[i] << 16 | d[i + 1] << 8 | d[i + 2]; let v = vus.get(k);
        if (v === undefined) { p[0] = d[i]; p[1] = d[i + 1]; p[2] = d[i + 2]; teindre(p, corps, brillante); vus.set(k, v = Math.round(p[0]) << 16 | Math.round(p[1]) << 8 | Math.round(p[2])); }
        d[i] = v >> 16; d[i + 1] = v >> 8 & 255; d[i + 2] = v & 255;
      }
      c.putImageData(im, ox, oy);
    }
    if (brillante && !sansReflets) { c.save(); c.translate(ox, oy); reflets(c, w, h); c.restore(); }
  }
  // the colour asked by a tinted key (« ombre~jardin », « ombre~jardin~b ») for the 3D models (js/jeu3d/commun3d.js):
  // a function changing [r, g, b], null when nothing changes
  function teinteDe(hd){
    const [, region, b] = String(hd).split("~"), brillante = b === "b", corps = brillante ? DORE : region && TEINTES[region] && TEINTES[region].corps;
    return corps ? c => teindre(c, corps, brillante) : null;
  }

  const COMBATS = [];   // the big tinted drawings made for fights: the latest three are kept (memory)
  // `ensuite`: when the other poses are painted (ms); a fight waits until its Ombre has come in (js/combat.js)
  function ombreTeinte(cle, region, {brillante = false, petit = false, ensuite = 40} = {}){
    const T = typeof JEU !== "undefined" && JEU.textures, teinte = TEINTES[region];
    if (!T || !teinte || !cle || !T.exists("hd_" + cle)) return cle;
    const nom = `${cle}~${region}${brillante ? "~b" : ""}${petit ? "~p" : ""}`;
    if (T.exists("hd_" + nom)) return nom;
    try {
      const src = T.get("hd_" + cle), img = src.getSourceImage();
      // the village shows only the small face (js/jeu/sprites_hd.js): the other small poses are never painted
      const cadres = (petit ? ["face_petit"] : ["face", "touche", "vaincu"]).filter(n => src.has(n)).map(n => src.get(n));
      if (!cadres.length) return cle;
      const W = cadres.reduce((s, f) => s + f.cutWidth + 2, 0), H = Math.max(...cadres.map(f => f.cutHeight));
      const ct = T.createCanvas("hd_" + nom, W, H);
      if (!ct) return cle;
      const c = ct.getContext();
      let x = 0;
      const places = cadres.map(f => {
        c.drawImage(img, f.cutX, f.cutY, f.cutWidth, f.cutHeight, x, 0, f.cutWidth, f.cutHeight);
        ct.add(f.name, 0, x, 0, f.cutWidth, f.cutHeight);
        const ici = x; x += f.cutWidth + 2;
        return () => peindre(c, ici, 0, f.cutWidth, f.cutHeight, teinte, brillante);
      });
      // the face at once (what is seen first); the other poses later, one per turn of the browser, so that nothing
      // stands still on the screen (a hit or a « vaincu » only comes seconds later)
      try { places[0](); }
      catch (e) { T.remove("hd_" + nom); return cle; }   // a drawing the browser will not read back: no half-made texture
      ct.refresh(); ct.setFilter(Phaser.Textures.FilterMode.LINEAR);
      places.slice(1).forEach((p, k) => setTimeout(() => {
        if (!T.exists("hd_" + nom)) return;
        try { p(); ct.refresh(); } catch (e) { /* that pose keeps its own colour */ }
      }, ensuite + 300 * k));
      if (!petit) { COMBATS.push(nom); while (COMBATS.length > 3) { const k = "hd_" + COMBATS.shift(); if (T.exists(k)) T.remove(k); } }
      return nom;
    } catch (e) { return cle; }   // the Ombre keeps its own colour
  }
  // the walk of an Ombre in its house's colour (js/jeu/sprites_hd.js): the whole sheet painted once, the light one (24 small pictures)
  function marcheTeinte(T, k, hd){
    const [, region, b] = hd.split("~"), brillante = b === "b", nom = `${k}~${region}${brillante ? "~b" : ""}`, teinte = TEINTES[region];
    if (!teinte || !(brillante || teinte.corps)) return k;
    if (T.exists(nom)) return nom;
    try {
      const src = T.get(k), img = src.getSourceImage(), ct = T.createCanvas(nom, img.width, img.height), c = ct.getContext(); c.drawImage(img, 0, 0);
      try { peindre(c, 0, 0, img.width, img.height, teinte, brillante, true); } catch (e) { T.remove(nom); return k; }
      src.getFrameNames().forEach(n => { const f = src.get(n), g = ct.add(n, 0, f.cutX, f.cutY, f.cutWidth, f.cutHeight); if (g) g.setTrim(f.realWidth, f.realHeight, f.x, f.y, f.cutWidth, f.cutHeight); });
      ct.customData = src.customData; ct.refresh(); ct.setFilter(Phaser.Textures.FilterMode.LINEAR); return nom;
    } catch (e) { return k; }
  }
  return {ombreTeinte, teinteDe, marcheTeinte};
})();
const ombreTeinte = OMBRES_REGIONS.ombreTeinte, marcheTeinte = OMBRES_REGIONS.marcheTeinte;

// golden twinkles that come and go around a shining Ombre, as long as it is there (nothing in the recette)
function scintillerOmbre(scene, s, {cadence = 380, taille = .2} = {}){
  if (TEST || !scene || !s) return null;
  const ev = scene.time.addEvent({delay: cadence, loop: true, callback: () => {
    if (!s.active) return ev.remove();
    if (!s.visible || s.alpha < .5 || calme()) return;
    const h = s.displayHeight, w = s.displayWidth, a = Math.random() * Math.PI * 2, r = .45 + Math.random() * .2;
    const x = s.x + Math.cos(a) * w * r, y = s.y - h * .5 + Math.sin(a) * h * r * .8, t = h * taille * (.7 + Math.random() * .5);
    const F = EFFETS_HD.preparer(scene, x, y, h, s.depth + .4);
    F.anime("etincelle", t, 650, (im, k, hh) => { im.setPosition(x, y - h * .06 * k).setAngle(80 * k); hh(t * Math.sin(Math.PI * k)); },
      {tint: Math.random() < .5 ? 0xFFE38A : 0xFFFFFF});
  }});
  scene.events.once("shutdown", () => ev.remove());
  return ev;
}
