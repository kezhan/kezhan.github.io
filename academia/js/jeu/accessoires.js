/* Académia : l'accessoire qu'un compagnon porte (acheté au marchand, js/marchand.js), posé sur son dessin partout où
   il se montre : au village et au combat (une image Phaser qui suit le compagnon : position, taille, respiration, saut,
   retournement, angle, pose), dans le sac et la boutique (un calque posé sur son dessin du menu, js/sprite_dom.js).
   Chaque accessoire est dessiné porté, pour chaque compagnon et chaque pose, d'après les modèles 3D
   (assets/<qualité>/accessoires/portes/<compagnon>, outils3d/dessins.js avec ACC=1) : le cadre du compagnon, élargi
   d'une marge (meta.marge, en hauteurs de cadre) ; rien à régler à la main. La feuille d'un compagnon n'est demandée
   que s'il porte quelque chose. Un accessoire changé à la boutique se voit aussitôt, partout. En 3D, c'est
   js/jeu3d/accessoires3d.js. Appelé par une ligne là où un compagnon est dessiné : porterAccessoire (Phaser),
   habillerDom (menus). */
const ACCESSOIRES = ["chapeau", "couronne", "couronne_or", "noeud", "bonnet", "lunettes", "echarpe", "papillon", "cape"];
const srcAcc = ext => `${DOSSIER_HD}/accessoires/accessoires.${ext}`;
let ACC_JSON = null, accPromesse = null;   // the sheet's frames (anchor, width), fetched once for both worlds

// the accessory a companion wears: one the child owns, else none (a damaged save never shows a stranger's hat);
// p: the child (the one playing, unless the home screen asks about another)
function accessoirePorte(famille, p = typeof P === "function" ? P() : null){
  const a = p && p.accessoires;
  const id = a && a.porte && a.porte[famille];
  return id && ACCESSOIRES.includes(id) && Array.isArray(a.possedes) && a.possedes.includes(id) ? id : null;
}
// the frames of the sheet (asked again twice when the network drops it)
function accessoiresJSON(){
  if (ACC_JSON) return Promise.resolve(ACC_JSON);
  if (!accPromesse) accPromesse = (async () => {
    for (let n = 0; n < 3; n++) {
      try { const r = await fetch(srcAcc("json") + (n ? `?essai=${n}` : "")); if (r.ok) return (ACC_JSON = await r.json()); } catch (e) {}
      await new Promise(f => setTimeout(f, 400 * (n + 1)));
    }
    accPromesse = null; return null;
  })();
  return accPromesse;
}
// a companion's sheet of worn accessories: its frames and margin, fetched once
const PORTES = {}, srcPorte = (cle, ext, marche) => `${DOSSIER_HD}/accessoires/${marche ? "marches" : "portes"}/${cle}.${ext}`;
function portesJSON(cle){
  return PORTES[cle] || (PORTES[cle] = (async () => {
    for (let n = 0; n < 3; n++) {
      try { const r = await fetch(srcPorte(cle, "json") + (n ? `?essai=${n}` : "")); if (r.ok) return await r.json(); } catch (e) {}
      await new Promise(f => setTimeout(f, 400 * (n + 1)));
    }
    delete PORTES[cle]; return null;
  })());
}

// ---- in Phaser: an image that follows the companion's sprite, frame after frame
function chargerPorte(scene, cle, fini, marche){
  const k = (marche ? "accm_" : "acc_") + cle;
  if (scene.textures.exists(k)) return fini();
  const ev = Phaser.Textures.Events.ADD_KEY + k, arrive = () => { if (scene.sys.isActive() || scene.sys.isSleeping()) fini(); };
  scene.textures.once(ev, arrive);
  scene.events.once("shutdown", () => scene.textures.off(ev, arrive));
  const d = scene.accDemandes || (scene.accDemandes = new Set());
  if (d.has(k)) return;   // asked once per scene at a time (a companion redrawn meanwhile waits for the same sheet)
  d.add(k);
  scene.load.atlas(k, srcPorte(cle, "webp", marche), srcPorte(cle, "json", marche));
  scene.load.once("complete", () => d.delete(k));
  if (!scene.load.isLoading()) scene.load.start();
}
// the accessory worn by companion c, on its sprite s (village: face_petit…, fight: dos, touche…); the image goes with
// the sprite, and hides when the companion shows in volume (s.en3d, js/jeu3d/combat3d.js)
function porterAccessoire(scene, s, c){
  if (!scene || !s || !c) return;
  let im = null, demande = "", marge = 0;
  const finir = () => { s.porteEnMarche = undefined; scene.events.off("postupdate", suivre); if (im) im.destroy(); im = null; };
  const suivre = () => {
    if (!s.active || !s.scene) return finir();
    const id = accessoirePorte(c.famille), cle = s.hd, va = !!s.allure, k = (va ? "accm_" : "acc_") + cle, village = scene.scene.key === "monde";
    s.porteEnMarche = !id || scene.textures.exists("accm_" + cle);      // it walks (sprites_hd.js) once what it wears walks too
    if (id && demande !== cle && dessine(s)) {
      demande = cle; marge = 0;
      if (village && !(typeof VUE === "object" && VUE.en3d())) chargerPorte(scene, cle, () => { const t = scene.textures.get("accm_" + cle); if (t) t.setFilter(Phaser.Textures.FilterMode.LINEAR); }, true);
      Promise.all([portesJSON(cle), new Promise(ok => chargerPorte(scene, cle, ok))]).then(([j]) => {
        if (!j || demande !== cle || !scene.textures.exists(k)) return;
        scene.textures.get(k).setFilter(Phaser.Textures.FilterMode.LINEAR); marge = j.meta.marge;
      });
    }
    const nom = id && marge && demande === cle && dessine(s) ? `${id}_${s.frame.name}` : "";
    if (!nom || !scene.textures.get(k).has(nom)) { if (im) im.setVisible(false); return; }
    if (!im) im = scene.add.image(0, 0, k, nom);
    if (im.texture.key !== k || im.frame.name !== nom) im.setTexture(k, nom);
    // the feet of the companion, in its frame made larger by the margin on every side
    im.setOrigin(.5, (1 + marge) / (1 + 2 * marge)).setPosition(s.x, s.y).setScale(s.scaleX, s.scaleY).setFlipX(s.flipX).setAngle(s.angle)
      .setAlpha(s.alpha).setVisible(s.visible && !s.en3d).setDepth(s.depth + .1);
  };
  scene.events.on("postupdate", suivre);
  scene.events.once("shutdown", finir);
}

// ---- in the menus: the companion's drawing (imageHD) in a box with the accessory over it; the whole fits the height
// asked (a tall hat makes the companion a little smaller, never out of its card). acc: the accessory shown (a try-on at
// the shop), else the one it wears
function habillerDom(fig, c, acc){
  const id = acc === undefined ? accessoirePorte(c.famille) : acc;
  if (!id || !ACCESSOIRES.includes(id)) return fig;
  const cle = cleDe(c), h = parseFloat(fig.style.getPropertyValue("--h")) || 96;
  const boite = el("div", "habille" + (fig.classList.contains("vivant") ? " vivant" : ""));
  boite.dataset.accessoire = id;
  fig.classList.remove("vivant");
  boite.style.height = h + "px"; boite.style.aspectRatio = ".8";
  boite.append(fig);
  portesJSON(cle).then(j => {
    const f = j && j.frames[id + "_face"];
    if (!f) return;
    // the accessory in fractions of the companion's frame, then the box around both
    const {x, y, w, h: hh} = f.frame, H = f.sourceSize.h / (1 + 2 * j.meta.marge), W = f.sourceSize.w - 2 * j.meta.marge * H, m = j.meta.marge * H;
    const b = [(f.spriteSourceSize.x - m) / W, (f.spriteSourceSize.y - m) / H, w / W, hh / H];
    const x0 = Math.min(0, b[0]), y0 = Math.min(0, b[1]), lw = Math.max(1, b[0] + b[2]) - x0, lh = Math.max(1, b[1] + b[3]) - y0, pc = (v, t) => `${100 * v / t}%`;
    boite.style.aspectRatio = `${lw * W} / ${lh * H}`;
    Object.assign(fig.style, {position: "absolute", left: pc(-x0, lw), top: pc(-y0, lh), width: pc(1, lw), height: pc(1, lh)});
    const S = j.meta.size, d = el("div", "acc-couche"), part = (o, total, cadre) => total > cadre ? 100 * o / (total - cadre) : 0;
    Object.assign(d.style, {left: pc(b[0] - x0, lw), top: pc(b[1] - y0, lh), width: pc(b[2], lw), height: pc(b[3], lh),
      backgroundImage: `url(${srcPorte(cle, "webp")})`, backgroundSize: `${100 * S.w / w}% ${100 * S.h / hh}%`,
      backgroundPosition: `${part(x, S.w, w)}% ${part(y, S.h, hh)}%`});
    boite.append(d);
  });
  return boite;
}
// an accessory alone in a menu (the shop's shelf): its front view, the cape seen from the back (its star); its size
// comes from the stylesheet (--acc-h: its height, never wider than its box), its shape from its drawing (--a)
function accessoireDom(id){
  const d = el("div", "acc-seul");
  d.dataset.accessoire = id;
  const nom = id === "cape" ? "cape_dos" : id + "_face";
  accessoiresJSON().then(j => {
    const fr = j && j.frames[nom];
    if (!fr) return;
    const {x, y, w, h} = fr.frame, S = j.meta.size, part = (o, total, cadre) => total > cadre ? 100 * o / (total - cadre) : 0;
    d.style.setProperty("--a", (w / h).toFixed(4));
    Object.assign(d.style, {backgroundImage: `url(${srcAcc("webp")})`,
      backgroundSize: `${100 * S.w / w}% ${100 * S.h / h}%`, backgroundPosition: `${part(x, S.w, w)}% ${part(y, S.h, h)}%`});
  });
  return d;
}
