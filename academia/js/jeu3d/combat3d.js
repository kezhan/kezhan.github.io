/* Académia en 3D : les deux créatures d'un combat, en volume. La scène (js/jeu/scene_combat.js) garde ses dessins pour tout
   régler (place, sauts, tremblements, transparence) ; ici, chaque dessin cède sa place à une image du modèle, refaite à
   chaque instant, rangée au même endroit parmi les effets. Sans modèle, le dessin reste. */
import {THREE, teinter} from "./commun3d.js";
import {creerCreature, CREATURES3D} from "./creatures3d.js";
import {habiller} from "./accessoires3d.js";
const T = 512, CLE = "combat3d", GESTE = {joie: "joie", touche: "touche", fatigue: "fatigue", vaincu: "console"};
let R = null, C = null;
function rendu(){
  if (R) return R;
  R = new THREE.WebGLRenderer({antialias: true, alpha: true, preserveDrawingBuffer: true}); R.setPixelRatio(1); R.setSize(T * 2, T, false);
  R.outputColorSpace = THREE.SRGBColorSpace; R.toneMapping = THREE.NoToneMapping; R.setClearColor(0, 0); R.autoClear = false;
  return R;
}
function preparer(scene){
  rendu(); const t = scene.textures; if (t.exists(CLE)) t.remove(CLE);
  const toile = document.createElement("canvas"); toile.width = T * 2; toile.height = T;      // the engine wants a plain canvas
  const tex = t.addCanvas(CLE, toile); if (!tex) return null; tex.add("lui", 0, 0, 0, T, T); tex.add("moi", 0, T, 0, T, T);
  const s = new THREE.Scene(), l = new THREE.DirectionalLight("#fff1d6", 2.5); l.position.set(-3, 6, 5);
  const dos = new THREE.DirectionalLight("#bcd4ff", 1.2); dos.position.set(3, 4, -5); s.add(l, dos, new THREE.HemisphereLight("#eef6ff", "#a9b7a0", 1.7));
  return {scene, tex, x: toile.getContext("2d"), s, cam: new THREE.PerspectiveCamera(22, 1, .1, 60), k: {}};
}
function suivre(nom){
  const s = C.scene[nom]; let e = C.k[nom]; if (!s || !s.active) return;
  if (!e || e.s !== s || e.cle !== s.hd) {
    if (e) { if (e.im && e.im.active) e.im.destroy(); }
    e = C.k[nom] = {s, cle: s.hd, m: null, im: null}; const c = String(s.hd).split("~")[0];
    if (CREATURES3D.includes(c)) creerCreature(c).then(m => { if (m && C && C.k[nom] === e && s.active) { e.m = teinter(m, s.hd); e.im = C.scene.add.image(s.x, s.y, CLE, nom); s.renderWebGL = () => {}; s.en3d = true; s.im3d = e.im; const f = /^([a-z]+)[123]$/.exec(c), id = f && accessoirePorte(f[1]); if (id) habiller(m, c, id); } }, () => {});
  }
  return e.m && e;
}
const DUREE = 1 / 60;
// appareil lent (moins de 40 images par seconde en moyenne) : les modèles ne se redessinent qu'une image sur deux, et leur place suit toujours
let lenteur = 1 / 60, reste = 0, saute = false;
function dessiner(e, nom, dt, refaire){
  const {s, m, im} = e, h = m.hauteur, cadre = h * 2.1, haut = e.haut || (e.haut = Math.max(h, new THREE.Box3().setFromObject(m.objet, true).max.y)), d = cadre / 2 / Math.tan(11 * Math.PI / 180), g = s.pose3d || GESTE[String(s.frame.name).replace("_petit", "")];
  if (g !== e.g) { e.g = g; m.jouer(g || "repos"); } if (s.geste3d && s.geste3d !== e.a) { e.a = s.geste3d; m.jouer("attaque", e.a); } if (refaire) m.temps(dt);
  if (refaire) {
  // seen as its drawing stands: the Ombre faces us, our companion shows its back and looks toward it
  m.objet.rotation.y = (nom === "moi" ? Math.PI - .5 : -.35) + (s.tour || 0) * 2 * Math.PI;
  C.s.add(m.objet); C.cam.position.set(0, h * .5 + d * .2, d * .98); C.cam.lookAt(0, h * .5, 0);
  const x = nom === "lui" ? 0 : T; R.setViewport(x, 0, T, T); R.setScissor(x, 0, T, T); R.setScissorTest(true); R.clear(); R.render(C.s, C.cam); C.s.remove(m.objet);
  }
  const k = s.displayHeight / (T * haut / cadre), pied = .5 + h * .5 / cadre;
  im.setOrigin(.5, pied).setPosition(s.x, s.y).setScale(k * Math.abs(s.scaleX / (s.scaleY || 1)), k).setAngle(s.angle).setDepth(s.depth).setAlpha(s.alpha).setVisible(s.visible);
}
export function combat(scene, dt){
  if (!C || C.scene !== scene || C.lui0 !== scene.lui) { C = preparer(scene); if (!C) return; C.lui0 = scene.lui; scene.events.once("shutdown", () => { C = null; }); }
  dt = dt || DUREE; lenteur += (Math.min(dt, .2) - lenteur) * .03; reste += dt; saute = lenteur > 1 / 40 && !saute; const refaire = !saute, pas = reste; if (refaire) reste = 0;
  let vu = false; ["lui", "moi"].forEach(n => { const e = suivre(n); if (e) { const neuf = !e.fait; dessiner(e, n, refaire ? pas : DUREE, refaire || neuf); e.fait = true; vu = true; if (neuf) C.neuf = true; } });
  if (vu && (refaire || C.neuf)) { C.neuf = false; C.x.clearRect(0, 0, T * 2, T); C.x.drawImage(R.domElement, 0, 0); C.tex.refresh(); }
}
