/* L'ami de L'école des langues en volume : le modèle d'Académia, posé à la place exacte de son dessin.
   Rien n'est téléchargé avant la première leçon. Sans 3D, sans modèle ou sur un appareil trop lent, le dessin reste.
     montre(hote, cle, or)   hote contient le dessin <img> ; la toile se pose dessus dès que le modèle est prêt
     geste(g)                "joie", "parle", "repos", "cherche" (il tourne la tête), "attaque" (son geste de famille)            */
import {THREE} from "../academia/js/jeu3d/commun3d.js";
import {creerCreature, CREATURES3D} from "../academia/js/jeu3d/creatures3d.js";
const T0 = 256, prets = {}, COUPS = {leiwchen: "rugit", barli: "pietine", plumix: "vol", long: "vol"}, BREFS = ["joie", "touche", "attaque"], FORCE = /[?&]ami3d\b/.test(location.search);
let R = null, scene, cam, perdu = false, hote = null, cle = "", voulu = 0, m = null, vu = null, boucle = 0, avant = 0, fond = "repos", px = 2, lents = 0, images = 0, cote = 0, tour = 0;
function rendu(){
  if (R) return;
  R = new THREE.WebGLRenderer({antialias: true, alpha: true, preserveDrawingBuffer: true}); R.outputColorSpace = THREE.SRGBColorSpace; R.toneMapping = THREE.NoToneMapping; R.setClearColor(0, 0); R.setPixelRatio(1);
  R.domElement.className = "ami3d"; R.domElement.addEventListener("webglcontextlost", e => { e.preventDefault(); renonce(); });
  scene = new THREE.Scene(); const l = new THREE.DirectionalLight("#fff1d6", 2.5), dos = new THREE.DirectionalLight("#bcd4ff", 1.2); l.position.set(-3, 6, 5); dos.position.set(3, 4, -5);
  scene.add(l, dos, new THREE.HemisphereLight("#eef6ff", "#a9b7a0", 1.7)); cam = new THREE.PerspectiveCamera(22, 1, .1, 60);
}
// trop lent, ou carte graphique perdue : on rend sa place au dessin, pour toute la visite
function renonce(){ perdu = true; cache(); try { sessionStorage.setItem("ami3d", "non"); } catch (e) { /* sans mémoire */ } }
function cache(){ cancelAnimationFrame(boucle); boucle = 0; if (hote) hote.classList.remove("en3d"); if (R) R.domElement.remove(); if (m) scene.remove(m.objet); hote = m = null; cle = ""; voulu++; }
const creature = c => prets[c] || (prets[c] = creerCreature(c).then(x => { if (!x) delete prets[c]; return x; }, () => { delete prets[c]; return null; }));
export const possible = () => { if (perdu) return false; try { if (!FORCE && sessionStorage.getItem("ami3d") === "non") return false; } catch (e) { /* sans mémoire */ } return !!window.WebGL2RenderingContext; };
export const prepare = c => { if (possible() && CREATURES3D.includes(c)) creature(c); };
export const la = (h, c) => !!m && hote === h && cle === c && R.domElement.parentNode === h;
function peindre(){
  const h = m.hauteur, d = h * 1.15 / Math.tan(11 * Math.PI / 180);
  m.objet.rotation.y = .32 + tour; cam.position.set(0, h * .55 + d * .16, d * .985); cam.lookAt(0, h * .55, 0); R.render(scene, cam);
}
// la place que prend vraiment le dessin du modèle dans le carré, lue une fois : gauche, droite, bas, haut
function mesurer(){
  const g = R.getContext(), p = new Uint8Array(T0 * T0 * 4); g.readPixels(0, 0, T0, T0, g.RGBA, g.UNSIGNED_BYTE, p); let a = T0, b = 0, c = T0, e = 0;
  for (let y = 0; y < T0; y++) for (let x = 0; x < T0; x++) if (p[(y * T0 + x) * 4 + 3] > 60) { if (x < a) a = x; if (x > b) b = x; if (y < c) c = y; if (y > e) e = y; }
  return b > a && e > c ? [a / T0, (b + 1) / T0, c / T0, (e + 1) / T0] : null;
}
// aussi grand que le dessin, les pieds au même endroit
function placer(){
  const im = hote && hote.querySelector("img"); if (!im || !im.naturalWidth || !im.offsetWidth || !vu) return;
  const k = Math.min(im.offsetWidth / im.naturalWidth, im.offsetHeight / im.naturalHeight), l = im.naturalWidth * k, h = im.naturalHeight * k, c = Math.min(h / (vu[3] - vu[2]), l * 1.3 / (vu[1] - vu[0])), t = R.domElement, bas = im.offsetTop + im.offsetHeight;
  const n = Math.round(Math.min(1000, c * Math.min(devicePixelRatio || 1, px))), part = Math.min(1, 1.02 - vu[2]), pn = Math.round(n * part);      // rien sous les pieds : la page ne s'allonge pas
  if (n !== cote || t.height !== pn) { R.setSize(cote = n, pn, false); cam.setViewOffset(n, n, 0, 0, n, pn); }
  t.style.width = c + "px"; t.style.height = c * part + "px"; t.style.left = im.offsetLeft + im.offsetWidth / 2 - c * (vu[0] + vu[1]) / 2 + "px"; t.style.top = bas - c * (1 - vu[2]) + "px";
}
function image(t){
  boucle = 0; if (!m || document.hidden || !R.domElement.isConnected || !hote.offsetWidth) return;
  const reel = t - avant, dt = Math.min(.05, Math.max(.001, reel / 1000)); avant = t; boucle = requestAnimationFrame(image);
  if (!BREFS.includes(m.geste()) && m.geste() !== fond) m.jouer(fond);
  if (tour) tour = Math.max(0, tour - dt * 7); m.temps(dt); if (images % 30 === 0) placer(); peindre();
  if (++images > 15 && reel < 600 && !FORCE) { lents = reel > 48 ? lents + 1 : Math.max(0, lents - 1); if (lents > 30) { lents = 0; images = 1; if (px > 1) { px = 1; window.POIL_MAX = 5; placer(); } else renonce(); } }
}
function anime(){ if (!boucle && m) { avant = performance.now(); images = Math.min(images, 1); boucle = requestAnimationFrame(image); } }
export async function montre(h, c, or){
  if (!possible() || !CREATURES3D.includes(c)) return false;
  if (la(h, c)) { anime(); return true; }
  const n = ++voulu, x = await creature(c); if (!x || n !== voulu || !h.isConnected) return false;
  const im = h.querySelector("img"); if (!im) return false; try { await im.decode(); } catch (e) { /* on placera à l'image suivante */ } if (n !== voulu || !h.isConnected || perdu) return false;
  try {
    rendu(); if (m) scene.remove(m.objet); if (hote) hote.classList.remove("en3d"); m = x; hote = h; cle = c; scene.add(m.objet); m.jouer("repos"); m.temps(.016); tour = 0;
    R.setSize(cote = T0, T0, false); cam.clearViewOffset(); peindre(); vu = mesurer(); if (!vu) { renonce(); return false; }
    R.domElement.classList.toggle("legende", !!or); h.appendChild(R.domElement); placer(); peindre(); h.classList.add("en3d"); images = 0; lents = 0; anime(); return true;
  } catch (e) { renonce(); return false; }
}
export function geste(g){
  if (!m) return; if (g === "parle" || g === "repos" || g === "console") { fond = g; return; }
  if (g === "cherche") { fond = "repos"; m.jouer("repos"); m.vie("tourne"); }
  else if (g === "attaque") m.jouer("attaque", {style: COUPS[cle.replace(/\d$/, "")] || "", duree: 1.5, lance: .5});
  else { m.jouer("repos"); m.jouer(g); }
}
export const tourne = () => { if (!matchMedia("(prefers-reduced-motion: reduce)").matches) tour = Math.PI * 2; };
export {cache};
document.addEventListener("visibilitychange", () => { if (!document.hidden) anime(); });
addEventListener("resize", () => { if (m) placer(); });
