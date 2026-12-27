/* Académia en 3D : les grands bâtiments (la carte et les règles : js/jeu/grand_batiment.js ; le moteur : monde3d.js).
   Chaque maison a son fichier, batiment_<région>.js : THEME (ses couleurs), CHOSES (ses quatre choses en volume), construire(B).
   creerBatiment(scene) rend {objet, sols (ce qui se marche, pour le doigt), touchables, choses3D, haut(x, z), maj(dt, heros, camera), ciel}.
   B : G (le groupe), T (les couleurs), poser, sensible (la case qu'un toucher vise), part(id) (où en est un passage), suivre(f) (appelée
   à chaque image avec {t, dt, calme, va, ouverte, heros, cam}), bas (murs qui s'abaissent quand le héros passe derrière), cotes (murs de
   côté, qui disparaissent quand la vue tourne derrière eux), sols (des sols qui bougent : [x0, x1, z0, z1, hauteur()]). */
import {calme3D} from "./commun3d.js";
import {THREE, etoile, piece, lisser} from "./batiment_outils.js";

export async function creerBatiment(scene){
  const region = scene.interieur, D = await import(`./batiment_${region}.js`), plan = GRANDS[region].plan, T = D.THEME, G = new THREE.Group(), touchables = [], choses3D = new Set(), suivis = [];
  const sensible = (g, x, y) => { g.userData.tuile = [x, y]; touchables.push(g); return g; }, poser = g => { G.add(g); return g; }, part = id => partPassage(passage(id, region), region);
  const B = {G, T, region, plan, poser, sensible, part, suivre: f => suivis.push(f), bas: [], cotes: [], sols: []};
  await D.construire(B);
  // the things of the house
  scene.carte.choses.forEach(c => { const f = D.CHOSES[c.id]; if (!f) return; choses3D.add(`mi_chose_${region}_${c.id}`); const g = piece(A => f(A, T)); g.position.set(c.x + 1, hauteurCase(c.x, c.y), c.y + .45); G.add(g); sensible(g, c.x, c.y); });
  // the star over the passage waited for
  const astre = piece(A => A.forme(etoile(.34, 5, .5), "#FFD54A", {ep: .14, b: .03, z: -.07, mat: "lueur"}), {jette: false}); G.add(astre);
  /* what the finger walks on */
  const nul = new THREE.MeshBasicMaterial({visible: false}), sols = [];
  const sol = (x0, x1, z0, z1, y0, y1) => { const g = new THREE.BufferGeometry(); g.setAttribute("position", new THREE.Float32BufferAttribute([x0, y1, z0, x1, y1, z0, x0, y0, z1, x1, y0, z1], 3)); g.setIndex([0, 2, 1, 1, 2, 3]); const m = new THREE.Mesh(g, nul); sols.push(m); G.add(m); };
  plan.sols.forEach(([x0, x1, z0, z1, h]) => sol(x0, x1, z0, z1, h, h)); plan.pentes.forEach(p => sol(p.x0, p.x1, p.y0, p.y1, p.h0, p.h1));
  B.sols.forEach(([x0, x1, z0, z1, h]) => { sol(x0, x1, z0, z1, 0, 0); const m = sols[sols.length - 1]; suivis.push(() => { m.position.y = h(); }); });      // a floor that moves

  let t = 0, neuf = true;
  function maj(dt, heros, cam){
    const calme = calme3D(); t += dt; const va = (a, b, k) => neuf || calme ? b : lisser(a, b, k, dt), ouverte = !!(scene.maison && scene.maison.ouverte && scene.maison.ouverte());
    B.bas.forEach(b => { b.e = va(b.e, heros.z < b.z && heros.z > b.z - 5 ? .24 : 1, 7); b.g.scale.y = b.e; });
    B.cotes.forEach(c => { c.g.visible = c.s < 0 ? cam.position.x > c.x - .4 : cam.position.x < c.x + .4; });
    const o = {t, dt, calme, va, ouverte, heros, cam}; suivis.forEach(f => f(o));
    const s = passageSuivant(region); astre.visible = !!s; if (s) { const x = s.x + s.w / 2, z = s.y + s.h / 2, y = hauteurCase(s.x, s.y + s.h - .5); astre.position.set(x, y + (s.astre || 2.1) + (calme ? 0 : Math.sin(t * 2.4) * .12), z + (s.id === "porte" ? .4 : 0)); astre.rotation.y = calme ? 0 : Math.sin(t * 1.5) * .7; }
    neuf = false;
  }
  return {objet: G, sols, touchables, choses3D, maj, haut: hauteurCase, ciel: T.ciel, fin(){ G.traverse(m => { if (m.isMesh && m.geometry && !(m.material && m.material.map)) m.geometry.dispose(); }); }};
}
