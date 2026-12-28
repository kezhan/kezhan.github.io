/* Académia en 3D : une île de l'archipel des jeux (carte et règles : js/jeu/archipel.js ; le moteur : monde3d.js).
   Les bâtiments sont ceux de l'île des jeux (../ile-des-jeux/modeles/ile.glb, objets « lieu_<nom> »), les arbres aussi : rien n'est
   refait. L'île, sa plage, ses chemins, ses deux ponts et son quai sont faits ici, aux couleurs de l'île (sol, couleur, jeux/monde.js).
   creerArchipel(scene) rend la même chose que creerBatiment (batiment3d.js). */
import {calme3D} from "./commun3d.js";
import {THREE, melange, hasard3D, PI, piece, eau, rampe} from "./batiment_outils.js";
import {GLTFLoader} from "../../../ile-des-jeux/lib/GLTFLoader.js";
const TAILLE = .92, SABLE = "#F2DBA6", BOIS = {bois: "#6E4A35", boisClair: "#B0794C", vif: "#E0A24E"}, PLANCHES = ["#D9A873", "#CD9A64", "#E2B580"];
let modeles = null;
const base = new URL("../../../ile-des-jeux/modeles/", import.meta.url);
const octets = async n => { const r = await fetch(new URL(n, base)); if (!r.ok) throw new Error(n + " " + r.status); return r.arrayBuffer(); };
async function lireModele(){      // the packed file weighs half as much; some servers unpack it on the way (first two bytes)
  if (typeof DecompressionStream !== "function") return octets("ile.glb");
  try { const o = await octets("ile.glb.gz"), d = new Uint8Array(o, 0, 2); return d[0] === 0x1f && d[1] === 0x8b ? await new Response(new Blob([o]).stream().pipeThrough(new DecompressionStream("gzip"))).arrayBuffer() : o; } catch (e) { return octets("ile.glb"); }
}
const chargerModeles = () => modeles = modeles || lireModele().then(o => new Promise((ok, non) => new GLTFLoader().parse(o, "", ok, non))).then(g => { const m = new Map(); g.scene.traverse(o => m.set(o.name, o)); return m; }).catch(e => { modeles = null; throw e; });
const MAT = new THREE.MeshLambertMaterial({vertexColors: true, side: THREE.DoubleSide, flatShading: true});

// a name on its white pill, always facing us
function plaque(texte, couleur){
  const t = document.createElement("canvas"), c = t.getContext("2d"), f = "700 44px Gabarito, Fredoka, sans-serif"; c.font = f;
  const mots = texte.split(" "), l = [""]; mots.forEach(m => { const k = l.length - 1; if (l[k] && c.measureText(l[k] + " " + m).width > 400) l.push(m); else l[k] += (l[k] ? " " : "") + m; });
  const w = Math.max(...l.map(x => c.measureText(x).width)) + 64, h = l.length * 50 + 34; t.width = w; t.height = h; c.font = f; c.textAlign = "center"; c.textBaseline = "middle";
  c.fillStyle = "#FFFFFF"; c.beginPath(); c.roundRect(3, 3, w - 6, h - 6, 34); c.fill(); c.lineWidth = 6; c.strokeStyle = couleur; c.stroke(); c.fillStyle = "#14304A"; l.forEach((x, i) => c.fillText(x, w / 2, 17 + 25 + i * 50));
  const x = new THREE.CanvasTexture(t); x.colorSpace = THREE.SRGBColorSpace; x.anisotropy = 4;
  const s = new THREE.Sprite(new THREE.SpriteMaterial({map: x, transparent: true, depthTest: false, fog: false})); s.scale.set(w / 95, h / 95, 1); s.renderOrder = 6; return s;
}
// the picture of the next island, on a board at the head of its bridge
function panneau(id){
  const t = new THREE.TextureLoader().load(new URL(`../../../jeux/monde/ilot-${id}.webp`, import.meta.url).href); t.colorSpace = THREE.SRGBColorSpace;
  const g = new THREE.Group(), m = new THREE.Mesh(new THREE.PlaneGeometry(2.3, 1.72), new THREE.MeshBasicMaterial({map: t, transparent: true})); m.position.set(0, 2.05, .13);
  g.add(piece(A => { [-1, 1].forEach(s => A.boite(s * .95, 0, 0, .18, 1.5, .18, BOIS.bois, {b: .03})); A.boite(0, 1.02, 0, 2.8, 2.05, .16, BOIS.boisClair, {b: .06}).boite(0, 1.12, .07, 2.56, 1.85, .06, "#BFE8F5", {b: .03}); }), m); g.rotation.x = -.12; return g;
}
export async function creerArchipel(scene){
  const carte = scene.carte, I = ileDe(scene.archipel), herbe = I.sol || "#7CC860", G = new THREE.Group(), touchables = [], suivis = [], [L, H] = ARCHIPEL.taille, [cx, cz] = ARCHIPEL.centre, h = hasard3D(I.id.length * 31 + I.id.charCodeAt(0));
  const M = await chargerModeles(), poser = g => { G.add(g); return g; }, sensible = (g, x, y) => { g.userData.tuile = [x, y]; touchables.push(g); return g; }, B = {poser, suivre: f => suivis.push(f)};
  eau(B, cx, cz, 190, 170, -.62, "#46B9DE", {opacite: .86, houle: 2.2}); poser(piece(A => A.boite(cx, -4, cz, 220, .3, 200, "#2C8FBF", {b: 0}), {jette: false}));

  /* the ground: grass, a soft edge, the beach, then under the water. A ray from the middle, a ring after the other */
  const N = 96, onde = a => 1 + .018 * Math.sin(a * 5 + I.id.length) + .014 * Math.sin(a * 9 + 1.3), rayon = a => { const c = Math.abs(Math.cos(a)) / ARCHIPEL.rayons[0], s = Math.abs(Math.sin(a)) / ARCHIPEL.rayons[1]; return Math.pow(Math.pow(c, 3.4) + Math.pow(s, 3.4), -1 / 3.4) * onde(a); };
  const anneaux = [[0, 0, herbe], [.5, 0, herbe], [.93, 0, herbe], [.985, -.03, melange(herbe, SABLE, .45)], [1.01, -.09, SABLE], [1.09, -.34, SABLE], [1.16, -.7, "#D9BB84"], [1.3, -2.6, "#8FB7A0"]];
  poser(piece(A => A.surface((u, v) => { const a = u * PI * 2, k = v * (anneaux.length - 1), i = Math.min(anneaux.length - 2, Math.floor(k)), f = k - i, r = (anneaux[i][0] + (anneaux[i + 1][0] - anneaux[i][0]) * f) * rayon(a), y = anneaux[i][1] + (anneaux[i + 1][1] - anneaux[i][1]) * f; return [cx + Math.cos(a) * r, y, cz + Math.sin(a) * r]; }, N, anneaux.length - 1, (u, v) => anneaux[Math.round(v * (anneaux.length - 1))][2], {dos: SABLE}), {jette: false}));
  // the ways: the high street from bridge to bridge, the one of the landing stage, a paved spot before each door
  const chemin = "#EBD5A2", p = ARCHIPEL.pont + 1;
  const pose = (A, x, z, w, d, y = .012) => A.boite(x, y - .03, z, w, .04, d, chemin, {b: .012});
  const rues = [...new Set(carte.batiments.map(b => b.y0 + 6))];
  poser(piece(A => {
    const H1 = hasard3D(5); rues.forEach((z, k) => pose(A, cx, z, 33, 1.9, .012 + k * .001)); pose(A, cx, cz + 3, 2.2, 28, .016); [-1, 1].forEach(s => pose(A, cx + s * 18, p, 7, 1.9, .018)); [-1, 1].forEach(s => pose(A, cx + s * 14.8, cz + 2, 1.9, 13, .014));
    carte.batiments.forEach(b => { A.cyl(b.x, -.02, b.z, 3.75, .05, modeleJeu(b.jeu) === "port" ? "#5CC4E6" : melange(herbe, "#ffffff", .22), {n: 28}); });
    for (let i = 0; i < 90; i++) { const x = 3 + h() * (L - 6), z = 3 + h() * (H - 8); if (bordIle(x, z) > .92 || rues.some(r => Math.abs(z - r) < 1.4) || Math.abs(x - cx) < 1.6 || carte.batiments.some(b => Math.abs(x - b.x) < 3.6 && Math.abs(z - b.z) < 3.2)) continue; if (i % 3) A.fleurette([x, .12, z], [0, 1, .3], .15, ["#FFFFFF", "#FFD54A", "#F48FB1", I.couleur][i % 4]); else A.boule(x, .08, z, [.34, .2, .3], melange(herbe, "#2E7D3A", .35), {n: 1, haut: melange(herbe, "#ffffff", .3)}); }
    for (let i = 0; i < 26; i++) { const a = H1() * PI * 2, r = rayon(a) * 1.045; if (Math.abs(Math.sin(a)) < .16 || Math.sin(a) > .94) continue; A.boule(cx + Math.cos(a) * r, -.2, cz + Math.sin(a) * r, [.3 + H1() * .4, .26 + H1() * .3, .3 + H1() * .3], "#9A94AE", {n: 1, haut: "#D0CADF"}); }
  }));

  /* the bridges and their boards, the landing stage and the boat */
  const tablier = (A, x0, x1, z0, z1, long) => { const n = Math.round((long ? x1 - x0 : z1 - z0) / .5); for (let i = 0; i < n; i++) long ? A.boite(x0 + (i + .5) * (x1 - x0) / n, -.04, (z0 + z1) / 2, (x1 - x0) / n - .04, .09, z1 - z0, PLANCHES[i % 3], {b: .015}) : A.boite((x0 + x1) / 2, -.04, z0 + (i + .5) * (z1 - z0) / n, x1 - x0, .09, (z1 - z0) / n - .04, PLANCHES[i % 3], {b: .015}); };
  poser(piece(A => {
    [[-7, 3.6], [L - 3.6, L + 7]].forEach(([a, b]) => { tablier(A, a, b, p - 1.1, p + 1.1, true); [-1.15, 1.15].forEach(d => rampe(A, BOIS, a, p + d, b, p + d, 0)); for (let x = a + 1; x < b; x += 2.4) [-1, 1].forEach(d => A.cyl(x, -2.6, p + d, .16, 2.6, BOIS.bois, {n: 8})); });
    tablier(A, 22.9, 25.1, 36.6, 44.4, false); [22.9, 25.1].forEach(x => [38.5, 41, 43.9].forEach(z => A.cyl(x, -2.6, z, .17, 3.2, BOIS.bois, {n: 8}).cyl(x, .5, z, .21, .14, "#F6C445", {n: 8})));
  }));
  [[-1, 3.9], [1, L - 3.9]].forEach(([s, x]) => { const v = voisine(I.id, s), g = panneau(v.id), n = plaque(v.nom, v.couleur); g.position.set(x, 0, p - 2.1); n.position.set(0, 3.75, 0); g.add(n); poser(g); sensible(g, s < 0 ? 0 : L - 1, ARCHIPEL.pont); });
  const barque = poser(piece(A => { const c = (u, y) => { const t = Math.abs(u - .5) * 2; return .95 * Math.pow(1 - Math.pow(t, 2.4), .6) * (.62 + .38 * y); }; [1, -1].forEach(s => A.surface((u, v) => { const w = s > 0 ? u : 1 - u; return [s * c(w, v), -.35 + v * .95 + Math.pow(Math.abs(w - .5) * 2, 3) * .35, (w - .5) * 4.4]; }, 22, 5, (u, v) => v > .75 ? "#FFFFFF" : I.couleur, {dos: "#A9703F"})); [-1, .1, 1.1].forEach(z => A.boite(0, .16, z, 1.5, .1, .42, PLANCHES[0], {b: .02})); A.tige([-.9, .5, .2], [-2, -.3, .7], .05, BOIS.bois); })); barque.position.set(27, -.45, 41.5); sensible(barque, 24, H - 1);
  suivis.push(o => { if (!o.calme) { barque.position.y = -.45 + Math.sin(o.t * 1.3) * .06; barque.rotation.z = Math.sin(o.t * 1.1) * .04; } });

  /* the buildings */
  const noms = [];
  carte.batiments.forEach((b, i) => {
    const o = M.get("lieu_" + modeleJeu(b.jeu)) || M.get("lieu_ecole"), g = o.clone(true); g.position.set(0, 0, 0); g.rotation.set(0, 0, 0); g.scale.set(1, 1, 1);
    const mat = MAT.clone(), bo = new THREE.Box3().setFromObject(g), t = bo.getSize(new THREE.Vector3()), c = bo.getCenter(new THREE.Vector3()), e = Math.min(TAILLE, 6.8 / t.x, 6 / t.z), T = new THREE.Group(); g.position.set(-c.x, .02, -c.z); T.add(g); T.scale.setScalar(e); T.position.set(b.x, 0, b.z);
    T.traverse(m => { if (m.isMesh) { m.material = mat; m.castShadow = m.receiveShadow = true; if (/^tourne_/.test(m.name)) suivis.push(o => { if (!o.calme) { if (/moulin|eolienne|gardiens|roue/.test(m.name)) m.rotation.z = o.t * .7; else m.rotation.y = o.t * .5; } }); } });
    poser(sensible(T, b.x0 + 2, b.y0 + 3));
    const n = plaque(titreJeu(b.jeu), I.couleur); n.material.depthTest = true; n.scale.multiplyScalar(.82); n.position.set(b.x, n.scale.y / 2 + .1, b.z + 2.75); sensible(n, b.x0 + 2, b.y0 + 3); poser(n); noms.push({n, b});
    // the hero behind it: the building lets him be seen
    const haut = bo.max.y * e; let voile = 1; suivis.push(o => { const dz = b.z - o.heros.z, cache = dz > 1.6 && dz < 2.4 + haut * 1.15 && Math.abs(o.heros.x - b.x) < 3.9; const but = cache ? .3 : 1; if (voile === but) return; voile = Math.abs(but - voile) < .02 ? but : voile + (but - voile) * Math.min(1, o.dt * 8); mat.transparent = voile < 1; mat.opacity = voile; mat.depthWrite = voile === 1; mat.needsUpdate = true; });
    const boite = new THREE.Mesh(new THREE.BoxGeometry(6, Math.max(2, bo.max.y * e * .8), 5).translate(0, Math.max(2, bo.max.y * e * .8) / 2, 0), new THREE.MeshBasicMaterial({visible: false})); boite.position.set(b.x, 0, b.z); poser(sensible(boite, b.x0 + 2, b.y0 + 3));      // a touch between two walls counts too
  });
  // the nearest name stands out, the far ones go: never a cloud of words
  suivis.push(o => noms.forEach(q => { const d = Math.hypot(o.heros.x - q.b.x, o.heros.z - q.b.z - 3), a = Math.max(0, Math.min(1, (17 - d) / 4)); q.n.material.opacity = a; q.n.visible = a > .02; }));

  /* the trees, where nobody walks behind them unseen: between the buildings of a row and all around */
  const arbres = (I.arbres || ["modele_feuillu", "modele_pin"]).map(n => M.get(n)).filter(Boolean), places = [];
  for (let k = 0; k < 260 && places.length < 34; k++) {
    const x = 3 + h() * (L - 6), z = 4 + h() * (H - 10), r = bordIle(x, z); if (r > .95 || Math.abs(x - cx) < 2.4 || Math.abs(z - p) < 2.4 && (x < 9 || x > L - 9) || Math.hypot(x - 3.9, z - p + 2) < 3 || Math.hypot(x - L + 3.9, z - p + 2) < 3) continue;
    if (rues.some(q => Math.abs(z - q) < 1.6) || Math.abs(Math.abs(x - cx) - 14.8) < 1.5 && z > 15 && z < 29 || carte.batiments.some(b => Math.abs(x - b.x) < 4 && z > b.z - 3.4 && z < b.z + 7.2) || places.some(q => Math.hypot(q[0] - x, q[1] - z) < 1.7)) continue;
    places.push([x, z, .8 + h() * .45, h() * 6]);
  }
  arbres.forEach((a, k) => { const l = places.filter((_, i) => i % arbres.length === k), im = new THREE.InstancedMesh(a.geometry, MAT, l.length), m = new THREE.Matrix4(), q = new THREE.Quaternion(); l.forEach(([x, z, e, r], i) => im.setMatrixAt(i, m.compose(new THREE.Vector3(x, -.02, z), q.setFromAxisAngle(new THREE.Vector3(0, 1, 0), r), new THREE.Vector3(e, e, e)))); im.castShadow = im.receiveShadow = true; im.computeBoundingSphere(); poser(im); });
  places.forEach(([x, z]) => { const a = Math.floor(x), b = Math.floor(z); if (!carte.batiments.some(q => q.devant.some(d => d.x === a && d.y === b)) && !(scene.case && scene.case.x === a && scene.case.y === b)) carte.bloque[b][a] = true; });
  // the other islands, far away
  poser(piece(A => { [[-26, -14], [6, -34], [44, -30], [74, -10], [-34, 26], [82, 34]].forEach(([x, z], i) => { const j = ILES[(ILES.indexOf(I) + i + 2) % ILES.length], c = j.sol || "#7CC860"; A.cyl(x, -.7, z, 7.6, .35, SABLE, {n: 20}).cyl(x, -.4, z, 6.4, .7, c, {n: 18, r2: 5.6}); A.boule(x - 1.4, .9, z, [2.4, 1.6, 2.2], melange(c, "#2E7D3A", .3), {n: 1, haut: melange(c, "#ffffff", .25)}); A.boite(x + 2, .2, z + 1, 2, 1.7, 2, "#FFF6E3", {b: .05}).tour(x + 2, 1.9, z + 1, [[1.7, 0], [0, 1.4]], 4, j.couleur); }); }, {jette: false}));

  const nul = new THREE.MeshBasicMaterial({visible: false}), plan = new THREE.Mesh(new THREE.PlaneGeometry(L + 40, H + 40), nul); plan.rotation.x = -PI / 2; plan.position.set(cx, 0, cz); G.add(plan);
  let t = 0;
  function maj(dt, heros, cam){ t += dt; const o = {t, dt, calme: calme3D(), heros, cam}; suivis.forEach(f => f(o)); }
  const neufs = new Set(); G.traverse(m => { if (m.isMesh && m.geometry) neufs.add(m); }); const gardes = new Set(); M.forEach(o => { if (o.geometry) gardes.add(o.geometry); });
  return {objet: G, sols: [plan], touchables, choses3D: new Set(), maj, haut: () => 0, ciel: "#A9DCF7", ile: true, cadre: {x: [11, L - 11], z: [6, H - 5]},
    fin(){ G.traverse(m => { if (m.geometry && !gardes.has(m.geometry) && !m.isSprite) m.geometry.dispose(); if (m.isMesh && m.material !== MAT && m.material.flatShading && m.material.vertexColors && gardes.has(m.geometry)) m.material.dispose(); if (m.isSprite) { m.material.map.dispose(); m.material.dispose(); } }); }};
}
