// Mission fusée — le monde : les cinq lieux (pas de tir, espace, intérieur de la station, vestiaire, Lune),
// les astres, la fusée et ses flammes, l'astronaute. Les modèles viennent de Blender (outils/modeles.py).
import { THREE, V3, E, scene, cam, vue, fumee, feu, hasard, borne, aChaqueImage } from './moteur.js';
import { matieres } from './matieres.js';
import { cherche, repos } from './chargeur.js';

export const M = matieres(THREE);
export const lieux = {};
export const G = {};                       // les modèles : G.decor, G.station, G.objets.pomme…
export const F = { g: new THREE.Group(), p: {}, feux: {} };     // la fusée : ses pièces et leurs flammes
export const astres = {};
export let soleil, hemi, appoint;
export const RT = 600;                     // le rayon de la Terre dans la scène
const acteurs = [];                        // ce que chaque mission montre ou cache elle-même

const coul = h => new THREE.Color(h);
function prepare(g, ombre = true) {
  g.traverse(o => {
    if (!o.isMesh) return;
    const n = o.material.name;
    o.material = /^coiffe/.test(o.name) || /^coiffe/.test(o.parent.name) ? M.coiffe : (M[n] || M.peint);
    o.castShadow = ombre && n !== 'lum' && n !== 'visiere' && n !== 'sol'; o.receiveShadow = n === 'sol' || n === 'beton' || n === 'mur';
  });
  return g;
}
const parNom = (g, n) => g.getObjectByName(n);

// ------------------------------------------------------------------ le chargement
export async function charge(avance) {
  const chargeur = new THREE.GLTFLoader(), tex = new THREE.TextureLoader();
  // le pas de tir et la fusée d'abord : ils suffisent à l'entrée
  const tas = async (noms, partie) => {
    let fait = 0;
    const g = await Promise.all(noms.map(n => cherche('modeles/' + n + '.' + partie + '.glb.gz').then(b => chargeur.parseAsync(b, '')).then(x => { avance(++fait / noms.length); return x; })));
    noms.forEach((n, i) => { G[n] = prepare(g[i].scene, n !== 'interieur'); });
  };
  await tas(['fusee', 'decor'], 'entree');
  // les autres lieux et les images des astres (vides en attendant) arrivent pendant que l'enfant choisit son âge
  const T = {}, images = Promise.all(['terre', 'terre-mat', 'nuages', 'lune'].map(n => new Promise((ok, non) => { T[n] = tex.load('textures/' + n + '.jpg', ok, undefined, non); T[n].anisotropy = 4; })));
  T.terre.colorSpace = T.lune.colorSpace = THREE.SRGBColorSpace;
  lumieres(); ciel(T); pasDeTir(); fusee();
  scene.add(fumee.points, feu.points);
  for (const a of acteurs) a.visible = false;
  aChaqueImage(vit); avance(0);
  const reste = Promise.all([tas(['station', 'interieur', 'objets', 'astronaute', 'lunaire'], 'suite'), images]).then(async () => {
    // un lieu à la fois, pour ne pas retarder le doigt ; chacun reste caché jusqu'à ce qu'on y aille
    for (const f of [espace, dedans, vestiaire, lune]) {
      await repos(); const deja = acteurs.length; f();
      for (const a of acteurs.slice(deja)) a.visible = false;
      for (const k in lieux) lieux[k].visible = k === ici;
    }
  });
  return { reste };
}

function lumieres() {
  hemi = new THREE.HemisphereLight(0xdfeaff, 0x6a6a58, 1); scene.add(hemi);
  soleil = new THREE.DirectionalLight(0xfff3dc, 3); soleil.castShadow = true;
  soleil.shadow.mapSize.set(2048, 2048); soleil.shadow.bias = -.0004; soleil.shadow.normalBias = .05; soleil.shadow.radius = 4;
  scene.add(soleil, soleil.target);
  appoint = new THREE.DirectionalLight(0x9ec6ff, .4); scene.add(appoint);
}
export const dirSoleil = new V3(.5, .7, .5).normalize();
/** Le soleil éclaire ce qu'on regarde ; son ombre couvre un rayon r autour du centre. */
export function eclaire(c, r) {
  soleil.target.position.copy(c); soleil.position.copy(c).addScaledVector(dirSoleil, r * 3);
  const s = soleil.shadow.camera;
  s.left = s.bottom = -r; s.right = s.top = r; s.near = r * .5; s.far = r * 6; s.updateProjectionMatrix();
  appoint.position.set(-dirSoleil.x, .3, -dirSoleil.z);
}

// ------------------------------------------------------------------ le ciel : dôme bleu, étoiles, Soleil, Terre, Lune
function ciel(T) {
  // le dôme du pas de tir : bleu en bas, il noircit quand on monte (uAlt de 0 à 1)
  astres.dome = new THREE.Mesh(new THREE.SphereGeometry(9000, 32, 16), new THREE.ShaderMaterial({
    side: THREE.BackSide, depthWrite: false, fog: false, uniforms: { uAlt: { value: 0 }, uSol: { value: dirSoleil } },
    vertexShader: 'varying vec3 vD; void main(){ vD = normalize(position); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `varying vec3 vD; uniform float uAlt; uniform vec3 uSol;
      void main(){ float h = max(vD.y, 0.);
        vec3 c = mix(vec3(.62, .82, .97), vec3(.10, .36, .80), pow(h, .5));
        c = mix(c, vec3(.82, .90, .97), smoothstep(.0, -.12, vD.y));
        c += vec3(1., .8, .5) * pow(max(dot(vD, uSol), 0.), 24.) * .35;
        c = mix(c, vec3(.004, .006, .02), smoothstep(.0, 1., uAlt + h * uAlt * .8));
        gl_FragColor = vec4(c, 1.);
        #include <colorspace_fragment>
      }`
  }));
  astres.dome.renderOrder = -10; astres.dome.frustumCulled = false; scene.add(astres.dome);

  // les étoiles : des points de tailles et de teintes variées, plus serrés le long d'une bande (la Voie lactée)
  const n = 2600, pos = new Float32Array(n * 3), col = new Float32Array(n * 3), tai = new Float32Array(n), v = new V3(), k = new THREE.Color();
  const bande = new V3(.35, .8, .5).normalize();
  for (let i = 0; i < n; i++) {
    do { v.set(hasard(-1, 1), hasard(-1, 1), hasard(-1, 1)); } while (v.lengthSq() > 1 || v.lengthSq() < .01 || (i % 3 === 0 && Math.abs(v.clone().normalize().dot(bande)) > .22));
    v.normalize().multiplyScalar(9500); pos.set([v.x, v.y, v.z], i * 3);
    const g = Math.random(); k.setHSL(g < .15 ? .6 : g < .3 ? .09 : .14, g < .3 ? .6 : .15, hasard(.55, 1));
    col.set([k.r, k.g, k.b], i * 3); tai[i] = Math.pow(Math.random(), 5) * 3.4 + 1.1;
  }
  const ge = new THREE.BufferGeometry();
  ge.setAttribute('position', new THREE.BufferAttribute(pos, 3)); ge.setAttribute('color', new THREE.BufferAttribute(col, 3)); ge.setAttribute('aTaille', new THREE.BufferAttribute(tai, 1));
  astres.etoiles = new THREE.Points(ge, new THREE.ShaderMaterial({
    transparent: true, depthWrite: false, vertexColors: true, uniforms: { uOp: { value: 1 }, uPx: { value: 1 }, uT: { value: 0 } },
    vertexShader: 'attribute float aTaille; varying vec3 vC; varying float vS; uniform float uPx, uT;\nvoid main(){ vC = color; vS = .8 + .2 * sin(uT * (1. + aTaille) + position.x); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); gl_PointSize = aTaille * uPx; }',
    fragmentShader: 'varying vec3 vC; varying float vS; uniform float uOp;\nvoid main(){ float d = length(gl_PointCoord - .5) * 2.; gl_FragColor = vec4(vC, smoothstep(1., .1, d) * uOp * vS);\n#include <colorspace_fragment>\n}'
  }));
  astres.etoiles.frustumCulled = false; astres.etoiles.renderOrder = -9; scene.add(astres.etoiles);

  // le Soleil : un disque éblouissant et son halo
  const c = document.createElement('canvas'); c.width = c.height = 256;
  const x = c.getContext('2d'), gr = x.createRadialGradient(128, 128, 0, 128, 128, 128);
  gr.addColorStop(0, 'rgba(255,255,255,1)'); gr.addColorStop(.07, 'rgba(255,255,240,1)'); gr.addColorStop(.11, 'rgba(255,240,190,.55)'); gr.addColorStop(.3, 'rgba(255,214,140,.16)'); gr.addColorStop(1, 'rgba(255,200,120,0)');
  x.fillStyle = gr; x.fillRect(0, 0, 256, 256);
  x.globalCompositeOperation = 'lighter';
  for (let i = 0; i < 12; i++) { x.save(); x.translate(128, 128); x.rotate(i * Math.PI / 6 + .2); const l = i % 2 ? 80 : 124, g2 = x.createLinearGradient(0, 0, l, 0); g2.addColorStop(0, 'rgba(255,240,200,.35)'); g2.addColorStop(1, 'rgba(255,240,200,0)'); x.fillStyle = g2; x.beginPath(); x.moveTo(0, -3); x.lineTo(l, 0); x.lineTo(0, 3); x.fill(); x.restore(); }
  astres.soleil = new THREE.Sprite(new THREE.SpriteMaterial({ map: new THREE.CanvasTexture(c), blending: THREE.AdditiveBlending, depthWrite: false, fog: false, toneMapped: false }));
  astres.soleil.scale.setScalar(5200); astres.soleil.renderOrder = -8; scene.add(astres.soleil);

  // la Terre : continents, mers brillantes, nuages qui dérivent, fine couche d'air bleue
  const pivot = astres.pivot = new THREE.Group(), axe = new THREE.Group();
  const mat = new THREE.MeshStandardMaterial({ map: T.terre, roughnessMap: T['terre-mat'], roughness: 1, metalness: .08, emissiveMap: T.terre, emissive: 0xffffff, emissiveIntensity: 0 });
  astres.terre = new THREE.Mesh(new THREE.SphereGeometry(RT, 96, 64), mat);
  astres.terre.rotation.y = -Math.PI / 2 - .25;
  astres.nuages = new THREE.Mesh(new THREE.SphereGeometry(RT * 1.008, 72, 48), new THREE.MeshLambertMaterial({ color: 0xffffff, alphaMap: T.nuages, transparent: true, opacity: .85, depthWrite: false, emissive: 0xffffff, emissiveIntensity: 0 }));
  const atmo = (r, face, bord, force) => new THREE.Mesh(new THREE.SphereGeometry(RT * r, 72, 48), new THREE.ShaderMaterial({
    side: face, transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, uniforms: { uSol: { value: dirSoleil }, uJour: { value: 0 } },
    vertexShader: 'varying vec3 vN, vV, vW; void main(){ vec4 p = modelViewMatrix * vec4(position, 1.); vN = normalize(normalMatrix * normal); vV = normalize(-p.xyz); vW = normalize(mat3(modelMatrix) * normal); gl_Position = projectionMatrix * p; }',
    fragmentShader: `varying vec3 vN, vV, vW; uniform vec3 uSol; uniform float uJour;
      void main(){ float d = abs(dot(normalize(vN), normalize(vV))); float f = ${bord};
        float jour = max(uJour, smoothstep(-.25, .35, dot(normalize(vW), uSol)));
        gl_FragColor = vec4(vec3(.35, .62, 1.) * f * ${force} * jour, 1.);
        #include <colorspace_fragment>
      }`
  }));
  // l'air vu de dehors : un liseré qui s'éteint en s'éloignant du bord ; vu de face : un voile bleu plus épais vers le bord
  astres.halo = atmo(1.024, THREE.BackSide, 'pow(clamp(d / .216, 0., 1.), 2.2)', '1.5'); astres.voile = atmo(1.004, THREE.FrontSide, 'pow(1. - d, 3.)', '.6');
  axe.rotation.x = -THREE.MathUtils.degToRad(52);
  axe.add(astres.terre, astres.nuages); pivot.add(axe, astres.halo, astres.voile); scene.add(pivot);
  astres.axe = axe;

  // la Lune, loin dans le ciel
  astres.lune = new THREE.Mesh(new THREE.SphereGeometry(1, 48, 32), new THREE.MeshStandardMaterial({ map: T.lune, roughness: 1 }));
  astres.lune.rotation.y = -Math.PI / 2; scene.add(astres.lune);
  astres.texLune = T.lune;
}

// L'ambiance de chaque lieu : lumière, ciel, où sont la Terre et la Lune.
const AMB = {
  pas: { sol: [.5, .72, .48], force: 3.1, teinte: '#fff1d6', hemi: ['#dcebff', '#7a7a60', 1.05], appoint: .35, dome: true, etoiles: 0, fond: '#bfe0fb', brume: [0xcfe6fa, 260, 2600] },
  espace: { sol: [.42, .46, .78], force: 3.4, teinte: '#fffaf0', hemi: ['#5a7fd0', '#101830', .5], appoint: .25, etoiles: 1, fond: '#02030a', terre: [0, -RT - 90, 0, 1], lune: [-.52, .2, -.83, 9000, 430] },
  dedans: { sol: [.2, .9, .3], force: .5, teinte: '#fff6e6', hemi: ['#fff8ec', '#b9c2d0', 1.5], appoint: .5, etoiles: 1, fond: '#02030a', terre: [13 + 690, -590, 0, 1], lune: [.9, .34, -.25, 9000, 300], lumineux: .95 },
  vestiaire: { sol: [.35, .8, .5], force: 2.4, teinte: '#fff4e0', hemi: ['#fff6ea', '#8a8f9c', 1.25], appoint: .5, etoiles: 0, fond: '#27365a' },
  lune: { sol: [-.72, .36, .6], force: 3.6, teinte: '#fffaf2', hemi: ['#8a94b0', '#55565c', .22], appoint: .12, etoiles: 1, fond: '#000004', terre: [600, 900, -2300, .3], lumineux: .25 }
};
export let ici = '';
export function aller(nom, o = {}) {
  ici = nom;
  const a = Object.assign({}, AMB[nom], o);
  for (const k in lieux) lieux[k].visible = k === nom;
  for (const x of acteurs) x.visible = false;
  remonte(); if (G.station) G.station.visible = true;
  dirSoleil.set(...a.sol).normalize();
  soleil.color.set(a.teinte); soleil.intensity = a.force; appoint.intensity = a.appoint;
  hemi.color.set(a.hemi[0]); hemi.groundColor.set(a.hemi[1]); hemi.intensity = a.hemi[2];
  astres.dome.visible = !!a.dome; astres.dome.material.uniforms.uAlt.value = 0;
  astres.etoiles.visible = a.etoiles > 0; astres.etoiles.material.uniforms.uOp.value = a.etoiles;
  astres.soleil.visible = !a.dome || true;
  scene.background.set(a.fond);
  scene.fog = a.brume ? new THREE.Fog(a.brume[0], a.brume[1], a.brume[2]) : null;
  astres.pivot.visible = !!a.terre;
  if (a.terre) { astres.pivot.position.set(a.terre[0], a.terre[1], a.terre[2]); astres.pivot.scale.setScalar(a.terre[3]); astres.pivot.rotation.set(0, 0, 0); }
  const lum = a.lumineux || 0;
  astres.terre.material.emissiveIntensity = lum; astres.nuages.material.emissiveIntensity = lum * .8;
  astres.halo.material.uniforms.uJour.value = astres.voile.material.uniforms.uJour.value = lum > .5 ? 1 : 0;
  astres.lune.visible = !!a.lune;
  if (a.lune) { astres.lune.position.set(a.lune[0], a.lune[1], a.lune[2]).normalize().multiplyScalar(a.lune[3]); astres.lune.scale.setScalar(a.lune[4]); }
  fumee.vide(); feu.vide();
  vue.secousse = 0; vue.tourne = 0; vue.libre = false; vue.vite = 3; vue.elMin = -.2; vue.elMax = 1.3;
  for (const n in F.feux) allume(n, 0);
  eclaire(new V3(0, 5, 0), nom === 'pas' ? 30 : nom === 'lune' ? 34 : 16);
  // les ombres : aucune dans la station (ses lampes éclairent de partout), une carte deux fois plus petite en qualité moyenne
  soleil.castShadow = nom !== 'dedans';
  const cote = E.qualite ? 1024 : 2048;
  if (soleil.shadow.mapSize.x !== cote) { soleil.shadow.mapSize.set(cote, cote); if (soleil.shadow.map) { soleil.shadow.map.dispose(); soleil.shadow.map = null; } }
}
/** La vitesse à laquelle la Terre défile sous nous (tours par seconde autour de l'axe de l'orbite). */
export const orbite = { v: .0035 };

function vit(dt) {
  const t = E.t;
  astres.dome.position.copy(cam.position); astres.etoiles.position.copy(cam.position);
  astres.soleil.position.copy(cam.position).addScaledVector(dirSoleil, 9300);
  astres.etoiles.material.uniforms.uPx.value = Math.max(1, innerHeight / 620) * Math.min(window.devicePixelRatio || 1, 1.75);
  astres.etoiles.material.uniforms.uT.value = t;
  if (astres.pivot.visible && ici !== 'lune') { astres.pivot.rotation.z += orbite.v * dt * Math.PI * 2; astres.nuages.rotation.y += dt * .004; }
  else if (astres.pivot.visible) astres.terre.rotation.y += dt * .01;
  plumeAir.uniforms.t.value = plumeVide.uniforms.t.value = t;
  for (const n in F.feux) {
    const f = F.feux[n]; f.force += (f.cible - f.force) * Math.min(1, dt * 6);
    for (const m of f.m) {
      m.visible = f.force > .02;
      const b = (.9 + .2 * Math.sin(t * 43 + m.id)) * f.force;
      m.scale.set(m.userData.r * (.85 + .15 * f.force), m.userData.l * b, m.userData.r * (.85 + .15 * f.force));
    }
  }
}

// ------------------------------------------------------------------ le pas de tir
function pasDeTir() {
  const g = lieux.pas = new THREE.Group();
  g.add(G.decor);
  G.passerelle = parNom(G.decor, 'passerelle');
  G.nuages = parNom(G.decor, 'nuages'); G.nuages.traverse(o => { o.castShadow = false; });
  parNom(G.decor, 'sol').traverse(o => { o.castShadow = false; o.receiveShadow = true; });
  parNom(G.decor, 'pas').traverse(o => { o.receiveShadow = true; });
  scene.add(g);
}

// ------------------------------------------------------------------ la fusée et ses flammes
function matPlume(vide) {
  return new THREE.ShaderMaterial({
    transparent: true, depthWrite: false, blending: THREE.AdditiveBlending, side: THREE.DoubleSide, uniforms: { t: { value: 0 } },
    vertexShader: 'varying vec2 vUv; varying vec3 vN, vV; void main(){ vUv = uv; vec4 p = modelViewMatrix * vec4(position, 1.); vN = normalMatrix * normal; vV = -p.xyz; gl_Position = projectionMatrix * p; }',
    fragmentShader: `uniform float t; varying vec2 vUv; varying vec3 vN, vV;
      void main(){ float y = 1. - vUv.y;
        float fl = .5 + .5 * sin(vUv.x * 37.7 + t * 31. + y * 9.) * sin(y * 23. - t * 40.);
        float bord = pow(abs(dot(normalize(vN), normalize(vV))), ${vide ? '.9' : '1.4'});
        vec3 c = ${vide ? 'mix(vec3(.85, .95, 1.), vec3(.35, .6, 1.), smoothstep(0., .6, y))' : 'mix(mix(vec3(1., .97, .85), vec3(1., .6, .14), smoothstep(0., .5, y)), vec3(.9, .22, .05), smoothstep(.45, 1., y))'};
        float a = (1. - y) * (1. - y) * bord * (.75 + .35 * fl);
        gl_FragColor = vec4(c * a * ${vide ? '1.3' : '1.9'}, 1.);
        #include <colorspace_fragment>
      }`
  });
}
const plumeAir = matPlume(false), plumeVide = matPlume(true);
const geoPlume = new THREE.CylinderGeometry(1, .22, 1, 20, 8, true).translate(0, -.5, 0);
function plume(parent, x, y, z, r, l, vide) {
  const ext = new THREE.Mesh(geoPlume, vide ? plumeVide : plumeAir), coeur = new THREE.Mesh(geoPlume, plumeVide);
  ext.position.set(x, y, z); ext.userData = { r, l }; coeur.position.set(x, y, z); coeur.userData = { r: r * .5, l: l * .55 };
  for (const m of [ext, coeur]) { m.visible = false; m.renderOrder = 7; m.frustumCulled = false; parent.add(m); }
  return [ext, coeur];
}
export function allume(nom, force) { const f = F.feux[nom]; if (f) f.cible = force; }
export const NOMS_PIECES = ['etage1', 'appoint_g', 'appoint_d', 'etage2', 'vaisseau', 'coiffe_g', 'coiffe_d'];
function fusee() {
  for (const n of NOMS_PIECES) { F.p[n] = parNom(G.fusee, n); F.g.add(F.p[n]); }
  F.ailes = [parNom(F.p.vaisseau, 'aile_g'), parNom(F.p.vaisseau, 'aile_d')];
  const feux = (n, m) => { F.feux[n] = { m, force: 0, cible: 0 }; };
  let m = plume(F.p.etage1, 0, .05, 0, .34, 7.5);
  for (let k = 0; k < 4; k++) { const a = Math.PI / 4 + k * Math.PI / 2; m = m.concat(plume(F.p.etage1, .62 * Math.cos(a), .05, -.62 * Math.sin(a), .34, 7)); }
  feux('etage1', m);
  feux('appoints', plume(F.p.appoint_g, -1.62, -.02, 0, .3, 6).concat(plume(F.p.appoint_d, 1.62, -.02, 0, .3, 6)));
  feux('etage2', plume(F.p.etage2, 0, 5.5, 0, .5, 6, true));
  feux('vaisseau', plume(F.p.vaisseau, 0, 8.76, 0, .26, 3, true));
  scene.add(F.g); acteurs.push(F.g);
  // la capsule seule, pour l'espace : la pointe (l'anneau d'amarrage) est à l'origine, le nez vers -x
  const c = G.capsule = new THREE.Group(), copie = F.p.vaisseau.clone(true), tourne = new THREE.Group();
  const feuC = []; copie.traverse(o => { if (o.isMesh && o.geometry === geoPlume) feuC.push(o); });
  feux('capsule', feuC);
  copie.position.y = -11.46; tourne.add(copie); tourne.rotation.z = Math.PI / 2; c.add(tourne);
  G.ailesCapsule = [parNom(copie, 'aile_g'), parNom(copie, 'aile_d')];
  scene.add(c); acteurs.push(c);
  remonte();
}
/** Remet la fusée debout et entière (ou seulement les pièces demandées), moteurs éteints. */
export function remonte(montre) {
  F.g.position.set(0, 0, 0); F.g.rotation.set(0, 0, 0); F.g.scale.setScalar(1);
  for (const n of NOMS_PIECES) {
    const p = F.p[n];
    if (p.parent !== F.g) F.g.add(p);
    p.position.set(0, 0, 0); p.rotation.set(0, 0, 0); p.scale.setScalar(1); p.visible = montre ? montre.includes(n.replace(/_.$/, 's').replace('coiffes', 'coiffe')) : true;
  }
  for (const a of F.ailes) a.scale.set(1, 1, .001);
  for (const n in F.feux) { F.feux[n].cible = 0; F.feux[n].force = 0; }
}

// ------------------------------------------------------------------ l'espace : la station, le module lunaire amarré
function espace() {
  const g = lieux.espace = new THREE.Group();
  G.station.traverse(o => { if (o.isMesh) o.receiveShadow = true; });
  g.add(G.station);
  G.ailes = [parNom(G.station, 'ailes_g'), parNom(G.station, 'ailes_d')];
  G.lumStation = M.lum.clone(); G.station.traverse(o => { if (o.isMesh && o.material === M.lum) o.material = G.lumStation; });
  scene.add(g);
  // le module lunaire : amarré à la station, ou posé sur la Lune
  const l = G.lunaire;
  F.feux.lunaire = { m: plume(l, 0, .16, 0, .34, 3.2, true), force: 0, cible: 0 };
  scene.add(l); acteurs.push(l);
}
export function amarreLunaire() {
  const l = G.lunaire; l.visible = true; l.rotation.set(0, 0, -Math.PI / 2); l.position.set(-6.3 - 4.0, 0, 0); l.scale.setScalar(1);
}

// ------------------------------------------------------------------ l'intérieur de la station
function dedans() {
  const g = lieux.dedans = new THREE.Group();
  g.add(G.interieur);
  // Le décor s'efface derrière ce qui flotte : ses couleurs sont adoucies (moins vives, un peu plus sombres),
  // pour que la pomme, la gourde ou le sachet se détachent du premier coup d'œil.
  const lumDedans = M.lum.clone(); lumDedans.color.setRGB(.62, .7, .8);      // les voyants et la lampe de la serre : en veilleuse
  G.interieur.traverse(o => {
    if (o.isMesh && o.material === M.lum) o.material = lumDedans;
    if (!o.isMesh || o.material === lumDedans || !o.geometry.attributes.color) return;
    const c = o.geometry.attributes.color;
    for (let i = 0; i < c.count; i++) {
      const r = c.getX(i), v = c.getY(i), b = c.getZ(i), l0 = .3 * r + .59 * v + .11 * b, l = (l0 + (.5 - l0) * .4) * .8, k = .88;
      c.setXYZ(i, r * .8 + (l * .95 - r * .8) * k, v * .8 + (l * .99 - v * .8) * k, b * .8 + (l * 1.08 - b * .8) * k);
    }
    c.needsUpdate = true;
  });
  for (const [x, c, f] of [[2.5, 0xfff2dc, 26], [7, 0xfff6e8, 30], [11, 0xe8f2ff, 22]]) { const p = new THREE.PointLight(c, f, 14, 1.6); p.position.set(x, 1.5, 0); g.add(p); }
  scene.add(g);
  G.o = {};
  for (const o of [...G.objets.children]) { G.o[o.name] = o; scene.add(o); acteurs.push(o); o.traverse(m => { m.castShadow = false; }); }
  // l'astronaute
  G.astro = astronaute(G.astronaute);
  scene.add(G.astro.racine); acteurs.push(G.astro.racine);
}
export const COUCHES = ['combi', 'botte', 'gant', 'sac', 'casque'];
function astronaute(racine) {
  const a = { racine, c: { base: [], combi: [], botte: [], gant: [], sac: [], casque: [], or: [] } };
  for (const n of ['torse', 'tete', 'bras_g', 'bras_d', 'jambe_g', 'jambe_d']) a[n] = parNom(racine, n);
  racine.traverse(o => {
    const m = /__(\w+)$/.exec(o.name); if (!m) return;
    const k = m[1] === 'visiere' ? 'casque' : m[1];
    if (a.c[k]) a.c[k].push(o);
    if (m[1] === 'or') a.or = o;
  });
  return a;
}
/** Montre les couches demandées de la combinaison (le corps reste dessous, sauf si `seul`). */
export function habille(a, couches, seul = false) {
  for (const k in a.c) for (const o of a.c[k]) o.visible = k === 'base' ? !seul : k === 'or' ? couches.includes('casque') && !seul : couches.includes(k);
  if (a.or) a.or.rotation.x = -1.15;               // le pare-soleil est relevé
}
export function copieAstro() { return astronaute(G.astronaute.clone(true)); }
export function pose(a, p = {}) {
  a.bras_g.rotation.set(p.bgx || 0, 0, p.bg === undefined ? .16 : p.bg); a.bras_d.rotation.set(p.bdx || 0, 0, p.bd === undefined ? -.16 : p.bd);
  a.jambe_g.rotation.set(p.jgx || 0, 0, p.jg || .02); a.jambe_d.rotation.set(p.jdx || 0, 0, p.jd || -.02);
  a.tete.rotation.set(p.tx || 0, p.ty || 0, 0);
}

// ------------------------------------------------------------------ le vestiaire
function vestiaire() {
  const g = lieux.vestiaire = new THREE.Group();
  const std = (c, r = .8) => new THREE.MeshStandardMaterial({ color: c, roughness: r });
  const sol = new THREE.Mesh(new THREE.CylinderGeometry(7, 7, .2, 48), std('#d9d2c2')); sol.position.y = -.1; sol.receiveShadow = true;
  const tapis = new THREE.Mesh(new THREE.CylinderGeometry(1.5, 1.5, .06, 40), std('#1f9a9a')); tapis.position.y = .03; tapis.receiveShadow = true;
  const bord = new THREE.Mesh(new THREE.TorusGeometry(1.5, .07, 8, 40), std('#f0b842')); bord.rotation.x = Math.PI / 2; bord.position.y = .05;
  const mur = new THREE.Mesh(new THREE.CylinderGeometry(7, 7, 6, 48, 1, true, Math.PI * .5, Math.PI), new THREE.MeshStandardMaterial({ color: '#e9e3d6', roughness: .9, side: THREE.BackSide })); mur.position.y = 3; mur.receiveShadow = true;
  const bande = new THREE.Mesh(new THREE.CylinderGeometry(6.97, 6.97, .5, 48, 1, true, Math.PI * .5, Math.PI), new THREE.MeshStandardMaterial({ color: '#e9573f', roughness: .9, side: THREE.BackSide })); bande.position.y = 3.6;
  const bande2 = bande.clone(); bande2.material = bande.material.clone(); bande2.material.color.set('#24345c'); bande2.position.y = 1.0; bande2.scale.y = .3;
  g.add(sol, tapis, bord, mur, bande, bande2);
  // un grand hublot rond dans le mur du fond : le ciel du pas de tir
  const cadre = new THREE.Mesh(new THREE.TorusGeometry(1.45, .16, 10, 40), std('#8d96a6', .4)); cadre.position.set(0, 2.6, -6.6);
  const vitre = new THREE.Mesh(new THREE.CircleGeometry(1.45, 40), new THREE.MeshBasicMaterial({ color: '#9fd0f5' })); vitre.position.set(0, 2.6, -6.62);
  g.add(cadre, vitre);
  // deux portants à étagères
  G.etageres = [];
  for (const sx of [-1, 1]) {
    const p = new THREE.Group(); p.position.set(sx * 2.75, 0, -.5); p.rotation.y = -sx * .32;
    const montant = (x) => { const m = new THREE.Mesh(new THREE.BoxGeometry(.1, 3.3, .1), std('#5d6c85', .5)); m.position.set(x, 1.65, -.42); m.castShadow = true; return m; };
    p.add(montant(-.85), montant(.85));
    for (const y of [.02, 1.55]) { const e = new THREE.Mesh(new THREE.BoxGeometry(1.9, .08, .95), std('#f4f1e8', .6)); e.position.set(0, y, 0); e.castShadow = e.receiveShadow = true; p.add(e); }
    const haut = new THREE.Mesh(new THREE.BoxGeometry(1.9, .1, .3), std('#e9573f', .6)); haut.position.set(0, 3.3, -.42); p.add(haut);
    g.add(p); G.etageres.push(p);
  }
  scene.add(g);
}

// ------------------------------------------------------------------ la Lune
const CRATERES = [[34, -30, 13, 2.6], [-46, 12, 17, 3.2], [58, 34, 20, 3.4], [-28, -52, 11, 2.2], [-70, -40, 24, 4], [20, 62, 15, 2.8], [90, -20, 26, 4.5], [-95, 60, 30, 5], [-18, 30, 6, 1.2], [26, 14, 4.5, 1], [-34, -16, 5, 1.1], [8, -80, 16, 3], [120, 70, 34, 5], [-130, -10, 28, 4.6], [48, -84, 12, 2.4], [-60, 96, 18, 3.2]];
const lisse = (a, b, x) => { const t = borne((x - a) / (b - a), 0, 1); return t * t * (3 - 2 * t); };
/** La hauteur du sol lunaire : une plaine douce autour de l'origine, des cratères, des collines au loin. */
export function hLune(x, z) {
  const d = Math.hypot(x, z);
  let h = (1.3 * Math.sin(x * .05 + 1) * Math.cos(z * .043) + .6 * Math.sin(x * .13 + z * .09) + .22 * Math.sin(x * .33 - z * .29 + 2)) * lisse(9, 30, d);
  for (const [cx, cz, r, p] of CRATERES) {
    const q = Math.hypot(x - cx, z - cz) / r;
    if (q < 1.7) h += (q < 1 ? p * (q * q - 1) : 0) + p * .38 * Math.exp(-Math.pow((q - 1) / .2, 2));
  }
  const a = Math.atan2(z, x);
  return h + lisse(130, 260, d) * (9 + 7 * Math.sin(a * 5) + 5 * Math.sin(a * 11 + 1) + 3 * Math.sin(a * 23 + 2));
}
function lune() {
  const g = lieux.lune = new THREE.Group();
  // un maillage serré près de l'aire d'alunissage (un point tous les 60 cm) et lâche au loin (les collines) :
  // deux fois moins de triangles qu'une grille régulière, et un sol plus fin là où l'on se pose
  const geo = new THREE.PlaneGeometry(640, 640, 128, 128).rotateX(-Math.PI / 2), p = geo.attributes.position, c = new Float32Array(p.count * 3);
  const serre = u => Math.sign(u) * Math.pow(Math.abs(u) / 320, 1.55) * 320;
  for (let i = 0; i < p.count; i++) {
    const x = serre(p.getX(i)), z = serre(p.getZ(i)), h = hLune(x, z);
    p.setX(i, x); p.setZ(i, z);
    p.setY(i, h);
    const v = .47 + .06 * Math.sin(x * .7 + z * .4) * Math.sin(z * .9 - x * .3) + .05 * Math.sin(x * .09) * Math.cos(z * .07) + borne(h * .012, -.06, .1) + hasard(-.02, .02);
    c.set([v * 1.0, v * .99, v * .96], i * 3);
  }
  geo.setAttribute('color', new THREE.BufferAttribute(c, 3)); geo.computeVertexNormals();
  const sol = new THREE.Mesh(geo, new THREE.MeshStandardMaterial({ vertexColors: true, roughness: 1 })); sol.receiveShadow = true; g.add(sol);
  // des cailloux
  const rg = new THREE.IcosahedronGeometry(1, 0), rm = new THREE.MeshStandardMaterial({ color: '#8f8c86', roughness: 1, flatShading: true });
  const rocs = new THREE.InstancedMesh(rg, rm, 110), o = new THREE.Object3D();
  for (let i = 0; i < 110; i++) {
    let x, z; do { x = hasard(-110, 110); z = hasard(-110, 60); } while (Math.hypot(x, z) < 11);
    const s = Math.pow(Math.random(), 2.5) * 1.6 + .18;
    o.position.set(x, hLune(x, z) + s * .25, z); o.scale.set(s * hasard(.8, 1.4), s * hasard(.5, .9), s * hasard(.8, 1.3)); o.rotation.set(hasard(0, 3), hasard(0, 3), hasard(0, 3)); o.updateMatrix();
    rocs.setMatrixAt(i, o.matrix);
  }
  rocs.castShadow = rocs.receiveShadow = true; g.add(rocs);
  // quatre balises autour de l'aire d'alunissage (pour les 7 ans)
  G.balises = new THREE.Group();
  for (const [x, z] of [[-6, -5], [6, -5], [6, 5], [-6, 5]]) {
    const b = new THREE.Mesh(new THREE.SphereGeometry(.38, 12, 8), new THREE.MeshBasicMaterial({ color: '#7dffb0', toneMapped: false })); b.position.set(x, .55, z);
    const pied = new THREE.Mesh(new THREE.CylinderGeometry(.06, .14, .5, 6), rm); pied.position.set(x, .2, z);
    G.balises.add(b, pied);
  }
  // l'aire où se poser, tracée au sol : on la repère de tout en haut
  const aire = new THREE.Mesh(new THREE.RingGeometry(6.6, 7.2, 48).rotateX(-Math.PI / 2), new THREE.MeshBasicMaterial({ color: '#7dffb0', transparent: true, opacity: .5, depthWrite: false, toneMapped: false }));
  aire.position.y = .06; aire.scale.z = .8; G.balises.add(aire);
  g.add(G.balises);
  G.traces = new THREE.Group(); g.add(G.traces);
  scene.add(g);
}
const geoTrace = new THREE.CircleGeometry(.16, 10).rotateX(-Math.PI / 2), matTrace = new THREE.MeshBasicMaterial({ color: '#2f2e2c', transparent: true, opacity: .55, depthWrite: false });
export function trace(x, z, a = 0) {
  const t = new THREE.Mesh(geoTrace, matTrace); t.position.set(x, hLune(x, z) + .03, z); t.scale.set(1, 1, 1.9); t.rotation.y = a; G.traces.add(t);
  if (G.traces.children.length > 60) G.traces.remove(G.traces.children[0]);
}
export function montre(...objets) { for (const o of objets) o.visible = true; }
export function acteur(o) { scene.add(o); acteurs.push(o); return o; }
