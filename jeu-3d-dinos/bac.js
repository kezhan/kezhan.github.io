// Le musée des dinosaures — le bac de fouille : un vrai volume de sable que le pinceau creuse, en quatre couches de couleurs.
// Le sable du dessus est le plus récent, l'argile grise du fond est la plus ancienne : on le voit sur les bords du trou et sur la tranche du bac.
//   const B = creeBac(THREE, { T, haut, calme });   scn.add(B.groupe) ;  T : le côté du carré, haut : l'épaisseur du sable (mètres)
//   B.creuse(x, z, r) : un coup de pinceau (mètres, depuis le centre) ;  B.image(dt) : rend vrai si le sable bouge encore ;  B.degage(f) : enlève tout là où f(x, z) est vrai
import { graine } from '../joueurs/nature3d.js';
const TAU = Math.PI * 2, FOND = .02;
const doux = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };

export function creeBac(THREE, { T, haut, calme = false, fin = true }) {
  const groupe = new THREE.Group(), n = fin ? 72 : 44, m = n + 1, al = graine(41), C = c => new THREE.Color(c), lam = o => new THREE.MeshLambertMaterial(o);
  // ---- le grain du sable : une petite image grise, répétée
  const cv = document.createElement('canvas'); cv.width = cv.height = 256; const x = cv.getContext('2d'); x.fillStyle = '#bcbcbc'; x.fillRect(0, 0, 256, 256);
  for (let i = 0; i < 9000; i++) { const g = 120 + Math.floor(al() * 135); x.fillStyle = `rgba(${g},${g},${g},.6)`; const t = i % 40 ? 1 + al() * 1.5 : 2 + al() * 3; x.fillRect(al() * 256, al() * 256, t, t); }
  const grain = new THREE.CanvasTexture(cv); grain.wrapS = grain.wrapT = THREE.RepeatWrapping; 
  /** La couleur ne dépend que de la profondeur : chaque couche a la sienne, au pinceau comme sur la tranche. */
  const terre = lam({}); terre.customProgramCacheKey = () => 'bacDinos';
  const leger = x => { terre.defines = x ? { LEGER: 1 } : {}; terre.needsUpdate = true; grain.anisotropy = x ? 1 : 4; grain.minFilter = x ? THREE.LinearMipmapNearestFilter : THREE.LinearMipmapLinearFilter; grain.needsUpdate = true; }; leger(!fin);
  terre.onBeforeCompile = s => { s.uniforms.uGrain = { value: grain }; s.uniforms.uH = { value: haut }; s.uniforms.uT = { value: T };
    s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec3 vT;').replace('#include <begin_vertex>', '#include <begin_vertex>\nvT = position;');
    s.fragmentShader = s.fragmentShader.replace('#include <common>', '#include <common>\nvarying vec3 vT; uniform sampler2D uGrain; uniform float uH, uT;').replace('#include <color_fragment>', `

#ifdef LEGER
  { float p = 1.0 - vT.y / uH; vec3 c = p < .19 ? vec3(.78, .56, .28) : p < .47 ? vec3(.55, .27, .09) : p < .76 ? vec3(.31, .10, .045) : vec3(.17, .165, .19); diffuseColor.rgb = c * (.45 + .78 * texture2D(uGrain, vT.xz * 5.0 / uT).r); }
#else
  { vec2 q = (vT.xz + vec2(vT.y, vT.y * .7) * 1.0) / uT; float g = texture2D(uGrain, q * 5.0).r, g2 = texture2D(uGrain, q * 1.3 + .3).r, onde = sin(q.x * 9.0 + 1.0) * .035 + sin(q.y * 7.0) * .03 + (g2 - .7) * .12, p = clamp(1.0 - vT.y / uH, 0.0, 1.0) + onde * step(.001, 1.0 - vT.y / uH);
    vec3 c = vec3(.78, .56, .28); c = mix(c, vec3(.55, .27, .09), smoothstep(.17, .2, p)); c = mix(c, vec3(.31, .10, .045), smoothstep(.45, .48, p)); c = mix(c, vec3(.17, .165, .19), smoothstep(.74, .77, p));
    c *= 1.0 - .35 * (smoothstep(.15, .175, p) * (1.0 - smoothstep(.185, .21, p)) + smoothstep(.43, .455, p) * (1.0 - smoothstep(.465, .49, p)) + smoothstep(.72, .745, p) * (1.0 - smoothstep(.755, .78, p)));
    diffuseColor.rgb = c * (.45 + .78 * g); }
#endif
`); };

  // ---- la nappe de sable : sa hauteur est calculée ici, le fossile sort donc vraiment de terre
  const bosses = new Float32Array(m * m), vise = new Float32Array(m * m), la = new Float32Array(m * m), pos = new Float32Array(m * m * 3), nor = new Float32Array(m * m * 3), I = [];
  for (let j = 0; j < m; j++) for (let i = 0; i < m; i++) { const k = j * m + i, u = i / n, v = j / n, bord = Math.min(u, 1 - u, v, 1 - v) * 8; bosses[k] = haut * (1 + Math.min(1, bord) * (.03 * Math.sin(u * 21 + v * 6) + .025 * Math.sin(v * 26 - u * 9) + (al() - .5) * .02)); pos[k * 3] = (u - .5) * T; pos[k * 3 + 2] = (v - .5) * T; }
  for (let j = 0; j < n; j++) for (let i = 0; i < n; i++) { const a = j * m + i; I.push(a, a + m, a + m + 1, a, a + m + 1, a + 1); }
  const geo = new THREE.BufferGeometry(), aP = new THREE.BufferAttribute(pos, 3), aN = new THREE.BufferAttribute(nor, 3); geo.setAttribute('position', aP); geo.setAttribute('normal', aN); geo.setIndex(I);
  const y = k => FOND + (bosses[k] - FOND) * (1 - la[k]);
  const forme = () => {
    for (let k = 0; k < m * m; k++) pos[k * 3 + 1] = y(k); const d = 2 * T / n;
    for (let j = 0; j < m; j++) for (let i = 0; i < m; i++) { const k = j * m + i, gx = pos[(j * m + Math.max(0, i - 1)) * 3 + 1] - pos[(j * m + Math.min(n, i + 1)) * 3 + 1], gz = pos[(Math.max(0, j - 1) * m + i) * 3 + 1] - pos[(Math.min(n, j + 1) * m + i) * 3 + 1], l = Math.hypot(gx, d, gz); nor[k * 3] = gx / l; nor[k * 3 + 1] = d / l; nor[k * 3 + 2] = gz / l; }
    aP.needsUpdate = aN.needsUpdate = true;
  };
  forme(); const sable = new THREE.Mesh(geo, terre); sable.frustumCulled = false; sable.receiveShadow = true; sable.castShadow = true; sable.renderOrder = -1; groupe.add(sable);      // dessiné d'abord : le terrain caché dessous ne coûte rien
  // la tranche du bac : les couches bien à plat, comme sur le bord d'un vrai chantier
  { const P = [], N = [], J = []; for (const [cx, cz] of [[0, 1], [1, 0], [0, -1], [-1, 0]]) { const b = P.length / 3; for (let i = 0; i <= 16; i++) for (const h of [-.05, haut]) { const t = (i / 16 - .5) * T; P.push(cx ? cx * T / 2 : t * cz, h, cz ? cz * T / 2 : -t * cx); N.push(cx, 0, cz); } for (let i = 0; i < 16; i++) { const a = b + i * 2; J.push(a, a + 2, a + 3, a, a + 3, a + 1); } }
    const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('normal', new THREE.Float32BufferAttribute(N, 3)); g.setIndex(J); groupe.add(new THREE.Mesh(g, terre)); }

  // ---- les cailloux, posés dans le sable : le pinceau les fait sauter sur le tas de déblais
  const nC = fin ? 54 : 30, tas = [-T * .69, T * .2], cg = new THREE.IcosahedronGeometry(1, 0), cailloux = new THREE.InstancedMesh(cg, lam({ flatShading: true }), nC), L = [], o3 = new THREE.Object3D();
  for (let i = 0; i < nC; i++) { const t = T * (.007 + al() * al() * .02), px = (al() - .5) * T * .94, pz = (al() - .5) * T * .94; L.push({ x: px, z: pz, t, e: [.8 + al() * .7, .55 + al() * .4, .8 + al() * .6], r: [al() * 6, al() * 6, al() * 6], vol: 0, vers: [tas[0] + (al() - .5) * T * .16, tas[1] + (al() - .5) * T * .2] }); cailloux.setColorAt(i, C(['#8d8272', '#b3a28a', '#6d5a4a', '#a4674a', '#d8ccb4'][i % 5]).multiplyScalar(.8 + al() * .4)); }
  const hauteur = (px, pz) => { const i = Math.round((px / T + .5) * n), j = Math.round((pz / T + .5) * n); return y(Math.max(0, Math.min(n, j)) * m + Math.max(0, Math.min(n, i))); };
  const poseC = i => { const c = L[i], k = doux(c.vol), y0 = c.y0 ?? hauteur(c.x, c.z); o3.position.set(c.x + (c.vers[0] - c.x) * k, y0 * (1 - k) + T * .035 * k + Math.sin(Math.PI * k) * T * .22, c.z + (c.vers[1] - c.z) * k); o3.rotation.set(c.r[0] + k * 5, c.r[1], c.r[2] + k * 4); o3.scale.set(c.e[0] * c.t, c.e[1] * c.t, c.e[2] * c.t); o3.updateMatrix(); cailloux.setMatrixAt(i, o3.matrix); };
  L.forEach((_, i) => poseC(i)); cailloux.castShadow = cailloux.receiveShadow = true; cailloux.frustumCulled = false; groupe.add(cailloux);

  // ---- autour : piquets et cordes en carrés, règle de chantier, tas de déblais, truelle, brosse, seau, marteau
  let P = [], K = []; const ajoute = (g, c, px, py, pz, r = [0, 0, 0], e = [1, 1, 1]) => { g = g.index ? g.toNonIndexed() : g; o3.position.set(px, py, pz); o3.rotation.set(...r); o3.scale.set(...e); o3.updateMatrix(); const a = g.attributes.position, v = new THREE.Vector3(), q = C(c); for (let i = 0; i < a.count; i++) { v.fromBufferAttribute(a, i).applyMatrix4(o3.matrix); P.push(v.x, v.y, v.z); K.push(q.r, q.g, q.b); } g.dispose(); };
  const boite = (l, h, p) => new THREE.BoxGeometry(l, h, p), cyl = (a, b, h, k = 10, ouvert = false) => new THREE.CylinderGeometry(a, b, h, k, 1, ouvert), u = T, bord = T / 2 + T * .018, hc = haut + T * .035;
  for (let i = 0; i <= 4; i++) { const p = (i / 4 - .5) * 2 * bord; ajoute(boite(bord * 2, u * .0045, u * .0045), '#fff6dc', 0, hc, p); ajoute(boite(u * .0045, u * .0045, bord * 2), '#fff6dc', p, hc + u * .003, 0); for (const s of [-1, 1]) { ajoute(cyl(u * .009, u * .006, hc + u * .06, 6), '#b9783c', p, hc / 2, s * bord); if (i % 4) ajoute(cyl(u * .009, u * .006, hc + u * .06, 6), '#b9783c', s * bord, hc / 2, p); } }
  const cousu = () => { const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); g.setAttribute('color', new THREE.Float32BufferAttribute(K, 3)); g.computeVertexNormals(); const o = new THREE.Mesh(g, matOutils); o.castShadow = o.receiveShadow = true; groupe.add(o); P = []; K = []; return o; }, matOutils = lam({ vertexColors: true, side: THREE.DoubleSide });
  const cordes = cousu();
  for (let i = 0; i < 5; i++) ajoute(boite(u * .1, u * .012, u * .03), i % 2 ? '#fbf6ea' : '#c8372c', u * (-.44 + i * .1), u * .008, bord + u * .055);
  { const px = u * .33, pz = bord + u * .075; ajoute(cyl(u * .013, u * .015, u * .1, 8), '#a4502c', px + u * .07, u * .02, pz, [0, .2, Math.PI / 2]); ajoute(cyl(u * .004, u * .004, u * .05, 6), '#8f959c', px, u * .022, pz + u * .015, [0, .2, Math.PI / 2]); const l = new THREE.BufferGeometry(); l.setAttribute('position', new THREE.Float32BufferAttribute([0, 0, -.32, 0, 0, .32, -1, 0, 0, 0, .1, 0, 0, 0, .32, -1, 0, 0, 0, 0, -.32, 0, .1, 0, -1, 0, 0], 3)); ajoute(l, '#cfd4d8', px - u * .02, u * .012, pz + u * .018, [0, .2, 0], [u * .12, u * .06, u * .1]); }
  { const px = u * .1, pz = bord + u * .09; ajoute(cyl(u * .009, u * .013, u * .13, 8), '#e0a53c', px - u * .05, u * .02, pz, [0, -.25, Math.PI / 2]); ajoute(boite(u * .035, u * .02, u * .05), '#8f959c', px + u * .03, u * .02, pz + u * .02, [0, -.25, 0]); ajoute(boite(u * .06, u * .022, u * .056), '#5a3a22', px + u * .075, u * .02, pz + u * .031, [0, -.25, 0]); }
  const petits = cousu();      // la règle, la truelle et la brosse : devant le bac sur un écran debout, à droite sur un écran couché
  { const t = new THREE.SphereGeometry(1, 14, 7, 0, TAU, 0, Math.PI / 2); ajoute(t, '#b88a54', tas[0], -.03, tas[1], [0, .4, 0], [u * .13, u * .085, u * .17]); }
  { const px = u * .66, pz = -u * .3; ajoute(cyl(u * .085, u * .064, u * .15, 14, true), '#d8563c', px, u * .072, pz); ajoute(cyl(u * .08, u * .08, u * .01, 14), '#c9a066', px, u * .125, pz); ajoute(new THREE.TorusGeometry(u * .084, u * .005, 5, 16), '#f2e6d0', px, u * .148, pz, [Math.PI / 2, 0, 0]); ajoute(new THREE.TorusGeometry(u * .084, u * .004, 5, 12, Math.PI), '#8f959c', px, u * .148, pz, [1.15, 0, 0]); }
  { const px = u * .64, pz = u * .02; ajoute(cyl(u * .01, u * .012, u * .22, 8), '#b9783c', px, u * .02, pz, [Math.PI / 2, 0, .25]); ajoute(boite(u * .11, u * .034, u * .034), '#5f666e', px + u * .025, u * .022, pz - u * .1, [0, -.25, 0]); }
  cousu();

  let actif = false;
  return {
    groupe, hauteur,
    /** 0 : l'appareil peine, une matière plus simple (les couches restent). */
    detail(x) { leger(x <= 0); },
    /** Le fossile se lève : on enlève les cordes et les piquets. */
    ote() { cordes.visible = false; },
    cadre(couche) { petits.position.set(couche ? u * .06 : 0, 0, couche ? u * .46 : 0); petits.rotation.y = couche ? Math.PI / 2 : 0; petits.scale.setScalar(couche ? .92 : 1); },
    creuse(px, pz, r) {
      const i0 = (px / T + .5) * n, j0 = (pz / T + .5) * n, q = r / T * n;
      for (let j = Math.max(0, Math.ceil(j0 - q)); j <= Math.min(n, j0 + q); j++) for (let i = Math.max(0, Math.ceil(i0 - q)); i <= Math.min(n, i0 + q); i++) { const f = 1 - doux((Math.hypot(i - i0, j - j0) / q - .62) / .38), k = j * m + i; if (f > vise[k]) vise[k] = f; }
      for (const c of L) if (!c.vol && Math.hypot(c.x - px, c.z - pz) < r) { c.y0 = hauteur(c.x, c.z); c.vol = calme ? 1 : .001; }
      actif = true;
    },
    degage(f) { for (let k = 0; k < m * m; k++) if (f(pos[k * 3], pos[k * 3 + 2])) vise[k] = 1; for (const c of L) if (!c.vol && f(c.x, c.z)) { c.y0 = hauteur(c.x, c.z); c.vol = calme ? 1 : .001; } actif = true; },
    /** Le sable part couche après couche, en une demi-seconde : on voit passer les couleurs. */
    image(dt) {
      if (!actif) return false; let reste = false; const v = calme ? 1 : dt * 2.6;
      for (let k = 0; k < m * m; k++) if (la[k] < vise[k]) { la[k] = Math.min(vise[k], la[k] + v); if (la[k] < vise[k]) reste = true; }
      L.forEach((c, i) => { if (c.vol > 0 && c.vol < 1) { c.vol = Math.min(1, c.vol + dt * 1.9); if (c.vol < 1) reste = true; } poseC(i); }); cailloux.instanceMatrix.needsUpdate = true;
      forme(); actif = reste; return true;
    },
    jette() { groupe.traverse(o => { if (o.isMesh) { o.geometry.dispose(); o.material.dispose(); } }); cailloux.dispose(); grain.dispose(); }
  };
}
