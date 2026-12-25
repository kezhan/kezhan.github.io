/* Académia en 3D : l'atelier du décor. Un Atelier reçoit des formes simples (boîtes chanfreinées, formes tournées, découpes
   épaisses, tuiles, feuillages) avec leur couleur, puis les fond en un à trois maillages : « mat » (couleurs par sommet), « lueur »
   (ce qui éclaire : lanternes, fenêtres) et « clair » (verre et eau, transparents). Les couleurs sont des chaînes "#RRGGBB". */
import {THREE, mergeGeometries, matiere} from "./commun3d.js";
import {mergeVertices} from "../../../ile-des-jeux/lib/BufferGeometryUtils.js";
const V = (x, y, z) => new THREE.Vector3(x, y, z), PI = Math.PI;
const couleurs = new Map();
const rvb = c => { if (!couleurs.has(c)) couleurs.set(c, new THREE.Color(c)); return couleurs.get(c); };
export const melange = (a, b, t) => "#" + rvb(a).clone().lerp(rvb(b), t).getHexString();
// a steady random: the same piece at every visit
export const hasard3D = graine => { let a = graine * 7919 + 13; return () => { a = (a * 16807) % 2147483647; return a / 2147483647; }; };
export {V, PI};

export const MATIERES = {
  mat: () => matiere({vertexColors: true}),
  clair: () => matiere({vertexColors: true, transparent: true, opacity: .42, roughness: .15, depthWrite: false}),
  lueur: () => { if (!MATIERES.l) MATIERES.l = new THREE.MeshBasicMaterial({vertexColors: true}); return MATIERES.l; }
};

export class Atelier {
  constructor(){ this.g = {mat: [], lueur: [], clair: []}; this.m = [new THREE.Matrix4()]; }
  // everything made by fn is moved, turned, scaled together
  dans(o, fn){
    const {x = 0, y = 0, z = 0, r = [0, 0, 0], e = 1} = o, s = Array.isArray(e) ? e : [e, e, e];
    const m = new THREE.Matrix4().compose(V(x, y, z), new THREE.Quaternion().setFromEuler(new THREE.Euler(...r)), V(...s));
    this.m.push(this.m[this.m.length - 1].clone().multiply(m)); fn(); this.m.pop(); return this;
  }
  // a raw geometry: c, the colour, or (x, y, z, i) => colour ; haut: a second colour, reached at the top of the shape
  geo(g, c, o = {}){
    if (g.index === null) { const n = g.attributes.position.count, l = new Array(n); for (let i = 0; i < n; i++) l[i] = i; g.setIndex(l); }
    const p = g.attributes.position, n = p.count, t = new Float32Array(n * 3), k = new THREE.Color();
    if (!g.attributes.couleurFaite) {
      let y0 = 0, y1 = 1; if (o.haut) { g.computeBoundingBox(); y0 = g.boundingBox.min.y; y1 = g.boundingBox.max.y; }
      for (let i = 0; i < n; i++) {
        k.copy(rvb(typeof c === "function" ? c(p.getX(i), p.getY(i), p.getZ(i), i) : c));
        if (o.haut) k.lerp(rvb(o.haut), (p.getY(i) - y0) / (y1 - y0 || 1));
        k.toArray(t, i * 3);
      }
      g.setAttribute("color", new THREE.BufferAttribute(t, 3));
    } else { g.setAttribute("color", g.attributes.couleurFaite); }
    for (const a of Object.keys(g.attributes)) if (!["position", "normal", "color"].includes(a)) g.deleteAttribute(a);
    const {x = 0, y = 0, z = 0, r, e} = o;
    if (r || e || x || y || z) {
      const s = e === undefined ? [1, 1, 1] : Array.isArray(e) ? e : [e, e, e];
      g.applyMatrix4(new THREE.Matrix4().compose(V(x, y, z), new THREE.Quaternion().setFromEuler(new THREE.Euler(...(r || [0, 0, 0]))), V(...s)));
    }
    const m = this.m[this.m.length - 1]; g.applyMatrix4(m);
    if (m.determinant() < 0) { const a = g.index.array; for (let i = 0; i < a.length; i += 3) { const b = a[i]; a[i] = a[i + 1]; a[i + 1] = b; } }
    this.g[o.mat || "mat"].push(g); return this;
  }
  // vertices, normals, triangles given by hand
  brut(pos, nor, tri, col, o = {}){
    const g = new THREE.BufferGeometry();
    g.setAttribute("position", new THREE.Float32BufferAttribute(pos, 3)); g.setIndex(tri);
    if (nor) g.setAttribute("normal", new THREE.Float32BufferAttribute(nor, 3)); else g.computeVertexNormals();
    if (Array.isArray(col)) { const t = []; col.forEach(c => { const k = rvb(c); t.push(k.r, k.g, k.b); }); g.setAttribute("couleurFaite", new THREE.Float32BufferAttribute(t, 3)); }
    return this.geo(g, col, o);
  }
  // a box with soft edges, its foot in the middle: 44 triangles (12 when b is 0)
  boite(x, y, z, w, h, d, c, o = {}){
    const b = o.b === undefined ? Math.min(.035, w * .3, h * .3, d * .3) : o.b, W = w / 2, D = d / 2;
    if (!b) { const g = new THREE.BoxGeometry(w, h, d); g.translate(0, h / 2, 0); return this.geo(g, c, {...o, x, y, z}); }
    const pos = [], nor = [], tri = [], id = {};
    for (const sx of [-1, 1]) for (const sy of [-1, 1]) for (const sz of [-1, 1]) [0, 1, 2].forEach(a => {
      id[[sx, sy, sz, a]] = pos.length / 3;
      pos.push(sx * (W - (a === 0 ? 0 : b)), h / 2 + sy * (h / 2 - (a === 1 ? 0 : b)), sz * (D - (a === 2 ? 0 : b)));
      nor.push(a === 0 ? sx : 0, a === 1 ? sy : 0, a === 2 ? sz : 0);
    });
    const face = (l, n) => {   // wound so that it looks along n
      const P = i => V(pos[i * 3], pos[i * 3 + 1], pos[i * 3 + 2]), q = P(l[1]).sub(P(l[0])).cross(P(l[2]).sub(P(l[0])));
      if (q.dot(n) < 0) l.reverse();
      for (let i = 1; i < l.length - 1; i++) tri.push(l[0], l[i], l[i + 1]);
    };
    const S = [-1, 1], U = [[-1, -1], [1, -1], [1, 1], [-1, 1]], cle = (a, v, i, j) => { const k = [0, 0, 0]; k[a] = v; k[(a + 1) % 3] = i; k[(a + 2) % 3] = j; return k; };
    [0, 1, 2].forEach(a => {
      S.forEach(s => face(U.map(([i, j]) => id[[...cle(a, s, i, j), a]]), V(...cle(a, s, 0, 0))));
      const p = (a + 1) % 3, q = (a + 2) % 3;   // the edges along a
      S.forEach(i => S.forEach(j => face([id[[...cle(a, -1, i, j), p]], id[[...cle(a, 1, i, j), p]], id[[...cle(a, 1, i, j), q]], id[[...cle(a, -1, i, j), q]]], V(...cle(a, 0, i, j)))));
    });
    S.forEach(i => S.forEach(j => S.forEach(k => face([0, 1, 2].map(a => id[[i, j, k, a]]), V(i, j, k)))));
    return this.brut(pos, nor, tri, c, {...o, x, y, z});
  }
  // a profile [[radius, height], ...] from bottom to top, turned around y (n sides), or led around a rectangle (carre: [w, d],
  // the radius is then what sticks out of it) ; a crease where it bends hard ; c may be a colour per segment
  tour(x, y, z, profil, n, c, o = {}){
    const pos = [], nor = [], tri = [], col = [], R = o.carre, dir = [];
    if (R) [[1, 1], [1, -1], [-1, -1], [-1, 1], [1, 1]].forEach(d => dir.push(d));
    else for (let i = 0; i <= n; i++) { const a = (o.a0 || 0) + (o.arc || 2 * PI) * i / n; dir.push([Math.sin(a), Math.cos(a)]); }
    const norm = profil.slice(1).map((p, i) => { const q = profil[i], u = p[0] - q[0], v = p[1] - q[1], l = Math.hypot(u, v) || 1; return [v / l, -u / l]; });
    const mele = (a, b) => { if (!b || a[0] * b[0] + a[1] * b[1] < (o.pli === undefined ? .75 : o.pli)) return a; const u = a[0] + b[0], v = a[1] + b[1], l = Math.hypot(u, v); return [u / l, v / l]; };
    const pt = ([r, h], d) => R ? [d[0] * (R[0] / 2 + r), h, d[1] * (R[1] / 2 + r)] : [d[0] * r * (o.ex || 1), h, d[1] * r * (o.ez || 1)];
    for (let s = 0; s < norm.length; s++) {
      const bas = mele(norm[s], norm[s - 1]), haut = mele(norm[s], norm[s + 1]), k = Array.isArray(c) ? c[s % c.length] : c;
      const plat = R || o.facettes, pas = plat ? 1 : 0;
      if (plat) for (let i = 0; i < dir.length - 1; i++) {
        const q = pos.length / 3, a = dir[i], b = dir[i + 1], mx = a[0] + b[0], mz = a[1] + b[1], l = Math.hypot(mx, mz) || 1;
        [[profil[s], a, bas], [profil[s], b, bas], [profil[s + 1], b, haut], [profil[s + 1], a, haut]].forEach(([p, d, v]) => {
          pos.push(...pt(p, d)); nor.push(mx / l * v[0], v[1], mz / l * v[0]); col.push(typeof k === "function" ? k(i, s) : k); });
        tri.push(q, q + 1, q + 2, q, q + 2, q + 3);
      } else {
        const q = pos.length / 3;
        dir.forEach((d, i) => [[profil[s], bas], [profil[s + 1], haut]].forEach(([p, v]) => { pos.push(...pt(p, d)); nor.push(d[0] * v[0], v[1], d[1] * v[0]); col.push(typeof k === "function" ? k(i, s) : k); }));
        for (let i = 0; i < dir.length - 1; i++) {
          const a = q + 2 * i;
          if (profil[s][0] > 1e-6) tri.push(a, a + 2, a + 1 + (profil[s + 1][0] > 1e-6 ? 2 : 0));
          if (profil[s + 1][0] > 1e-6) tri.push(a, a + 3, a + 1);
        }
      }
    }
    return this.brut(pos, nor, tri, col, {...o, x, y, z, haut: undefined});
  }
  // a cylinder with soft rims, standing ; r2: its top radius
  cyl(x, y, z, r, h, c, o = {}){
    const r2 = o.r2 === undefined ? r : o.r2, b = o.b === undefined ? Math.min(.025, r2 * .35, h * .3) : o.b, n = o.n || 12, k = o.dessus || c;
    const p = [[r, 0]]; if (r2 > .001 && b) p.push([r2 + (r - r2) * b / h, h - b], [r2 - b, h], [0, h]); else p.push([r2, h], [0, h]);
    if (o.dessous) p.unshift([0, 0]);
    const cs = p.slice(1).map((q, i) => i === p.length - 2 ? k : c);
    return this.tour(x, y, z, p, n, cs, o);
  }
  // a stick from p to q
  tige(p, q, r, c, o = {}){
    const a = V(...p), b = V(...q), d = b.clone().sub(a), l = d.length(), g = new THREE.CylinderGeometry(o.r2 === undefined ? r : o.r2, r, l, o.n || 6, 1, !!o.ouvert);
    g.translate(0, l / 2, 0); g.applyQuaternion(new THREE.Quaternion().setFromUnitVectors(V(0, 1, 0), d.normalize())); g.translate(...p);
    return this.geo(g, c, o);
  }
  // a rope, a stem, an arch through points
  tube(pts, r, c, o = {}){ return this.geo(new THREE.TubeGeometry(new THREE.CatmullRomCurve3(pts.map(p => V(...p)), !!o.ferme), o.seg || pts.length * 2, r, o.n || 5, !!o.ferme), c, o); }
  boule(x, y, z, r, c, o = {}){
    const e = Array.isArray(r) ? r : [r, r, r], n = o.n === undefined ? 1 : o.n;
    const g = n === "s" ? new THREE.SphereGeometry(1, o.seg || 14, o.seg2 || 9) : ico(n).clone();
    return this.geo(g, c, {...o, x, y, z, e});
  }
  anneau(x, y, z, r, e, c, o = {}){ return this.geo(new THREE.TorusGeometry(r, e, o.n || 6, o.seg || 18, o.arc || 2 * PI), c, {...o, x, y, z}); }
  // a cut-out board facing +z: pts [[x, y], ...] (or a THREE.Shape), ep thick, its back at z ; b: bevel ; trous: holes
  forme(pts, c, o = {}){
    const s = pts.isShape ? pts : new THREE.Shape(pts.map(p => new THREE.Vector2(...p)));
    (o.trous || []).forEach(t => s.holes.push(new THREE.Path(t.map(p => new THREE.Vector2(...p)))));
    const ep = o.ep === undefined ? .04 : o.ep, b = o.b || 0;
    if (!ep) return this.geo(new THREE.ShapeGeometry(s, o.seg || 6), c, o);
    const g = new THREE.ExtrudeGeometry(s, {depth: ep - b, bevelEnabled: b > 0, bevelThickness: b, bevelSize: b, bevelOffset: -b, bevelSegments: 1, curveSegments: o.seg || 6, steps: 1});
    if (o.cote) { const nr = g.attributes.normal, k = o.cote; return this.geo(g, (a, bb, cc, i) => Math.abs(nr.getZ(i)) > .9 ? c : k, o); }
    return this.geo(g, c, o);
  }
  // a surface f(u, v) => [x, y, z], seen from the side of du x dv ; c(u, v) or a colour ; dos: seen from behind as well
  surface(f, nu, nv, c, o = {}){
    const pos = [], tri = [], col = [];
    for (let j = 0; j <= nv; j++) for (let i = 0; i <= nu; i++) { pos.push(...f(i / nu, j / nv)); col.push(typeof c === "function" ? c(i / nu, j / nv) : c); }
    for (let j = 0; j < nv; j++) for (let i = 0; i < nu; i++) { const a = j * (nu + 1) + i, b = a + 1, d = a + nu + 1, e = d + 1; tri.push(a, b, e, a, e, d); }
    this.brut(pos, null, tri, col, o);
    if (o.dos) { const t = []; for (let i = 0; i < tri.length; i += 3) t.push(tri[i], tri[i + 2], tri[i + 1]); this.brut(pos.slice(), null, t, typeof o.dos === "string" ? o.dos : col, o); }
    return this;
  }
  // rows of round tiles on the slope a (bottom left), b (bottom right), c (top right), d (top left): each row overlaps the one below
  tuiles(a, b, c, d, rangs, cols, k, o = {}){
    a = V(...a); b = V(...b); c = V(...c); d = V(...d);
    const nrm = b.clone().sub(a).cross(d.clone().sub(a)).normalize(), ep = o.ep || .045, S = o.droit ? 1 : 4, creux = o.droit ? 0 : .3;
    const P = (u, v, e) => a.clone().lerp(b, u).lerp(d.clone().lerp(c, u), v).addScaledVector(nrm, e);
    // what is seen from below, under the overhang
    { const q = [P(0, 0, -.015), P(0, 1, -.015), P(1, 1, -.015), P(1, 0, -.015)].flatMap(p => [p.x, p.y, p.z]); this.brut(q, null, [0, 1, 2, 0, 2, 3], melange(Array.isArray(k) ? k[0] : k, "#3a2430", .5), {}); }
    if (o.droit) {   // square slates, each its own shade
      for (let r = 0; r < rangs; r++) for (let i = -1; i < cols; i++) {
        const dec = r % 2 ? .5 : 0, u0 = Math.max(0, (i + dec) / cols), u1 = Math.min(1, (i + 1 + dec) / cols); if (u1 - u0 < .01) continue;
        const kr = melange(Array.isArray(k) ? k[0] : k, "#ffffff", [.02, .13, .07][(r * 5 + i * 3 + 9) % 3]), som = melange(kr, "#1b1030", .4), pos = [], nor = [], j = .007;
        [[r / rangs, ep * .1], [r / rangs, ep], [Math.min(1, (r + 1.1) / rangs), ep * .1]].forEach(([v, e]) => [u0 + j, u1 - j].forEach(u => { const p = P(u, v, e); pos.push(p.x, p.y, p.z); nor.push(nrm.x, nrm.y, nrm.z); }));
        this.brut(pos, nor, [0, 1, 3, 0, 3, 2, 2, 3, 5, 2, 5, 4], [som, som, kr, kr, melange(kr, som, .5), melange(kr, som, .5)], {});
      }
      const q = [P(0, 0, .002), P(1, 0, .002), P(1, 1, .002), P(0, 1, .002)].flatMap(p => [p.x, p.y, p.z]); return this.brut(q, null, [0, 1, 2, 0, 2, 3], melange(Array.isArray(k) ? k[0] : k, "#1b1030", .4), {});
    }
    for (let r = 0; r < rangs; r++) {
      const pos = [], tri = [], col = [], n = cols * S, kr = Array.isArray(k) ? k[r % k.length] : k, som = melange(kr, "#1b1030", .36), clair = melange(kr, "#ffffff", .08);
      const dec = o.droit ? 0 : r % 2 ? .5 / cols : 0;
      for (let i = 0; i <= n; i++) {
        const u = i / n, ph = ((u + dec) * cols) % 1, arc = Math.sqrt(Math.max(0, 1 - (2 * ph - 1) ** 2));
        const v0 = Math.max(0, (r + (r ? creux * (1 - arc) - creux * .5 : 0)) / rangs), v1 = Math.min(1, (r + 1.2) / rangs), vm = v0 + (v1 - v0) * .55;
        [[v0, ep * .1, som], [v0, ep, clair], [vm, ep * .55, kr], [v1, ep * .1, som]].forEach(([v, e, cc]) => { const p = P(u, v, e); pos.push(p.x, p.y, p.z); col.push(cc); });
      }
      const nor = []; for (let i = 0; i <= n; i++) for (let j = 0; j < 4; j++) nor.push(nrm.x, nrm.y, nrm.z);   // the lips too: a soft edge
      for (let i = 0; i < n; i++) for (let j = 0; j < 3; j++) { const q = i * 4 + j; tri.push(q, q + 4, q + 5, q, q + 5, q + 1); }
      this.brut(pos, nor, tri, col, {});
    }
    return this;
  }
  // a cloud of leaves: balls [x, y, z, r], what hides inside the others is removed ; k: {bas, base, haut}
  nuage(boules, k, o = {}){
    const n = o.n === undefined ? 1 : o.n, pos = [], nor = [], col = [], sy = o.sy || 1, c = boules.reduce((s, b) => s.add(V(b[0], b[1], b[2])), V(0, 0, 0)).divideScalar(boules.length);
    const dans = (p, i) => boules.some((b, j) => j !== i && Math.hypot(p.x - b[0], (p.y - b[1]) / sy, p.z - b[2]) < b[3] * [.8, .93, .98][Math.min(n, 2)]);
    const y0 = Math.min(...boules.map(b => b[1] - b[3] * sy)), y1 = Math.max(...boules.map(b => b[1] + b[3] * sy)), src = ico(n), sp = src.attributes.position, id = src.index, T = new THREE.Color(), L = V(-.45, .8, .4).normalize();
    boules.forEach((b, i) => {
      const q = new THREE.Quaternion().setFromEuler(new THREE.Euler(i * 1.7, i * 2.3, i));
      for (let t = 0; t < id.count; t += 3) {
        const d = [0, 1, 2].map(j => V(0, 0, 0).fromBufferAttribute(sp, id.getX(t + j)).applyQuaternion(q)), p = d.map(v => V(b[0] + v.x * b[3], b[1] + v.y * b[3] * sy, b[2] + v.z * b[3]));
        if (p.every(v => dans(v, i)) && dans(p[0].clone().add(p[1]).add(p[2]).divideScalar(3), i)) continue;   // hidden by its neighbours, whose flat faces dip under their spheres
        if (o.sol !== undefined && p.every(v => v.y < o.sol)) continue;
        d.forEach((v, j) => {
          const g = p[j].clone().sub(c).normalize(), m = v.clone().lerp(g, o.doux === undefined ? .3 : o.doux).normalize();
          pos.push(p[j].x, p[j].y, p[j].z); nor.push(m.x, m.y, m.z);
          const h = (p[j].y - y0) / (y1 - y0), l = m.dot(L) * .6 + (h - .45) * .9;
          T.copy(rvb(k.base)); if (l > 0) T.lerp(rvb(k.haut), Math.min(1, l * 1.25)); else T.lerp(rvb(k.bas), Math.min(1, -l * 1.5));
          col.push("#" + T.getHexString());
        });
      }
    });
    return this.brut(pos, nor, pos.map((_, i) => i).slice(0, pos.length / 3), col, o);
  }
  // a little five-petalled flower looking along n, flat but domed: 20 triangles
  fleurette(p, n, r, c, coeur = "#FFD54A", o = {}){
    const q = new THREE.Quaternion().setFromUnitVectors(V(0, 0, 1), V(...n).normalize()), N = V(...n).normalize(), pos = [], nor = [], tri = [], col = [], c2 = melange(c, "#8a4a7a", .16);
    const pt = (x, y, z, k) => { const v = V(x, y, z).applyQuaternion(q).add(V(...p)); pos.push(v.x, v.y, v.z); nor.push(N.x, N.y, N.z); col.push(k); };
    pt(0, 0, r * .1, c2);
    for (let i = 0; i < 15; i++) { const k = i % 3, a = (Math.floor(i / 3) + [0, .3, .7][k]) * 2 * PI / 5 + .3, d = k ? r : r * .62; pt(Math.cos(a) * d, Math.sin(a) * d, r * .22, k ? c : c2); }
    for (let i = 0; i < 15; i++) tri.push(0, 1 + i, 1 + (i + 1) % 15);
    const b = pos.length / 3; pt(0, 0, r * .4, coeur); for (let i = 0; i < 5; i++) { const a = i * 2 * PI / 5; pt(Math.cos(a) * r * .34, Math.sin(a) * r * .34, r * .2, coeur); }
    for (let i = 0; i < 5; i++) tri.push(b, b + 1 + i, b + 1 + (i + 1) % 5);
    return this.brut(pos, nor, tri, col, o);
  }
  // a blade of grass, seen from both sides, its light comes from above ; p: foot, d: where the tip leans, h: height
  brin(p, d, h, w, bas, haut){
    const l = Math.hypot(d[0], d[1]) || 1, cote = d[2] === undefined ? [1, 0] : [Math.cos(d[2]), Math.sin(d[2])], pos = [], nor = [], col = [], tri = [], f = [[0, 1, 0], [.5, .85, .22], [1, 0, 1]];
    const nx = -cote[1] * .5, nz = cote[0] * .5;
    f.forEach(([t, k, av], i) => { const x = p[0] + d[0] * av, y = p[1] + h * t, z = p[2] + d[1] * av;
      (k ? [-1, 1] : [0]).forEach(s => { pos.push(x + cote[0] * s * w * k / 2, y, z + cote[1] * s * w * k / 2); nor.push(nx + s * cote[0] * .3, .8, nz + s * cote[1] * .3); col.push(i === 0 ? bas : i === 1 ? melange(bas, haut, .55) : haut); }); });
    [[0, 1, 3], [0, 3, 2], [2, 3, 4]].forEach(t => tri.push(...t, t[0], t[2], t[1]));
    return this.brut(pos, nor, tri, col, {});
  }
  // one mesh per matter ; ombre: a soft darkening near the ground
  fin(o = {}){
    const r = [];
    for (const m of ["mat", "lueur", "clair"]) {
      if (!this.g[m].length) continue;
      const g = mergeGeometries(this.g[m], false), p = g.attributes.position, c = g.attributes.color, s = o.ombre === undefined ? .22 : o.ombre, H = o.hOmbre || .45;
      if (m === "mat" && s) for (let i = 0; i < p.count; i++) { const t = Math.min(1, Math.max(0, p.getY(i) / H)), f = 1 - s * (1 - t) * (1 - t); c.setXYZ(i, c.getX(i) * f, c.getY(i) * f, c.getZ(i) * f); }
      g.computeBoundingSphere(); g.computeBoundingBox(); r.push({geometrie: g, matiere: MATIERES[m](), sorte: m});
    }
    return r;
  }
}
const icos = {};
function ico(n){
  if (!icos[n]) { let g = new THREE.IcosahedronGeometry(1, n); g.deleteAttribute("uv"); g.deleteAttribute("normal"); g = mergeVertices(g, 1e-4); g.setAttribute("normal", g.attributes.position.clone()); icos[n] = g; }
  return icos[n];
}
// where a ray from the heart of a cloud comes out: {p, n}, to lay flowers and fruit on it
export function surNuage(boules, dir, sy = 1){
  const c = boules.reduce((s, b) => s.add(V(b[0], b[1], b[2])), V(0, 0, 0)).divideScalar(boules.length), d = V(...dir).normalize();
  let t = 0, m = null;
  boules.forEach(b => {   // the ellipsoids are brought back to balls by flattening the ray
    const o = V(c.x - b[0], (c.y - b[1]) / sy, c.z - b[2]), e = V(d.x, d.y / sy, d.z), A = e.dot(e), B = o.dot(e), D = B * B - A * (o.dot(o) - b[3] * b[3]);
    if (D > 0) { const s = (-B + Math.sqrt(D)) / A; if (s > t) { t = s; m = b; } }
  });
  const p = c.clone().addScaledVector(d, t), n = m ? V((p.x - m[0]), (p.y - m[1]) / (sy * sy), p.z - m[2]).normalize() : d;
  return {p: p.toArray(), n: n.toArray()};
}
// outlines for forme()
export const arche = (w, h, n = 8, y = 0) => { const r = w / 2, l = [[-r, y], [r, y]]; for (let i = 0; i <= n; i++) { const a = PI * i / n; l.push([Math.cos(a) * r, y + h - r + Math.sin(a) * r]); } return l; };
export const rond = (r, n = 16, x = 0, y = 0) => Array.from({length: n}, (_, i) => [x + Math.cos(2 * PI * i / n) * r, y + Math.sin(2 * PI * i / n) * r]);
export const rect = (w, h, r = 0, x = 0, y = 0, n = 3) => { const l = []; if (!r) return [[x - w / 2, y - h / 2], [x + w / 2, y - h / 2], [x + w / 2, y + h / 2], [x - w / 2, y + h / 2]];
  [[1, -1, -PI / 2], [1, 1, 0], [-1, 1, PI / 2], [-1, -1, PI]].forEach(([sx, sy, a]) => { for (let i = 0; i <= n; i++) l.push([x + sx * (w / 2 - r) + Math.cos(a + PI / 2 * i / n) * r, y + sy * (h / 2 - r) + Math.sin(a + PI / 2 * i / n) * r]); }); return l; };
export const etoile = (r, n = 5, k = .45, x = 0, y = 0) => Array.from({length: 2 * n}, (_, i) => { const a = PI / 2 + PI * i / n, d = i % 2 ? r * k : r; return [x + Math.cos(a) * d, y + Math.sin(a) * d]; });
export const coeur = (r, x = 0, y = 0) => Array.from({length: 18}, (_, i) => { const t = 2 * PI * i / 18; return [x + r * Math.sin(t) ** 3, y + r * (13 * Math.cos(t) - 5 * Math.cos(2 * t) - 2 * Math.cos(3 * t) - Math.cos(4 * t)) / 16]; }).reverse();

/* ---------- what several pieces share ---------- */
// a window on the wall z, its foot at y ; o: {cadre, volets, bac, croix: [cols, rows], appui}
export function fenetre(A, x, y, z, w, h, o = {}){
  const k = o.cadre || "#FFFFFF", t = o.t || .055, [nx, ny] = o.croix || [2, 2];
  A.dans({x, y, z, r: [0, o.ry || 0, 0]}, () => {
    A.surface((u, v) => [(u - .5) * w, v * h, .02], 1, 1, (u, v) => v > .5 ? (o.verre2 || "#A9DEF8") : (o.verre || "#7EC4EC"));
    if (o.eclat !== false) A.forme([[-w * .38, h * .3], [-w * .22, h * .3], [w * .02, h * .85], [-w * .14, h * .85]], "#DFF4FF", {ep: 0, z: .03});
    [-1, 1].forEach(s => A.boite(s * w / 2, -t / 2, .035, t, h + t, .1, k, {b: .015}));
    A.boite(0, h - t / 2, .035, w + t, t, .11, k, {b: .015}).boite(0, -t / 2, .045, w + t + (o.appui || 0), t, .13, k, {b: .015});
    for (let i = 1; i < nx; i++) A.boite((i / nx - .5) * w, 0, .035, t * .55, h, .05, k, {b: 0});
    for (let j = 1; j < ny; j++) A.boite(0, h * j / ny - t * .28, .035, w, t * .55, .05, k, {b: 0});
    if (o.volets) [-1, 1].forEach(s => { const W = w * .42, X = s * (w / 2 + t / 2 + W / 2 + .01);
      A.boite(X, -.02, .03, W, h + .04, .06, o.volets, {b: .015}); [.09, .55].forEach(v => A.boite(X, h * v, .065, W * .62, h * .36, .025, melange(o.volets, "#ffffff", .2), {b: 0})); });
    if (o.bac) jardiniere(A, 0, -.16, .13, w * 1.02, o.fleurs || "#FF5A66", o.bac === true ? "#A9623A" : o.bac);
  });
}
export function jardiniere(A, x, y, z, w, c, bois = "#A9623A"){
  A.boite(x, y, z, w, .15, .18, bois, {haut: melange(bois, "#ffffff", .15), b: .02});
  const n = 3; for (let i = 0; i < n; i++) A.boule(x + (i - 1) * w * .32, y + .17, z, [w * .2, .075, .09], "#46AE54", {n: 0, haut: "#7BD069"});
  for (let i = 0; i < n; i++) A.fleurette([x + (i - 1) * w * .33, y + .235 + (i % 2) * .03, z + .07], [0, .55, 1], .085, c, "#FFE27A");
}
// an arched door on the wall z ; o: {cadre, c, l, poignee, hublot, marche}
export function porte(A, x, y, z, w, h, o){
  const t = o.t || .07, k = o.c, n = 10;
  A.dans({x, y, z}, () => {
    A.forme(arche(w + 2 * t, h + t, n), o.cadre, {ep: .09, trous: [arche(w, h, n)], b: 0, z: 0});
    A.forme(arche(w, h, n), k, {ep: .045, haut: melange(k, "#ffffff", .1)});
    const r = w / 2, m = o.planches || 3;
    for (let i = 1; i < m; i++) { const X = (i / m - .5) * w, H = h - r + Math.sqrt(r * r - X * X) - .02; A.boite(X, .01, .045, .016, H, .012, melange(k, "#000020", .35), {b: 0}); }
    A.forme([[-w * .5, 0], [-w * .36, 0], [-w * .36, h - r + r * .68], [-w * .5, h - r]], melange(k, "#ffffff", .2), {ep: 0, z: .049});
    A.boule(w * .33, h * .4, .085, .042, o.poignee || "#FFD04A", {n: 0});
    if (o.hublot) { A.forme(rond(o.hublot, 14), "#8FD3F5", {ep: .02, y: h * .68, z: .05}); A.anneau(0, h * .68, .065, o.hublot, .026, "#E6B23C", {n: 5, seg: 14}); }
    if (o.marche) A.boite(0, -.05, .14, w * 1.35, .07, .3, o.marche);
  });
}
// a stone foundation, its joints drawn on the front
export function socle(A, w, h, d, c, o = {}){
  const f = melange(c, "#3a3050", .2);
  A.tour(o.x || 0, 0, o.z || 0, [[0, 0], [0, h - .035], [-.035, h], [-.2, h]], 4, [c, melange(c, "#ffffff", .5), melange(c, "#ffffff", .3)], {carre: [w, d]});
  A.surface((u, v) => [(o.x || 0) + (u - .5) * (w - .38), h, (o.z || 0) + (.5 - v) * (d - .38)], 1, 1, melange(c, "#ffffff", .3));
  const n = Math.round(w / .55); for (let i = 1; i < n; i++) A.boite((o.x || 0) + (i / n - .5) * w + (i % 2 ? .05 : -.04), .01, (o.z || 0) + d / 2, .022, h - .06, .012, f, {b: 0});
}
// a little tuft of grass
export function touffe(A, x, z, r = .12, n = 5, h = .2, bas = "#3E9C4A", haut = "#7CCB5E", s = 1){
  const H = hasard3D(s + Math.round(Math.abs(x * 37 + z * 91))); for (let i = 0; i < n; i++) { const a = i / n * 2 * PI + H(), d = r * .4; A.brin([x + Math.cos(a) * d, 0, z + Math.sin(a) * d], [Math.cos(a) * r, Math.sin(a) * r, H() * .8 - .4], h * (.7 + H() * .5), .05, bas, haut); }
}
export function champignon(A, x, y, z, e = 1, c = "#EE4B4B"){
  A.cyl(x, y, z, .055 * e, .16 * e, "#FFF3DC", {r2: .045 * e, n: 7, b: 0});
  A.tour(x, y + .13 * e, z, [[.05 * e, .02 * e], [.14 * e, 0], [.13 * e, .06 * e], [.075 * e, .125 * e], [0, .15 * e]], 10, ["#F3C9B0", c, c, melange(c, "#ffffff", .15)], {pli: .2});
  [[.09, .4], [.085, 2.5], [.08, 4.4], [.0, 0], [.1, 5.7]].forEach(([d, a], i) => { const n = [Math.sin(a) * d * 8, .9, Math.cos(a) * d * 8], h = d ? .115 : .153;
    A.geo(new THREE.CircleGeometry(.022 * e, 5), "#FFFFFF", {r: [0, 0, 0], ...orienter(n), x: x + Math.sin(a) * d * e, y: y + (.13 + h - (d ? .012 : 0)) * e + .006, z: z + Math.cos(a) * d * e}); });
}
export const orienter = n => { const e = new THREE.Euler().setFromQuaternion(new THREE.Quaternion().setFromUnitVectors(V(0, 0, 1), V(...n).normalize())); return {r: [e.x, e.y, e.z]}; };
// a string of little flags between points
export function fanions(A, pts, c, o = {}){
  A.tube(pts, .012, o.corde || "#5B4A5E", {n: 3, seg: o.seg || 14});
  const q = new THREE.CatmullRomCurve3(pts.map(p => V(...p))), n = o.n || 8, t = o.t || .15;
  for (let i = 0; i < n; i++) { const p = q.getPointAt((i + .5) / n), d = q.getTangentAt((i + .5) / n), k = c[i % c.length];
    A.forme([[-t * .45, 0], [0, -t], [t * .45, 0]], k, {ep: .015, x: p.x, y: p.y, z: p.z + (o.dz || .005), r: [0, -Math.atan2(d.z, d.x), 0]}); }
}
// a cushion of leaves dotted with flowers
export function massif(A, x, z, r, c, o = {}){
  const l = [[x - r * .45, r * .3, z, r * .5], [x + r * .45, r * .3, z, r * .5], [x, r * .45, z, r * .6]];
  A.nuage(l, {bas: "#2F8A45", base: "#49B056", haut: "#7ED070"}, {n: o.n === undefined ? 1 : o.n, sol: 0});
  c.forEach((k, i) => { const a = (i / Math.max(1, c.length - 1) - .5) * 2.2, s = surNuage(l, [Math.sin(a), .35 + (i % 2) * .5, Math.cos(a)]); A.fleurette(s.p, s.n, o.t || r * .26, k, k === "#FFD54A" ? "#FF9F3A" : "#FFD54A"); });
}
