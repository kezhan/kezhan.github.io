/* Le grand chantier, série difficile : les scènes des neuf missions, et le déroulement commun.
 * Une scène reçoit l'état s à chaque image et se redessine : {e : l'étape, d : ses données, v : le nombre réglé, k : l'avancée de l'essai
 * de 0 à 1, essai, ok, sens (-1 trop petit, 1 trop grand), fini}. Les questions et les réponses sont dans donnees9.js. */
import { M9 } from './donnees9.js';
import { mel, borne, lisse, amorti, TAU } from './monde.js';

export const nb9 = v => String(Math.round(v * 100) / 100).replace('.', ',');
const avecU = (v, u) => nb9(v) + ' ' + (v < 2 && /s$/.test(u) ? u.slice(0, -1) : u);
const Z = 9;

/* ---- les petites pièces fabriquées ici ---- */
export function atelier(M, bloc, codes) {
  const T = M.T, mats = {}, mat = (c, o) => mats[c + JSON.stringify(o || 0)] || (mats[c + JSON.stringify(o || 0)] = new T.MeshStandardMaterial(Object.assign({color: c, roughness: 0.6, metalness: 0.05}, o)));
  const mesh = (g, m) => { const o = new T.Mesh(g, m); o.castShadow = o.receiveShadow = true; return o; };
  /* un cylindre dont l'axe regarde la caméra (z) ou monte (y) */
  const cyl = (r, l, c, axe = 'z', o) => { const g = new T.CylinderGeometry(r, r, l, 40); if (axe === 'z') g.rotateX(Math.PI / 2); return mesh(g, mat(c, o)); };
  function roue(n, u, c) {      // une roue dentée de n dents ; u : rayon par dent
    const g = new T.Group(), r = n * u, p = TAU * u; g.add(cyl(r - p * 0.2, 0.26, c)); const D = new T.InstancedMesh(new T.BoxGeometry(p * 0.62, p * 0.46, 0.26), mat(c), n), m = new T.Matrix4(), q = new T.Quaternion(), ax = new T.Vector3(0, 0, 1), un = new T.Vector3(1, 1, 1);
    for (let i = 0; i < n; i++) { const a = TAU * i / n; q.setFromAxisAngle(ax, a); m.compose(new T.Vector3(Math.cos(a) * r, Math.sin(a) * r, 0), q, un); D.setMatrixAt(i, m); } D.castShadow = true; D.frustumCulled = false; g.add(D);
    if (r > 0.7) { const e = cyl(r * 0.72, 0.04, 0xfff3d6); e.position.z = 0.13; g.add(e); for (let i = 0; i < 3; i++) { const b = mesh(new T.BoxGeometry(r * 1.44, r * 0.16, 0.06), mat(c)); b.position.z = 0.14; b.rotation.z = Math.PI * i / 3; g.add(b); } }
    const x = cyl(Math.max(0.07, r * 0.13), 0.42, 0x4a4f57); g.add(x); const pt = cyl(Math.max(0.05, r * 0.09), 0.05, 0xff3b30); pt.position.set(r * 0.8, 0, 0.16); g.add(pt); return g;
  }
  return {T, mat, mesh, cyl, roue, b: (l, h, p, c, code) => bloc(M, l, h, p, c, codes[code || 'bois'])};
}

/* une étiquette qui regarde toujours la caméra ; « @h » et « @a » dessinent une flèche qui tourne (sens de l'horloge, ou l'autre) */
function etiquette(T, o = {}) {
  const s = new T.Sprite(new T.SpriteMaterial({transparent: true, depthTest: false, depthWrite: false, toneMapped: false})); s.renderOrder = 9; let vu = null, l = 1; const c = typeof document === 'undefined' ? null : document.createElement('canvas');
  s.ecrit = t => { t = t == null ? '' : String(t).replace(/ /g, '\u00a0'); s.visible = !!t; if (t === vu || !t || !c) return s; vu = t; const x = c.getContext('2d'), F = '800 62px "Baloo 2", system-ui, sans-serif'; x.font = F; const w = t[0] === '@' ? 100 : Math.ceil(x.measureText(t).width) + 46; c.width = w; c.height = 92; l = w / 92;
    x.fillStyle = o.fond || 'rgba(255,250,240,.96)'; x.beginPath(); if (x.roundRect) x.roundRect(2, 2, w - 4, 88, 40); else x.rect(2, 2, w - 4, 88); x.fill(); x.fillStyle = x.strokeStyle = o.encre || '#3a2a18';
    if (t[0] === '@') { const h = t[1] === 'h'; x.lineWidth = 9; x.beginPath(); x.arc(50, 48, 24, h ? -2.4 : -0.7, h ? 2 : -5.2, !h); x.stroke(); const a = h ? 2 : -5.2 , px = 50 + 24 * Math.cos(a), py = 48 + 24 * Math.sin(a), d = a + (h ? 1 : -1) * Math.PI / 2; x.beginPath(); for (const [k, q] of [[0, 20], [2.3, 17], [-2.3, 17]]) x.lineTo(px + Math.cos(d + k) * q, py + Math.sin(d + k) * q); x.fill(); }
    else { x.font = F; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(t, w / 2, 50); }
    if (s.material.map) s.material.map.dispose(); const m = new T.CanvasTexture(c); if (T.SRGBColorSpace) m.colorSpace = T.SRGBColorSpace; m.generateMipmaps = false; m.minFilter = T.LinearFilter; s.material.map = m; s.material.needsUpdate = true; return s; };
  s.taille = h => { s.scale.set(h * l, h, 1); return s; }; s.visible = false; return s;
}

/* ================================================================ LES SCÈNES : (J, A) => {cadre(debout, s), maj(dt, s)} */
const SCENES = {
  leviers(J, A, K) {
    const M = J.M, T = A.T, U = 1.35, HP = 0.6, G = K.G, P = new T.Group(), y0 = K.y0; P.position.y = HP; G.add(P); const cale = M.copie('cale'); cale.scale.setScalar(HP / 0.55 * 0.93); G.add(cale);
    const bois = A.b(1, 0.13, 0.42, 0xd9a052); bois.position.y = 0.07; P.add(bois); const roc = M.copie('rocher'), carre = A.b(0.85, 0.7, 0.8, 0xb9b4a9, 'beton'); P.add(roc, carre); const w = J.prendre('ouvriere'), w2 = J.prendre('ouvrier'), E = K.etqs(5), ta = K.trait(0xff7a3a), tb = K.trait(0x3fa7ff), tc = K.trait(0x3fa7ff); let ang = 0;
    return {
      cadre: (D, s) => { const b = s.d.b || 2.6; return D ? {x: K.x0 + (b - 0.6) * U / 2 + 0.25, y: 0.95, z: Z, l: 6.3, h: 4.4, az: -5, el: 12} : {x: K.x0 + (b - 0.6) * U / 2 + 0.3, y: 1, z: Z, l: 10, h: 3.9, az: -5, el: 12}; },
      maj(dt, s) {
        const d = s.d, a = d.a * U, b = (d.b || s.v) * U, long = s.e === 1 ? 3.5 * U : b + 0.15, max = Math.asin(Math.min(0.9, (HP - 0.05) / b)); let but = 0; if (s.essai || s.fini) but = s.leve ? max * lisse(0, 0.7, s.k) : 0.014 * Math.sin(M.temps * 34);
        ang = s.leve || s.essai ? but : mel(ang, 0, amorti(6, dt)); P.rotation.z = -ang; bois.scale.x = a + 0.45 + long; bois.position.x = (long - a - 0.45) / 2; const bl = s.e === 2; roc.visible = !bl; carre.visible = bl; roc.position.set(-a, 0.1, 0); roc.scale.setScalar(s.e === 1 ? 0.66 : 0.76); carre.position.set(-a, 0.49, 0); if (bl) carre.scale.setScalar(0.72 + 0.4 * (s.v - 60) / 260);
        const main = (o, x, z, cap) => { const hy = HP + 0.12 - Math.sin(ang) * x, hx = Math.cos(ang) * x; if (cap) o.placer(K.x0 + hx + 0.55, z, Math.PI, 'repos'); else o.placer(K.x0 + hx, z - 0.68, -Math.PI / 2, 'repos'); o.y = y0; const act = s.essai || s.fini; o.pose = act ? 'appuie' : 'repos'; o.a = act ? [-0.6 - ang * 0.5, 1.15, 1.15, 0.3, -0.25, 0] : [-0.34, 0.95, 0.95, 0.1, -0.1, 0]; o.effort = s.essai && !s.leve ? 2 : 0; return hy; };
        const hy = main(w, b, Z, true); w2.voir(!!d.b2); if (d.b2) main(w2, d.b2 * U, Z, false);
        const sol = 0.08, zz = 0.85; ta.va(-a, sol, zz, 0, sol, zz); tb.va(0, sol, zz, b, sol, zz); tc.m.visible = !!d.b2; if (d.b2) tc.va(0, sol + 0.02, zz + 0.32, d.b2 * U, sol + 0.02, zz + 0.32);
        const h = K.h; E[0].ecrit(nb9(d.a * 100) + ' cm').position.set(-a / 2 - h * 0.75, sol - h * 0.1, zz + 0.3); E[1].ecrit(nb9(d.b || s.v) + ' m').position.set(d.b2 ? b * 0.8 : b / 2 + 0.2, sol + h * 0.05, zz + 0.3); E[2].ecrit((bl ? s.v : d.p) + ' kg').position.set(-a - (bl ? 0 : 0.1), 1.62 + Math.sin(ang) * a + h * 0.3, 0);
        E[3].ecrit(s.e === 3 ? (s.fini ? '10 cm' : '?') : nb9(d.f || s.v) + ' kg'); if (s.e === 3) E[3].position.set(-a - h * 1.7, 1, 0.3); else E[3].position.set(b - 0.1, hy + 1.45 + h * 0.4, 0.1);
        E[4].ecrit(d.b2 ? d.f2 + ' kg' : s.e === 3 ? '40 cm' : ''); if (d.b2) E[4].position.set(d.b2 * U, 2.05, -0.5); else E[4].position.set(b - 0.35, 1.55, 0.1);
      }
    };
  },

  abaque(J, A, K) {
    const M = J.M, g = J.prendre('grue'), H = 2.3, ch = J.pose('palette', 0, 0, 8.5, 0, 2.1), E = K.etqs(4), tr = K.trait(0xff7a3a, 0.09), cx = K.x0; g.placer(-11, 8.5); g.angle = 0; g.mettreLests(5); let vue = -1;
    return {
      cadre: D => D ? {x: -2.6, y: 5.6, z: 8.5, l: 24.5, h: 14, az: -6, el: 9} : {x: -1.4, y: 6.2, z: 8.5, l: 33, h: 14, az: -6, el: 9},
      maj(dt, s) {
        const d = s.d, r = s.e === 1 ? s.v : s.e === 3 ? mel(d.r, d.r2, s.fini || s.essai ? lisse(0, 0.8, s.k) : 0) : d.r, p = s.e === 1 ? d.p : s.e === 3 ? 3 : s.v; if (vue !== s.e) { vue = s.e; g.r = r; g.neuf = true; g.y = H + 0.1; g.prendre(ch, H, 0.9, 1.5); }
        const act = s.essai || s.fini, monte = act && s.leve; g.r = s.e === 3 ? r : mel(g.r, r, amorti(6, dt)); g.balance = 0.25; g.y = H + 0.12 + (monte ? 3 * lisse(0, 0.8, s.k) : s.e === 3 ? 3 : 0); g.penche = s.essai && !s.leve ? -0.085 * Math.sin(Math.min(1, s.k / 0.9) * Math.PI) : mel(g.penche, 0, amorti(4, dt)); if (s.essai && !s.leve && s.k > 0.45 && !s.toc) { s.toc = 1; J.sons.choc(); M.cam.secousse = 0.9; M.poussiere(g.x + 2, 0.2, 8.5, 12); }
        const X = g.x + r, h = K.h; tr.va(g.x - cx, 0.15, 2.2, X - cx, 0.15, 2.2); E[0].ecrit(nb9(Math.round(r)) + ' m').position.set((g.x + X) / 2 - cx, 0.1 + h * 0.2, 2.4); E[1].ecrit(nb9(p) + ' t').position.set(X - cx, g.y - H + 1.35, 1.8); E[2].ecrit('limite : 48').position.set(g.x - cx + h * 1.6, 9.2, 1); E[3].ecrit(d.crochet ? 'crochet : 0,5 t' : '').position.set(X - cx - (J.debout ? h * 1.6 : 0), g.y + 1.4 + h * 0.5, 0.5);
      }
    };
  },

  pignons(J, A, K) {
    const G = K.G, T = A.T, pan = A.b(7, 5.7, 0.2, 0x9a6b3c); pan.position.set(0, 2.85, -0.5); G.add(pan); const COUL = [0xffc21a, 0x3fa7ff, 0xf2762a], E = K.etqs(6), w = J.prendre('ouvrier').placer(K.x0 + 4.4, Z + 0.4, Math.PI * 0.8, 'repos'); let vue = -1, R = [], Q = null;
    const Y = 2.95; function monte(s) { if (Q) G.remove(Q); Q = new T.Group(); G.add(Q); const {n, u} = s.d; let x = -n.reduce((a, b) => a + b, 0) * u; R = n.map((k, i) => { const r = k * u, o = A.roue(k, u, COUL[i]); x += r; o.position.set(x, Y, 0); const q = {o, n: k, r, x}; x += r; Q.add(o); return q; }); if (s.d.cuve) { const c = A.cyl(R[1].r * 0.8, 0.12, 0xe8e4da); c.position.z = 0.16; R[1].o.add(c); for (let i = 0; i < 4; i++) { const b = A.b(R[1].r * 0.72, 0.12, 0.05, [0xf2762a, 0x3d9e52][i % 2]); b.position.set(Math.cos(i * TAU / 4) * R[1].r * 0.42, Math.sin(i * TAU / 4) * R[1].r * 0.42, 0.24); b.rotation.z = i * TAU / 4; R[1].o.add(b); } } }
    return {
      duree: 3.6, cadre: D => D ? {x: K.x0, y: 2.75, z: Z, l: 7.2, h: 6, az: 0, el: 3} : {x: K.x0, y: 2.8, z: Z, l: 11, h: 5.9, az: 0, el: 3},
      maj(dt, s) {
        if (vue !== s.e) { vue = s.e; monte(s); } const d = s.d, tours = d.cuve ? s.v : d.tours, k = s.essai || s.fini ? s.k : 0, t0 = -TAU * tours * k; let a = t0; w.pose = s.fini ? 'joie' : 'repos';
        R.forEach((q, i) => { if (i) { const p = R[i - 1]; a = Math.PI + Math.PI / q.n - a * p.n / q.n; } q.o.rotation.z = a; });
        const h = K.h; R.forEach((q, i) => { E[i].ecrit(q.n + ' dents').position.set(q.x, Y + q.r + h * 0.55 > 5.75 ? Y : Y + q.r + h * 0.5, 0.5); });  for (let i = R.length; i < 3; i++) E[i].ecrit('');
        if (d.sens) { E[3].ecrit('@h').position.set(R[0].x, Y, 0.6); E[4].ecrit(s.fini ? '@a' : '').position.set(R[1].x, Y, 0.6); E[5].ecrit(s.fini ? '@h' : '?').position.set(R[2].x, Y, 0.6); }
        else { E[3].ecrit(avecU(d.cuve ? s.v : d.tours, 'tours')).position.set(R[0].x + (R[0].r < 0.5 ? h * 0.35 : 0), Y - R[0].r - h * 0.6, 0.6); const f = R[R.length - 1]; E[4].ecrit(''); E[5].ecrit(d.cuve ? '3 tours' : avecU(s.v, 'tours')).position.set(f.x, d.cuve ? Y - 1 : Y - f.r - h * 0.5 < 0.2 ? Y - f.r * 0.6 : Y - f.r - h * 0.5, 0.6); }
      }
    };
  },

  treuil(J, A, K) {
    const M = J.M, G = K.G, T = A.T, X = 2.15, H = 1.5, PX = -1.3, YH = 4.7, C = 1.7, por = M.copie('portique'); por.position.x = PX; G.add(por); const pou = M.copie('poulie'); pou.position.set(PX + 0.24, YH, 0); G.add(pou);
    for (const z of [-0.42, 0.42]) { const p = A.b(0.22, H + 0.12, 0.16, 0xb98d5a); p.position.set(X, (H + 0.12) / 2, z); G.add(p); } const pied = A.b(1.3, 0.14, 1.2, 0x8f6a3e); pied.position.set(X, 0.07, 0); G.add(pied);
    const tam = new T.Group(); tam.position.set(X, H, 0); G.add(tam); tam.add(A.cyl(0.1 * C, 0.7, 0xe0b070)); for (const z of [-0.32, 0.32]) { const j = A.cyl(0.28, 0.05, 0xc0392b); j.position.z = z; tam.add(j); } const bras = A.b(1, 0.1, 0.08, 0x4a4f57); bras.position.z = 0.56; tam.add(bras); const poi = A.cyl(0.07, 0.34, 0xff3b30); poi.position.z = 0.74; tam.add(poi);
    const cer = A.mesh(new T.RingGeometry(0.97, 1, 64), new T.MeshBasicMaterial({color: 0x3fa7ff, side: T.DoubleSide, toneMapped: false})), cer2 = A.mesh(new T.RingGeometry(0.95, 1, 64), new T.MeshBasicMaterial({color: 0xffffff, side: T.DoubleSide, toneMapped: false})); cer.position.set(X, H, 0.95); cer2.position.set(X, H, 0.95); cer2.scale.setScalar(0.4 * C); G.add(cer, cer2);
    const ton = M.copie('tonneau'), cai = A.b(0.95, 0.85, 0.85, 0xc89a5c); G.add(ton, cai); const c1 = K.trait(0xe9d2a0, 0.035), c2 = K.trait(0xe9d2a0, 0.035), ligne = K.trait(0xff3b30, 0.04), E = K.etqs(5), w = J.prendre('ouvrier'); let th = 0.6;
    return {
      duree: 2.8, cadre: D => D ? {x: K.x0 + 0.85, y: 2.4, z: Z, l: 7.3, h: 5.4, az: 4, el: 6} : {x: K.x0 + 0.6, y: 2.5, z: Z, l: 10.5, h: 5.4, az: 4, el: 6},
      maj(dt, s) {
        const d = s.d, m = (d.m || s.v) / 100 * C, act = s.essai || s.fini, tours = s.e === 1 ? s.v : d.tours, ok = s.leve || s.e === 1, tr = act && ok ? tours * s.k : act ? 0.02 * Math.sin(M.temps * 30) : 0; th = 0.6 - TAU * tr; tam.rotation.z = th; bras.scale.x = m; bras.position.x = m / 2; poi.position.x = m;
        cer.visible = cer2.visible = !!d.cercle; cer.scale.setScalar(m); const y = Math.max(0, Math.min(3.9, tr * 0.6)), o = d.caisse ? cai : ton, ho = d.caisse ? 0.85 : 0.95; ton.visible = !d.caisse; cai.visible = !!d.caisse; if (d.caisse) o.position.set(PX, y + 0.43, 0); else { o.position.set(PX, y + 0.46, 0); }
        c1.va(PX, y + ho, 0, PX, YH, 0); c2.va(PX + 0.24, YH + 0.24, 0, X - 0.1, H + 0.16, 0); if (pou.rotation) pou.rotation.z = -tr * 2; const hx = X + Math.cos(th) * m, hy = H + Math.sin(th) * m;
        w.placer(K.x0 + X + 1.35 + Math.max(0, m - 0.7) * 0.6, Z + 0.7, Math.PI, 'repos'); w.pose = 'corde'; const l = borne((hy - 0.9) * 0.9 + 0.9, 0.5, 2.6); w.a = [0.12 + (hx - X) * -0.1, l, l + 0.1, 0.25, -0.2, 0]; w.effort = act && !ok ? 2 : 0; w.y = K.y0;
        ligne.m.visible = !!d.h; if (d.h) ligne.va(PX - 0.9, 3 + 0, 0.5, PX + 0.9, 3, 0.5); const h = K.h; E[0].ecrit(d.p + ' kg').position.set(PX, y + ho / 2 + 0.05, 0.7); E[1].ecrit(d.cercle ? '' : nb9(d.m || s.v) + ' cm').position.set(X + Math.cos(th) * m * 0.5 + (Math.abs(Math.cos(th)) < 0.5 ? h : 0), H + Math.sin(th) * m * 0.5 + h * 0.65, 1.1);
        E[2].ecrit(d.cercle ? '' : 'rayon 10 cm').position.set(X - h * 0.6, 0.5, 1); E[3].ecrit(d.h ? '3 m' : '').position.set(PX - 0.9 + h * 0.2, 3 + h * 0.6, 0.6); E[4].ecrit(s.e === 0 ? nb9(s.v) + ' kg' : s.e === 2 ? '20 kg' : s.e === 1 ? avecU(s.v, 'tours') : '').position.set(X + 0.95, 3.1, 0.7);
      }
    };
  },

  palans(J, A, K) {
    const M = J.M, G = K.G, YH = 4.75, por = M.copie('portique'); por.scale.x = 1.18; G.add(por); const haut = K.n(5, () => M.copie('poulie')), bas = K.n(4, () => M.copie('poulie')), pas = 0.28; [...haut, ...bas].forEach(p => { p.scale.setScalar(pas / 2 / 0.235); G.add(p); });
    const bh = A.b(1, 0.12, 0.3, 0x4a4f57), bb = A.b(1, 0.12, 0.3, 0x4a4f57); G.add(bh, bb); const pal = M.copie('palette'); G.add(pal); const br = K.n(8, () => K.trait(0xe9d2a0, 0.028)), li = K.trait(0xe9d2a0, 0.028), re = K.trait(0xe9d2a0, 0.028), att = K.trait(0x4a4f57, 0.05), but = K.trait(0xff3b30, 0.04), w = J.prendre('ouvrier'), E = K.etqs(4);
    return {
      duree: 3, cadre: D => D ? {x: K.x0 + 0.75, y: 2.6, z: Z, l: 6.2, h: 5.9, az: -8, el: 7} : {x: K.x0 + 0.9, y: 2.6, z: Z, l: 10, h: 5.8, az: -8, el: 7},
      maj(dt, s) {
        const d = s.d, n = d.n || s.v, act = s.essai || s.fini, H = s.e === 2 ? Math.min(3.15, s.v / n) : 2.4, y = act && s.leve ? H * lisse(0, 1, s.k) : 0, tire = y * n, yb = y + 1.42, xd = (n - 1) * pas / 2, x = i => xd - i * pas; pal.position.set(0, y + 0.02, 0); att.va(0, y + 0.85, 0, 0, yb, 0);
        bb.position.set(0, yb, 0); bb.scale.x = Math.max(0.35, n * pas); bh.position.set(pas / 2, YH + 0.28, 0); bh.scale.x = (n + 1) * pas; br.forEach((c, i) => { c.m.visible = i < n; if (i < n) c.va(x(i), yb + (n > 1 ? 0.16 : 0), 0.02, x(i), YH, 0.02); });
        haut.forEach((p, i) => { p.visible = i * 2 < n; p.position.set(x(i * 2) + pas / 2, YH, 0); if (p.rotation) p.rotation.z = -tire * 4; }); bas.forEach((p, i) => { p.visible = i * 2 + 1 < n; p.position.set(x(i * 2) - pas / 2, yb + 0.17, 0); if (p.rotation) p.rotation.z = tire * 4; });
        const eff = act && !s.leve, dec = eff ? 0.12 + 0.04 * Math.sin(M.temps * 9) : 0, wx = 2.6, my = 1.55 + dec - (act && s.leve && !s.fini ? 0.16 * Math.abs(Math.sin(M.temps * 5)) : 0); w.placer(K.x0 + wx, Z, Math.PI, 'corde'); w.y = K.y0 + dec; w.a = act ? [0.2, 2 + 0.25 * Math.sin(M.temps * 5), 2 - 0.25 * Math.sin(M.temps * 5), 0.35, -0.25, 0] : [0, 1.7, 1.6, 0, 0, 0]; li.va(xd + pas, YH, 0.02, wx - 0.42, my, 0); re.va(wx - 0.42, my, 0, wx - 0.3, 0.04, 0.1);
        but.m.visible = !!d.h; if (d.h) but.va(-1.9, 3.02, 0.6, -0.75, 3.02, 0.6); const h = K.h; E[0].ecrit(d.p + ' kg').position.set(0, y + 0.45, 0.75); E[1].ecrit(d.bas ? '+ ' + d.bas + ' kg' : n + (n > 1 ? ' brins' : ' brin')).position.set(-xd - 0.2 - h * (d.bas ? 1.1 : 1.3), d.bas ? yb + 0.1 : 3.9, 0.4); E[2].ecrit(s.e === 2 ? nb9(s.v) + ' m de corde' : (s.e === 1 ? 25 : s.v) + ' kg').position.set(wx - (s.e === 2 ? 0.55 : 0.1), s.e === 2 ? 0.35 : 2.35, 0.6); E[3].ecrit(d.h ? '3 m' : '').position.set(-1.7, 3.02 - h * 0.6, 0.6);
      }
    };
  },

  pentes(J, A, K) {
    const M = J.M, T = A.T, G = K.G, XF = 5.6, quai = A.b(2.4, 1, 2.6, 0xb9b4a9, 'beton'), pl = A.b(1, 0.08, 1.7, 0xd9a052), bord = [-1, 1].map(() => { const b = A.b(1, 0.12, 0.08, 0xf2762a); return b; }); G.add(quai, pl, ...bord); const fau = new T.Group(); G.add(fau);
    for (const z of [-0.3, 0.3]) { const r = A.mesh(new T.TorusGeometry(0.29, 0.032, 10, 32), A.mat(0x2a2e33)); r.position.set(-0.08, 0.31, z); fau.add(r); const e = A.cyl(0.27, 0.012, 0xd8dee4); e.position.copy(r.position); fau.add(e); const p = A.cyl(0.08, 0.05, 0x2a2e33); p.position.set(0.38, 0.08, z * 0.8); fau.add(p); const a = A.b(0.36, 0.05, 0.05, 0x4a4f57); a.position.set(-0.02, 0.72, z * 0.92); fau.add(a); }
    const as = A.b(0.46, 0.07, 0.5, 0x2673c9), ds = A.b(0.07, 0.55, 0.5, 0x2673c9), po = A.b(0.26, 0.05, 0.07, 0x4a4f57), pd = A.b(0.2, 0.04, 0.42, 0x4a4f57); as.position.set(0, 0.5, 0); ds.position.set(-0.24, 0.78, 0); po.position.set(-0.36, 1, 0); pd.position.set(0.5, 0.17, 0); fau.add(as, ds, po, pd);
    const pas = J.prendre('enfant1'), w = J.prendre('ouvriere'), tl = K.trait(0x3fa7ff, 0.04), th = K.trait(0xff7a3a, 0.05), E = K.etqs(4);
    return {
      duree: 3.2, cadre: (D, s) => { const l = s.d.l || 6.5, c = XF - l / 2 - 0.5; return D ? {x: K.x0 + c + 0.7, y: 0.7, z: Z, l: Math.max(9.4, l + 4), h: 4.6, az: -24, el: 17} : {x: K.x0 + c, y: 0.8, z: Z, l: l + 5.6, h: 4.2, az: -18, el: 15}; },
      maj(dt, s) {
        const d = s.d, L = d.l || s.v, hc = d.h || s.v, H = hc / 100, an = Math.atan2(H, L), act = s.essai || s.fini, xb = XF - L; quai.scale.y = H; quai.position.set(XF + 1.2, H / 2, 0); const lon = Math.hypot(L, H); for (const [o, z] of [[pl, 0], [bord[0], -0.84], [bord[1], 0.84]]) { o.scale.x = lon; o.rotation.z = an; o.position.set(XF - L / 2, H / 2 + (z ? 0.05 : -0.02), z); }
        let q = act ? s.leve ? lisse(0, 1, s.k) : 0.28 * Math.sin(Math.min(1, s.k) * Math.PI) : 0; const x = xb - 0.7 + q * (L + 1.9), y = x < xb ? 0 : x > XF ? H : (x - xb) * Math.tan(an), pen = x > xb - 0.1 && x < XF ? an : 0; fau.position.set(x, y + 0.02, 0); fau.rotation.z = pen;
        pas.placer(K.x0 + x - 0.08, Z, 0, 'conduit'); pas.y = K.y0 + y + 0.27; pas.a = [0, 0.9, 0.9, 1.45, 1.45, 0]; w.placer(K.x0 + x - 1.02, Z, 0, 'pousse'); w.y = K.y0 + (x - 1 < xb ? 0 : (x - 1 - xb) * Math.tan(an)); w.a = [act ? -0.3 : -0.12, 1.2, 1.2, act ? 0.4 * Math.sin(x * 5) : 0, act ? -0.4 * Math.sin(x * 5) : 0, 0]; w.effort = act && !s.leve ? 2 : 0;
        const h = K.h; tl.va(xb, 0.05, 1.35, XF, 0.05, 1.35); th.va(XF - 0.02, 0, 1.35, XF - 0.02, H, 1.35); E[0].ecrit(nb9(L) + ' m').position.set(XF - L / 2, 0.05 - h * 0.1, 1.75); E[1].ecrit(nb9(hc) + ' cm').position.set(XF + h * (J.debout ? 0.2 : 1.1), H + h * (J.debout ? 0.8 : 0.35), 1.35); E[2].ecrit(s.e === 2 ? nb9(s.v) + ' % ?' : s.e === 3 ? nb9(s.v) + ' kg' : '5 %').position.set(s.e === 3 ? x - (J.debout ? -0.35 : 1.1) : XF - L / 2, s.e === 3 ? y + 2.05 + h * (J.debout ? 1.1 : 0.2) : 1.9 + H / 2, 0); if (s.e === 2 && s.fini) E[2].ecrit('8 %'); E[3].ecrit(s.e === 3 ? '90 kg' : '').position.set(x + 0.35, y + 1.6 + h * 0.2, 0.2);
      }
    };
  },

  verin(J, A, K) {
    const M = J.M, T = A.T, G = K.G, U = 0.33, R = s => Math.sqrt(s / Math.PI) * U, HC = 2, XP = 2.1, XG = -1.05, verre = {transparent: true, opacity: 0.28, roughness: 0.1, depthWrite: false}, B = new T.Group(); G.add(B);
    const socle = A.b(6, 0.3, 2.6, 0x7f8a94, 'beton'); socle.position.y = 0.15; B.add(socle); const tuy = A.b(1, 0.3, 0.3, 0xe79a1c); B.add(tuy); const mk = (o) => ({v: A.cyl(1, HC, 0xbfe3ff, 'y', verre), h: A.cyl(1, 1, 0xe79a1c, 'y', {roughness: 0.25}), p: A.cyl(1, 0.16, 0x4a4f57, 'y', {metalness: 0.4}), t: A.cyl(1, 0.9, 0xc6ccd2, 'y', {metalness: 0.5})}); const a = mk(), b = mk(); for (const q of [a, b]) { q.v.castShadow = false; q.v.renderOrder = 3; B.add(q.h, q.p, q.t, q.v); } const plat = A.b(1, 0.1, 1.5, 0xf2762a); B.add(plat);
    const roc = K.n(3, () => M.copie('rocher')); roc.forEach(o => B.add(o)); const fl = A.mesh(new T.ConeGeometry(0.2, 0.4, 24), A.mat(0xff3b30)); fl.rotation.x = Math.PI; B.add(fl); const E = K.etqs(5); let pel = null, tp = 0;
    return {
      duree: 2.8, cadre: (D, s) => s.d.engin ? (D ? {x: K.x0 + 0.1, y: 2, z: Z, l: 10.6, h: 6.4, az: 10, el: 9} : {x: K.x0 + 1, y: 2.2, z: Z, l: 14, h: 6, az: 10, el: 9}) : D ? {x: K.x0 + 0.05, y: 2.1, z: Z, l: 6.4, h: 5, az: -4, el: 10} : {x: K.x0 + 0.05, y: 1.9, z: Z, l: 10.5, h: 5.1, az: -4, el: 10},
      maj(dt, s) {
        const d = s.d; B.visible = !d.engin; if (d.engin) { E.forEach(e => e.ecrit('')); if (!pel) { pel = J.prendre('pelleteuse'); pel.placer(K.x0 - 2, Z, 0); pel.charge = 0; pel.tour = 0; } const k = s.fini || s.essai ? lisse(0, 0.8, s.k) : 0; pel.charge = k; pel.bras(5.2, mel(0.9, 3.9, k), mel(0.1, -0.7, k)); return; }
        const S = d.S || s.v, rs = R(d.s), rS = R(S), p = d.p || s.v, act = s.essai || s.fini, f = act && s.leve ? lisse(0, 1, s.k) : 0, dx = 1.25 * f, dX = dx * d.s / S, y0 = 0.3, hs = 1.65 - dx + (act && !s.leve ? 0.02 * Math.sin(M.temps * 30) : 0), hS = 0.75 + dX;
        for (const [q, x, r, h] of [[a, XP, rs, hs], [b, XG, rS, hS]]) { q.v.scale.set(r + 0.05, 1, r + 0.05); q.v.position.set(x, y0 + HC / 2, 0); q.h.scale.set(r, h, r); q.h.position.set(x, y0 + h / 2, 0); q.p.scale.set(r, 1, r); q.p.position.set(x, y0 + h + 0.08, 0); const tr = Math.min(0.16, r * 0.4); q.t.scale.set(tr, 1, tr); q.t.position.set(x, y0 + h + 0.6, 0); }
        tuy.scale.x = XP - XG; tuy.position.set((XP + XG) / 2, y0 + 0.17, 0); const yp = y0 + hS + 1.08; plat.scale.x = Math.max(1.5, rS * 1.7); plat.position.set(XG, yp, 0); const n = p >= 400 ? 3 : p >= 180 ? 2 : 1; roc.forEach((o, i) => { o.visible = i < n; o.scale.setScalar(n === 3 ? 0.62 : 0.72); o.position.set(XG + (n === 1 ? 0 : n === 2 ? (i - 0.5) * 0.7 : [-0.45, 0.45, 0][i]), yp + 0.05 + (i === 2 ? 0.52 : 0), 0); }); fl.position.set(XP, y0 + hs + 1.3, 0);
        const h = K.h; E[0].ecrit(d.s + ' cm²').position.set(XP + h * 0.3, 0.15, 1.35); E[1].ecrit(S + ' cm²').position.set(XG, 0.15, 1.35); E[2].ecrit(d.f + ' kg').position.set(XP, y0 + hs + 1.65 + h * 0.4, 0); E[3].ecrit(p + ' kg').position.set(XG, yp + (n === 3 ? 1.1 : 0.72) + h * 0.45, 0.5); E[4].ecrit(d.x ? (s.fini ? '+ 3 cm' : '+ ' + s.v + ' cm ?') : '').position.set(XG, y0 + hS + 0.1, rS + 0.4);
      }
    };
  },

  briques(J, A, K) {
    const M = J.M, G = K.G, U = 0.1, L = 24 * U, H = 0.62, YT = 1.7, table = A.b(3.4, YT, 2, 0xb9b4a9, 'beton'); table.position.set(-1.7, YT / 2, 0); G.add(table); const P = new A.T.Group(); P.position.set(0, YT, 0); G.add(P); const B = K.n(4, i => { const b = A.b(L, H - 0.02, 1.1, [0xc4552f, 0xd9744a, 0xb0472a, 0xcf6338][i], 'brique'); P.add(b); return b; }), E = K.etqs(6), tr = K.n(5, i => K.trait(i === 4 ? 0x3fa7ff : 0xffd428, 0.03)), w = J.prendre('ouvriere').placer(K.x0 - 4.1, Z - 0.2, 0, 'repos'), DEC = [12, 6, 4, 3];
    return {
      duree: 1.9, cadre: D => D ? {x: K.x0 + 0.65, y: 2.35, z: Z, l: 6.9, h: 5, az: -10, el: 8} : {x: K.x0 - 0.2, y: 2.4, z: Z, l: 10, h: 4.9, az: -10, el: 8},
      maj(dt, s) {
        const n = s.d.n, tot = n === 4, dec = DEC.slice(0, n); if (!tot) dec[n - 1] = s.v; const tombe = s.essai && !tot && s.sens > 0, f = tombe ? Math.max(0, s.k - 0.15) / 0.85 : 0; P.rotation.z = -Math.min(1.5, f * f * 2.2); P.position.set(f * f * 0.9, YT - Math.max(0, f - 0.5) * 3.2, 0); if (tombe && f > 0.7 && !s.toc) { s.toc = 1; J.sons.choc(); M.poussiere(K.x0 + 1.6, 0.2, Z, 10); }
        let x = 0; const h = K.h, bout = []; for (let i = n - 1; i >= 0; i--) { x += dec[i] * U; bout[i] = x; } B.forEach((b, i) => { b.visible = i < n; if (i < n) b.position.set(bout[i] - L / 2, H * (n - 1 - i) + H / 2, 0); });
        for (let i = 0; i < 4; i++) { const v = i < n && !tombe; tr[i].m.visible = v; if (!v) { E[i].ecrit(''); continue; } const a = i === n - 1 ? 0 : bout[i + 1], yy = YT + H * (n - 1 - i) - 0.0; tr[i].va(a, yy, 0.62, bout[i], yy, 0.62); E[i].ecrit(tot && i === 3 ? '12 ÷ 4' : nb9(dec[i]) + ' cm').position.set(bout[i] + h * 1.15, yy + 0.12, 0.7); }
        E[4].ecrit(n === 1 ? '24 cm' : '').position.set(bout[0] - L / 2, YT + H + h * 0.6, 0.5); const g = tot; tr[4].m.visible = g; if (g) tr[4].va(0, YT + H * 4 + 0.15, 0.6, bout[0], YT + H * 4 + 0.15, 0.6); E[5].ecrit(g ? nb9(s.v) + ' cm' + (s.fini ? '' : ' ?') : '').position.set(bout[0] / 2, YT + H * 4 + 0.15 + h * 0.65, 0.6); w.pose = s.fini ? 'joie' : 'repos';
      }
    };
  },

  machine(J, A, K) {
    const M = J.M, T = A.T, G = K.G, PX = -1.45, YH = 4.7, X = 1.75, Y = 1.35, u = 0.032, por = M.copie('portique'); por.position.x = PX; G.add(por); const pz = 0.24, ph = M.copie('poulie'), pb = M.copie('poulie'), cha = M.copie('chape'); G.add(ph, pb, cha); const mur = A.b(3, 2.7, 0.18, 0x9a6b3c); mur.position.set(X + 0.35, 1.35, -0.32); G.add(mur);
    const gr = A.roue(30, u, 0x3fa7ff), pe = A.roue(10, u, 0xffc21a); gr.position.set(X, Y, 0); pe.position.set(X + 40 * u, Y, 0); G.add(gr, pe); const tam = A.cyl(0.3, 0.5, 0xe0b070); tam.position.z = 0.42; gr.add(tam); const jo = A.cyl(0.38, 0.05, 0xc0392b); jo.position.z = 0.68; gr.add(jo); const pt = A.cyl(0.05, 0.04, 0xffffff); pt.position.set(0.26, 0, 0.72); gr.add(pt); const mot = A.b(0.7, 0.62, 0.5, 0xf2762a); mot.position.set(X + 40 * u, Y, -0.6); G.add(mot);
    const c = K.n(3, () => K.trait(0xe9d2a0, 0.032)), pal = M.copie('palette'); G.add(pal); const E = K.etqs(6), w = J.prendre('ouvriere');
    return {
      duree: 3.6, cadre: D => D ? {x: K.x0 + 0.6, y: 2.5, z: Z, l: 7.7, h: 5.7, az: 0, el: 6} : {x: K.x0 + 0.5, y: 2.5, z: Z, l: 10, h: 5.6, az: 0, el: 6},
      maj(dt, s) {
        const q = s.d.quoi, act = s.essai || s.fini, k = act && (s.leve || q !== 'force') ? s.k : 0, tr = 8 * k, y = 2.4 * k; pe.rotation.z = -TAU * 24 * k; gr.rotation.z = Math.PI + Math.PI / 30 + TAU * 8 * k; pal.position.set(PX, y, 0); const yb = y + 1.42; pb.position.set(PX, yb, 0); cha.position.set(PX, yb - 0.55, 0); ph.position.set(PX + 2 * pz, YH, 0); if (ph.rotation) { ph.rotation.z = -tr * 2; pb.rotation.z = tr; }
        c[0].va(PX - pz, yb, 0, PX - pz, YH + 0.35, 0); c[1].va(PX + pz, yb, 0, PX + pz, YH, 0); c[2].va(PX + 2 * pz, YH + pz, 0.05, X - 0.25, Y + 0.2, 0.42); w.placer(K.x0 + 3.75, Z + 0.3, Math.PI * 0.8, s.fini ? 'joie' : 'repos'); const h = K.h;
        E[0].ecrit('10 dents').position.set(X + 40 * u + h * 0.35, Y - 0.32 - h * 0.6, 0.6); E[1].ecrit('30 dents').position.set(X - 0.3, Y - 0.96 - h * 0.0, 0.8); E[2].ecrit('24 tours').position.set(X + 40 * u + h * 0.1, Y + 0.62 + h * 0.3, 0.6); E[3].ecrit(q === 'roue' ? avecU(s.v, 'tours') : '8 tours').position.set(X - 0.1, Y + 1.12 + h * 0.2 + (h > 0.35 ? h * 0.75 : 0), 0.8);
        E[4].ecrit(q === 'roue' ? '' : q === 'force' ? s.v + ' kg' : q === 'corde' ? nb9(s.v) + ' m' : '4,8 m').position.set(0.75, 3.65, 0.5); E[5].ecrit(q === 'montee' ? '+ ' + nb9(s.v) + ' m' : q === 'force' ? '100 kg' : '').position.set(PX, y + 0.45, 0.75);
      }
    };
  }
};

/* ================================================================ LE DÉROULEMENT, commun aux neuf missions */
/* le nombre réglé suffit-il à lever la charge ? (« trop petit » peut vouloir dire « ça marche, mais… ») */
const PLUTOT = {leviers: [1, 1, -1], abaque: [-1, -1, -1], pignons: [0, 1, 1, 1], treuil: [1, 1, 1], palans: [1, 1, 0, 1], pentes: [1, -1, 1, 1], verin: [-1, 1, 1], briques: [0, 0, 0, 1], machine: [0, 0, 0, 1]};      // 1 : plus grand marche aussi ; -1 : plus petit marche aussi ; 0 : on montre l'essai tel quel
const marche = (id, e, sens) => { const p = PLUTOT[id][e]; return !sens || p === 0 || p === undefined || p === sens; };

export function missions9({bloc, codes}) {
  const R = {};
  for (const m of M9) R[m.id] = J => {
    const M = J.M, T = M.T, A = atelier(M, bloc, codes), y0 = M.sol.hauteur(0, Z), G = J.ajoute(new T.Group()), E = m.etapes, V = (x, y, z) => new T.Vector3(x, y, z); G.position.set(0, y0, Z); let cadreL = 10;
    const K = {
      G, y0, x0: 0, h: 0.4, n: (n, f) => Array.from({length: n}, (_, i) => f(i)),
      etqs: n => K.n(n, () => { const e = etiquette(T); G.add(e); K.toutes.push(e); return e; }), toutes: [],
      trait: (c, r = 0.03) => { const t = M.corde(r, c); J.ajoute(t.m); return {m: t.m, va: (x1, y1, z1, x2, y2, z2) => t.entre(V(x1, y1 + y0, z1 + Z), V(x2, y2 + y0, z2 + Z))}; }
    };
    const S = SCENES[m.id](J, A, K), s = {e: 0, d: E[0].d, v: 0, k: 0, essai: false, fini: false, ok: false, leve: false, sens: 0}; let ferme = false, nErr = 0, tPrete = 0;
    const cadre = () => { const c = S.cadre(J.debout, s); cadreL = c.l; M.cadrer(c); };
    const jauge = () => { const r = E[s.e].regle; J.jauge(r ? {titre: r.titre, v: s.v - r.min + (r.max - r.min) * 0.04, max: (r.max - r.min) * 1.04, texte: avecU(s.v, r.u)} : null); };
    function boutons() {
      const q = E[s.e], r = q.regle; if (!r) { J.commandes(null); J.choix(q.choix.map(c => ({id: c.id, t: c.t})), repond); return; }
      J.commandes({action: {t: 'Essayer', f: () => { if (!s.essai && !s.fini) essaie(Math.sign(Math.round((s.v - q.bon) * 100)), s.v < q.bon ? q.peu : q.trop); }}}); const pas = nb9(r.pas);
      J.choix([{id: 'moins', t: '− ' + pas, nom: 'Enlever ' + avecU(r.pas, r.u)}, {id: 'plus', t: '+ ' + pas, nom: 'Ajouter ' + avecU(r.pas, r.u)}], id => { if (s.essai || s.fini) return; const v = Math.round((s.v + (id === 'plus' ? r.pas : -r.pas)) * 100) / 100; if (v < r.min || v > r.max) { J.aide('On ne peut pas aller plus loin de ce côté.'); return; } s.v = v; jauge(); });
    }
    function repond(id) { if (s.essai || s.fini) return; const c = E[s.e].choix.find(c => c.id === id); if (id === E[s.e].bon) essaie(0); else { nErr++; J.erreur(c.dit); } }
    function essaie(sens, mot) { s.essai = true; s.sens = sens; s.ok = !sens; s.leve = marche(m.id, s.e, sens); s.k = 0; s.toc = 0; s.mot = mot; J.commandes(null); J.choix(null); J.cacherAide(); if (s.leve) J.sons.roule(); else J.sons.grince(); }
    function etape(i) { s.e = i; s.d = E[i].d; s.v = E[i].regle ? E[i].regle.v0 : 0; s.k = 0; s.essai = s.fini = s.ok = s.leve = false; s.sens = 0; nErr = 0; J.nouvelle(); J.consigne(E[i].t, '', m.image); J.pips(i, E.length); boutons(); jauge(); cadre(); }
    etape(0);
    return {
      cadre, s, get voulu() { return E[s.e].bon; },
      tic(dt) {
        if (s.essai) {
          const but = s.ok ? 1 : m.id === 'pignons' || (m.id === 'machine' && s.e < 3) ? 0.34 : 1; s.k = Math.min(but, s.k + dt / (S.duree || 2.2));
          if (s.k >= but && !s.arret) { s.arret = 1; if (s.ok) { s.essai = false; s.arret = 0; s.fini = true; tPrete = 0; J.gagnee(); J.pips(s.e + 1, E.length); J.bien(E[s.e].bien, 60); J.commandes({action: {t: s.e + 1 < E.length ? 'Continuer' : 'Terminer', f: () => { if (!s.fini || ferme) return; if (s.e + 1 < E.length) { J.cacherAide(); etape(s.e + 1); } else { ferme = true; J.reussir(); } }}}); } else { J.erreur(s.mot); J.apres(0.9, () => { s.essai = false; s.arret = 0; s.k = 0; boutons(); jauge(); }); nErr++; } }
        }
        tPrete += dt; K.h = cadreL * (J.debout ? 0.066 : 0.041); S.maj(dt, s); for (const e of K.toutes) e.taille(K.h);
      },
      guide() { const q = E[s.e]; if (s.essai || ferme || (s.fini && tPrete < 0.3)) return null; if (s.fini) return {cmd: 'action', aide: q.bien}; if (!q.regle) return {choix: q.bon, aide: q.aide}; const r = Math.round((q.bon - s.v) * 100); return r ? {choix: r > 0 ? 'plus' : 'moins', aide: q.aide} : {cmd: 'action', aide: q.aide}; }
    };
  };
  return R;
}

/* les images des cartes que les autres séries n'ont pas */
export function vignettes9(M, bloc, codes) {
  const A = atelier(M, bloc, codes), T = A.T, g = L => { const o = new T.Group(); L.forEach(x => o.add(x)); return o; }, en = (o, x, y, z = 0, r = 0) => { o.position.set(x, y, z); o.rotation.z = r; return o; };
  const br = n => A.b(2.4, 0.6, 1.1, n % 2 ? 0xd9744a : 0xc4552f, 'brique'), corde = (h, x, y) => en(A.cyl(0.05, h, 0xe9d2a0, 'y'), x, y);
  return [
    ['pignons', g([en(A.roue(20, 0.05, 0x3fa7ff), 0.35, 1), en(A.roue(10, 0.05, 0xffc21a), -1.15, 1, 0, Math.PI / 10 )]), [0.35, 0.2, 1], 1.35],
    ['treuil', g([en(A.cyl(0.3, 0.9, 0xe0b070), 0, 1.2), en(A.cyl(0.45, 0.08, 0xc0392b), 0, 1.2, 0.45), en(A.cyl(0.45, 0.08, 0xc0392b), 0, 1.2, -0.45), en(A.b(1, 0.12, 0.1, 0x4a4f57), 0.45, 1.4, 0.7, 0.45), en(A.cyl(0.08, 0.4, 0xff3b30), 0.86, 1.6, 0.92), en(A.b(0.2, 1.3, 0.14, 0xb98d5a), 0, 0.6, -0.6), en(A.b(0.2, 1.1, 0.14, 0xb98d5a), 0, 0.5, 0.55)]), [0.55, 0.25, 1], 1.35],
    ['briques', g([en(A.b(2.2, 0.8, 1.5, 0xb9b4a9, 'beton'), -1.1, 0.4), ...[[0.3, 0], [0.7, 1], [1.3, 2], [2.5, 3]].map(([x, i]) => en(br(i), x - 1.2, 1.1 + i * 0.6))]), [0.3, 0.2, 1], 1.35],
    ['verin', g([en(A.b(3.2, 0.2, 1.8, 0x7f8a94, 'beton'), 0, 0.1), en(A.cyl(0.75, 1, 0xe79a1c, 'y'), -0.6, 0.7), en(A.cyl(0.8, 0.15, 0x4a4f57, 'y'), -0.6, 1.27), en(A.cyl(0.2, 0.6, 0xc6ccd2, 'y'), -0.6, 1.6), en(A.cyl(0.2, 1.4, 0xe79a1c, 'y'), 1, 0.9), en(A.cyl(0.24, 0.12, 0x4a4f57, 'y'), 1, 1.65), en(A.b(1.4, 0.24, 0.24, 0xe79a1c), 0.4, 0.4)]), [0.3, 0.3, 1], 1.4],
    ['machine', g([en(A.roue(24, 0.04, 0x3fa7ff), 0, 1), en(A.roue(10, 0.04, 0xffc21a), 1.36, 1, 0, Math.PI / 10), en(A.cyl(0.34, 0.5, 0xe0b070), 0, 1, 0.4), corde(1.6, -0.32, 1.75)]), [0.5, 0.15, 1], 1.4]
  ];
}
