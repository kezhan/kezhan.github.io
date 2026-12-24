/* Le grand chantier : les engins articulés et les ouvriers.
 * Chaque engin reçoit des ordres simples (un point à viser, un angle) et bouge comme le vrai : la flèche de la
 * pelleteuse se plie en deux segments, ses vérins s'allongent, le camion braque, la charge de la grue se balance. */
import { mel, borne, amorti, TAU } from './monde.js';

export function creerEngins(M) {
  const T = M.T, V = (x = 0, y = 0, z = 0) => new T.Vector3(x, y, z), _a = V(), _b = V(), _c = V(), _d = V(), q0 = new T.Quaternion();
  const matTerre = new T.MeshStandardMaterial({color: 0x9a6338, roughness: 1});
  /* un tas de terre arrondi et bosselé, d'emprise 1 x 1, haut de 1 */
  const geoTas = new T.SphereGeometry(0.5, 26, 14, 0, TAU, 0, Math.PI / 2); { const p = geoTas.attributes.position; for (let i = 0; i < p.count; i++) { const x = p.getX(i), y = p.getY(i), z = p.getZ(i), k = 1 + 0.07 * Math.sin(x * 23 + z * 9) + 0.06 * Math.sin(z * 27 - x * 13) * Math.cos(y * 21); p.setXYZ(i, x * k, y * 2 * k, z * k); } geoTas.computeVertexNormals(); }
  function tas(c) { const m = new T.Mesh(geoTas, c || matTerre); m.castShadow = m.receiveShadow = true; m.visible = false; return m; }

  /* ---- base commune : ce qui roule ---- */
  class Roulant {
    constructor(nom) { this.nom = nom; this.g = M.copie(nom); this.cap = 0; this.v = 0; this.x = 0; this.z = 0; this.roues = []; this.empattement = 2; this.fumee = 0; M.scene.add(this.g); M.suivis.add(this); this.g.rotation.order = 'YZX'; }
    p(n) { const r = M.piece(this.g, n); if (!r) throw new Error(this.nom + ' sans ' + n); return r; }
    placer(x, z, cap = 0) { this.x = x; this.z = z; this.cap = cap; this.v = 0; this.but = null; this.suit(1); this.anime && this.anime(0.001); return this; }
    voir(oui) { this.g.visible = oui; return this; }
    suit(k) {
      const c = Math.cos(this.cap), s = -Math.sin(this.cap), e = this.empattement, h1 = M.sol.hauteur(this.x + c * e, this.z + s * e), h2 = M.sol.hauteur(this.x - c * e, this.z - s * e), y = (h1 + h2) / 2, p = Math.atan2(h1 - h2, 2 * e);
      this.g.position.set(this.x, mel(this.g.position.y, y, k), this.z); this.g.rotation.y = this.cap; this.g.rotation.z = mel(this.g.rotation.z, p, k);
    }
    /* avance vers un point en braquant ; rend la distance qui reste */
    versPoint(x, z, vmax, dt, braque = 1.5, arret = 0.6) {
      const dx = x - this.x, dz = z - this.z, d = Math.hypot(dx, dz), vise = Math.atan2(-dz, dx); let da = Math.atan2(Math.sin(vise - this.cap), Math.cos(vise - this.cap));
      const face = Math.max(0.25, Math.cos(da)), v = d < arret ? 0 : Math.min(vmax, d * 1.6) * face; this.v = mel(this.v, v, amorti(4, dt)); if (d > arret) this.cap += borne(da, -1, 1) * Math.min(1, 0.35 + Math.abs(this.v) / vmax) * braque * dt; this.braquage = borne(da, -0.5, 0.5); this.rouler(dt); return d;
    }
    rouler(dt) { this.x += Math.cos(this.cap) * this.v * dt; this.z -= Math.sin(this.cap) * this.v * dt; if (Math.abs(this.v) > 0.8 && (this.fumee -= dt * Math.abs(this.v)) < 0) { this.fumee = 1.1; M.poussiere(this.x - Math.cos(this.cap) * 2.2, M.sol.hauteur(this.x, this.z) + 0.15, this.z + Math.sin(this.cap) * 2.2, 2, {taille: 0.8, force: 0.6, opacite: 0.32}); } }
    maj(dt) { if (!this.g.visible) return; this.suit(amorti(9, dt)); for (const [r, R] of this.roues) r.rotation.z -= this.v * dt / R; this.anime && this.anime(dt); }
  }

  /* un vérin tendu entre deux points attachés à deux pièces */
  function verin(nom, mere, A, a, B, b) {
    const src = M.gab[nom], corps = M.piece(src, nom + '_corps').clone(true), tige = M.piece(src, nom + '_tige').clone(true);
    for (const o of [corps, tige]) { o.traverse(x => { if (x.isMesh) { x.material = M.mat; x.castShadow = true; } }); mere.add(o); }
    const X = V(1, 0, 0); a = V(...a); b = V(...b);
    return () => { A.localToWorld(_a.copy(a)); B.localToWorld(_b.copy(b)); mere.worldToLocal(_a); mere.worldToLocal(_b); corps.position.copy(_a); tige.position.copy(_b); _c.subVectors(_b, _a).normalize(); corps.quaternion.setFromUnitVectors(X, _c); tige.quaternion.copy(corps.quaternion); };
  }

  /* ---- la pelleteuse ---- */
  class Pelleteuse extends Roulant {
    constructor() {
      super('pelleteuse'); this.empattement = 1.4; const p = n => this.p(n); this.tourelle = p('tourelle'); this.fleche = p('fleche'); this.balancier = p('balancier'); this.godet = p('godet');
      this.tour = 0; this.r = 4.2; this.y = 1.8; this.ang = -0.9; this.but = null; this.charge = 0; this.chargeVue = 0;
      this.terre = tas(); this.terre.position.set(-0.06, -0.72, 0); this.terre.scale.set(0.9, 0.5, 1.02); this.terre.rotation.z = 0.75; this.godet.add(this.terre);
      this.v1 = verin('verin1', this.tourelle, this.tourelle, [1.28, 0.22, 0.15], this.fleche, [1.5, -0.02, 0]); this.v2 = verin('verin2', this.fleche, this.fleche, [1.75, 0.8, 0], this.balancier, [-0.42, 0.2, 0]); this.v3 = verin('verin3', this.balancier, this.balancier, [0.35, 0.38, 0], this.godet, [0.08, 0.13, 0]);
    }
    /* r : distance du godet à l'axe de la tourelle ; y : hauteur de son axe ; ang : -0.9 il porte, 0.5 il creuse, 1.9 il vide */
    bras(r, y, ang) { this.r = r; this.y = y; this.ang = ang; }
    anime() {
      this.tourelle.rotation.y = this.tour;
      const px = 1.1, py = 0.98 + 0.55, L1 = 3.5, L2 = 2.1, base = this.g.position.y; let dx = Math.max(0.6, this.r - px), dy = this.y - base - py, d = Math.hypot(dx, dy); const m = borne(d, 1.65, L1 + L2 - 0.03); dx *= m / d; dy *= m / d; d = m;
      const a = Math.atan2(dy, dx), b = Math.acos(borne((L1 * L1 + d * d - L2 * L2) / (2 * L1 * d), -1, 1)), c = Math.acos(borne((L1 * L1 + L2 * L2 - d * d) / (2 * L1 * L2), -1, 1));
      const f = a + b, s = f - (Math.PI - c); this.fleche.rotation.z = f; this.balancier.rotation.z = s - f; this.godet.rotation.z = this.ang - s;
      this.chargeVue = mel(this.chargeVue, this.charge, 0.18); this.terre.visible = this.chargeVue > 0.04; this.terre.scale.set(0.95 * Math.sqrt(this.chargeVue) + 0.01, 0.75 * this.chargeVue + 0.01, 1.04);
      if (!this.g.visible) return; this.g.updateMatrixWorld(true); this.v1(); this.v2(); this.v3();
    }
    dents(out = V()) { this.godet.localToWorld(out.set(-0.55, -1.08, 0)); return out; }
    axeGodet(out = V()) { return this.godet.getWorldPosition(out); }
  }

  /* ---- les deux camions ---- */
  class Camion extends Roulant {
    constructor(nom) { super(nom); this.empattement = 2.2; this.braquage = 0; const E = [0, 1, 2].map(i => this.p('essieu' + i)); this.av = E[0]; this.roues = E.map(r => { const c = r.children[0], a = new T.Group(); r.add(a); a.add(c); return [a, 0.56]; }); }
    anime(dt) { this.av.rotation.y = mel(this.av.rotation.y, borne(this.braquage * 1.2, -0.55, 0.55), amorti(6, dt)); this.anime2(dt); }
  }
  class Benne extends Camion {
    constructor() {
      super('camion'); this.benne = this.p('benne'); this.hayon = this.p('hayon'); this.angle = 0; this.charge = 0; this.vue = 0; this.glisse = 0;
      this.terre = tas(); this.terre.position.set(2.1, 0.12, 0); this.benne.add(this.terre); this.v = 0; this.v4 = verin('verin4', this.g, this.g, [0.75, 0.95, 0], this.benne, [3.35, -0.02, 0]);
    }
    anime2(dt) {
      this.benne.rotation.z = this.angle; this.hayon.rotation.z = -Math.min(this.angle * 1.5, 1.15); this.vue = mel(this.vue, this.charge, amorti(5, dt)); this.terre.visible = this.vue > 0.02;
      this.terre.scale.set(4.5 * (0.6 + 0.4 * this.vue), 0.25 + 1.45 * this.vue, 2.25); this.terre.position.x = 2.1 - this.glisse * 2.2; if (this.g.visible) { this.g.updateMatrixWorld(true); this.v4(); }
    }
  }
  const matBeton = new T.MeshStandardMaterial({color: 0xa9a59c, roughness: 0.55});
  class Betonniere extends Camion {
    constructor() { super('betonniere'); this.toupie = this.p('toupie'); this.toupie.rotation.order = 'ZYX'; this.toupie.position.y = 1.86; this.toupie.rotation.z = -0.17; this.goulotte = this.p('goulotte'); this.tour = 0.9; this.lacet = 0; this.verse = 0; this.jet = new T.Mesh(new T.CylinderGeometry(0.13, 0.2, 1, 12), matBeton); this.jet.visible = false; M.scene.add(this.jet); this.coule = new T.Mesh(new T.CapsuleGeometry(0.17, 1.9, 4, 10), matBeton); this.coule.rotation.z = -Math.PI / 2 + 0.5; this.coule.position.set(-1.15, -0.78, 0); this.goulotte.add(this.coule); this.fond = 0.2; }
    bout(out = V()) { return this.goulotte.localToWorld(out.set(-2.32, -1.5, 0)); }
    voir(o) { super.voir(o); if (!o) this.jet.visible = false; return this; }
    anime2(dt) {
      this.toupie.rotation.x += dt * this.tour * (this.verse ? 2.2 : 1); this.goulotte.rotation.y = mel(this.goulotte.rotation.y, this.lacet, amorti(4, dt)); const c = this.verse > 0; this.coule.visible = c; this.jet.visible = c && this.g.visible;
      if (c) { this.g.updateMatrixWorld(true); this.bout(_a); const h = Math.max(0.05, _a.y - this.fond); this.jet.position.set(_a.x, _a.y - h / 2, _a.z); this.jet.scale.set(1 + 0.1 * Math.sin(M.temps * 22), h, 1 + 0.1 * Math.cos(M.temps * 19)); }
    }
  }

  /* ---- le rouleau ---- */
  class Rouleau extends Roulant {
    constructor() { super('rouleau'); this.empattement = 1.25; this.avant = this.p('avant'); this.roues = [[this.p('bille'), 0.78], [this.p('roues').children[0], 0.68]]; this.roues = this.roues.map(([o, R]) => { const a = new T.Group(); a.position.copy(o.position); if (o.name === 'bille') { o.parent.add(a); o.position.set(0, 0, 0); a.add(o); return [a, R]; } const c = o.position.clone(); a.position.set(0, 0, 0); o.parent.add(a); a.add(o); o.position.copy(c); return [a, R]; }); this.braquage = 0; }
    anime(dt) { this.avant.rotation.y = mel(this.avant.rotation.y, this.braquage * 0.7, amorti(5, dt)); }
    bille(out = V()) { return out.set(this.x + Math.cos(this.cap) * 1.65, 0, this.z - Math.sin(this.cap) * 1.65); }
  }

  /* ---- la grue à tour ---- */
  class Grue {
    constructor() {
      this.nom = 'grue'; this.g = M.copie('grue'); M.scene.add(this.g); M.suivis.add(this); this.fleche = M.piece(this.g, 'fleche'); this.chariot = M.piece(this.g, 'chariot'); this.cr = M.copie('crochet'); M.scene.add(this.cr);
      this.cables = [0, 1].map(() => { const c = M.corde(0.028, 0x2a2e33); M.scene.add(c.m); return c; }); this.elingues = [0, 1].map(() => { const c = M.corde(0.022, 0x2a2e33); M.scene.add(c.m); c.m.visible = false; return c; });
      this.lests = []; this.angle = 0; this.r = 10; this.y = 6; this.s = V(); this.vs = V(); this.pc = V(); this.vc = V(); this.charge = null; this.penche = 0; this.balance = 1; this.x = -9.5; this.z = -7; this.neuf = true; this.placer(this.x, this.z);
    }
    placer(x, z) { this.x = x; this.z = z; this.g.position.set(x, M.sol.hauteur(x, z) - 0.05, z); this.neuf = true; return this; }
    voir(o) { this.g.visible = this.cr.visible = o; this.cables.forEach(c => { c.m.visible = o; }); if (!o) this.elingues.forEach(c => { c.m.visible = false; }); if (this.charge) this.charge.o.visible = o; return this; }
    mettreLests(n) { while (this.lests.length < n) { const l = M.copie('lest'); this.fleche.add(l); this.lests.push(l); } this.lests.forEach((l, i) => { l.visible = i < n; l.position.set(-6.9 + i * 0.68, -0.62, 0); }); }
    /* place le crochet au-dessus d'un point du sol */
    versXZ(x, z) { this.angle = Math.atan2(-(z - this.z), x - this.x); this.r = borne(Math.hypot(x - this.x, z - this.z), 2.2, 23.2); }
    get pos() { return {x: this.x + Math.cos(this.angle) * this.r, z: this.z - Math.sin(this.angle) * this.r}; }
    crochet(out = V()) { return out.copy(this.cr.position); }
    /* o : l'objet, haut : distance entre le crochet et l'origine de l'objet, ecart : demi-écart des deux élingues */
    prendre(o, haut, ecart = 0, yElingue = 0) { this.charge = {o, haut, ecart, yElingue}; M.scene.attach(o); }
    lacher() { const o = this.charge && this.charge.o; this.charge = null; this.elingues.forEach(c => { c.m.visible = false; }); return o; }
    maj(dt) {
      if (!this.g.visible) return; this.g.rotation.z = this.penche; this.fleche.rotation.y = this.angle; this.chariot.position.x = this.r; this.g.updateMatrixWorld(true); this.chariot.getWorldPosition(_a);
      if (this.neuf) { this.neuf = false; this.pc.copy(_a); this.vc.set(0, 0, 0); this.s.set(0, 0, 0); this.vs.set(0, 0, 0); }
      /* le balancement : un pendule poussé par les accélérations du chariot */
      const L = Math.max(1.5, _a.y - this.y); _b.subVectors(_a, this.pc).divideScalar(Math.max(dt, 1e-4)); _c.subVectors(_b, this.vc).divideScalar(Math.max(dt, 1e-4)).clampLength(0, 6); this.vc.copy(_b); this.pc.copy(_a);
      for (const k of ['x', 'z']) { this.vs[k] += (-9.8 / L * this.s[k] - _c[k] * 0.8 * this.balance - this.vs[k] * (this.charge ? 0.55 : 1.4)) * dt; this.s[k] = borne(this.s[k] + this.vs[k] * dt, -2.2, 2.2); }
      this.cr.position.set(_a.x + this.s.x, this.y, _a.z + this.s.z); this.cr.rotation.set(-this.s.z / L, this.angle, this.s.x / L); 
      [-0.32, 0.32].forEach((e, i) => { this.cables[i].entre(_b.set(_a.x + Math.cos(this.angle) * e, _a.y - 0.2, _a.z - Math.sin(this.angle) * e), _c.set(this.cr.position.x + Math.cos(this.angle) * e * 0.6, this.y + 1.1, this.cr.position.z - Math.sin(this.angle) * e * 0.6)); });
      const q = this.charge; if (q) {
        const c = this.cr.position; q.o.position.set(c.x + this.s.x * q.haut / L, this.y - q.haut, c.z + this.s.z * q.haut / L); q.o.rotation.z = this.s.x / L * 0.5; q.o.rotation.x = -this.s.z / L * 0.5; q.o.rotation.order = 'YXZ';
        const e = q.ecart; this.elingues.forEach((k, i) => { k.m.visible = e > 0; if (e) { const s = i ? 1 : -1, a = q.o.rotation.y; k.entre(_b.set(c.x, this.y + 0.02, c.z), _d.set(q.o.position.x + Math.cos(a) * e * s, q.o.position.y + q.yElingue, q.o.position.z - Math.sin(a) * e * s)); } });
      }
    }
    get calme() { return Math.hypot(this.s.x, this.s.z) < 0.16 && Math.hypot(this.vs.x, this.vs.z) < 0.25; }
  }

  /* ---- les ouvriers et les enfants ---- */
  const POSES = {      // corps penché, bras gauche, bras droit, jambe gauche, jambe droite (radians), hauteur
    repos: [0, 0.06, -0.06, 0, 0, 0], pousse: [-0.38, 1.5, 1.5, 0.5, -0.45, -0.05], tire: [0.3, 1.25, 1.35, 0.42, -0.3, -0.06], appuie: [-0.55, 1.35, 1.35, 0.35, -0.3, -0.08], salue: [0, 0.1, 2.9, 0, 0, 0], corde: [0.08, 2.1, 2.6, 0.12, -0.12, 0], pendu: [0.05, 2.85, 2.85, 0.5, -0.4, 0.3], porte: [0.12, 0.42, 0.42, 0.1, -0.1, 0], joie: [0, 2.7, 2.7, 0.15, -0.15, 0], conduit: [0, 1.0, 1.0, 1.3, 1.3, 0]
  };
  class Bonhomme {
    constructor(nom) { this.nom = nom; this.g = M.copie(nom); M.scene.add(this.g); M.suivis.add(this); const p = n => M.piece(this.g, n); this.J = [p('corps'), p('bras_g'), p('bras_d'), p('jambe_g'), p('jambe_d')]; this.y0 = this.J[0].position.y; this.pose = 'repos'; this.a = POSES.repos.slice(); this.but = null; this.marche = 0; this.ph = Math.random() * 6; this.cap = 0; this.x = 0; this.z = 0; this.y = null; this.effort = 0; this.g.rotation.order = 'YZX'; }
    placer(x, z, cap = 0, pose = 'repos') { this.x = x; this.z = z; this.cap = cap; this.pose = pose; this.but = null; this.a = POSES[pose].slice(); return this; }
    voir(o) { this.g.visible = o; return this; }
    aller(x, z, v = 2) { this.but = {x, z, v}; return this; }
    maj(dt) {
      if (!this.g.visible) return; let c = POSES[this.pose]; const t = M.temps + this.ph; let pas = 0;
      if (this.but) { const dx = this.but.x - this.x, dz = this.but.z - this.z, d = Math.hypot(dx, dz); if (d < 0.08) this.but = null; else { const v = Math.min(this.but.v * dt, d); this.x += dx / d * v; this.z += dz / d * v; const a = Math.atan2(-dz, dx); this.cap += Math.atan2(Math.sin(a - this.cap), Math.cos(a - this.cap)) * amorti(9, dt); pas = 1; } }
      this.marche = mel(this.marche, pas || (this.pas ? 1 : 0), amorti(8, dt)); const k = amorti(9, dt); for (let i = 0; i < 6; i++) this.a[i] = mel(this.a[i], c[i], k);
      const m = Math.sin(t * 9) * 0.55 * this.marche, tr = this.effort ? Math.sin(t * 38) * 0.02 * this.effort : 0; const [co, bg, bd, jg, jd] = this.J, A = this.a, sal = this.pose === 'salue' || this.pose === 'joie' ? Math.sin(t * 7) * 0.28 : 0;
      co.rotation.z = A[0] + tr; bg.rotation.z = A[1] - (c === POSES.repos ? m : 0); bd.rotation.z = A[2] + (c === POSES.repos ? m : 0); bd.rotation.x = -sal; if (this.pose === 'joie') bg.rotation.x = sal; else bg.rotation.x = 0; jg.rotation.z = A[3] * (1 - this.marche) + m; jd.rotation.z = A[4] * (1 - this.marche) - m;
      const saut = this.pose === 'joie' ? Math.abs(Math.sin(t * 5)) * 0.22 : 0; co.position.y = this.y0 + Math.sin(t * 2) * 0.006 + A[5] * 0.3; this.g.position.set(this.x, (this.y ?? M.sol.hauteur(this.x, this.z)) + saut + Math.max(0, A[5]), this.z); this.g.rotation.y = this.cap;
    }
  }
  return {T, V, tas, matTerre, matBeton, Pelleteuse, Benne, Betonniere, Rouleau, Grue, Bonhomme};
}
