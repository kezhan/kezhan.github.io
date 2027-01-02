/* A mission one DOES (GR74): nothing to answer, the thing to understand decides whether it works. One engine, data by city (villes/ID.js, « faire »).
 *   const f = faire(o) ; f.ouvrir(m, metres) → who asks, to stand in the street, or null ; f.parler() ; f.temps(dt, occupe) every frame
 *   f.tient: the feet are held and the eye is in the child's head ; f.manche(az): the stick, pushed up or pulled back ; f.bouton(): the one button, or null
 *   f.mission(): { x, z } where the gold star turns, until the mission is done ; f.etat(): what the robot reads (outils/histoires.js) ; f.actif
 * o: { place({ x, z, r }) keeps a place free of parked cars, THREE, scene(), S(), pos, tete: { get(), set(lacet, tangage) }, autos(), rues(), cote(), niveau(), dire, carte, fermer, son, barre(text, seconds), gagner, su, arret() }
 * The first kind is « traverser »: really cross a street, where the cars come from the side one has to look at.
 *   m: { sorte: 'traverser', qui, nom, fait, chez: [lat, lon] where the one who asks stands (far pavement), ou: [lat, lon] the middle of the street, at the island,
 *        de: [lat, lon] a point of the pavement one starts from, droit: metres along the street to the place without an island (level 2), cloche: seconds before the bell (level 2), textes }
 * The cars are the city's own (monde.js): the mission only sends them along the street. Nobody is ever hit: the foot stops before the lane, and the engine holds the child. */
const { sin, cos, abs, min, max, hypot, atan2, PI, random } = Math;
// the words every crossing shares ; a city's own words (who asks, what is carried) are in its file and come over these
const MOTS = {
  yeuxDroite: 'Tes yeux d’abord ! Tourne la tête à droite : les voitures viennent de là.', yeuxGauche: 'Tes yeux d’abord ! Tourne la tête à gauche : les voitures viennent de là.',
  tutDroite: 'Tûût ! Elle arrivait de ta droite. Regarde d’abord de ce côté.', tutGauche: 'Tûût ! Elle arrivait de ta gauche. Regarde d’abord de ce côté.',
  encoreDroite: 'Tûût ! Il en venait encore une, à droite. Attends que la rue soit vide.', encoreGauche: 'Tûût ! Il en venait encore une, à gauche. Attends que la rue soit vide.',
  parIle: 'Par les pas dorés ! C’est là que l’on traverse.', vasY: 'Plus personne : la rue est vide. Vas-y !'
};
const VITE = 1.8, AMONT = 70, LIBRE = 50, LIBRE2 = 64, VOIT = .7;      // walking speed (m/s) ; where the cars are sent from, how far a lane must be empty (one half, the whole street), how wide the head must turn (rad from the street's own line)

export function faire(o) {
  const T = o.THREE; let M = null, g = null, e = null, D = null, G = null, t = 0;      // the mission, its objects, where one is in it, who asks, the geometry, the clock
  const dit = (k, ms = 6500) => { const s = M.textes[k]; if (s) o.dire(s, ms); };
  const niv = () => min(2, o.niveau());
  // ---- the street: a point and its direction at s metres ; the nearest street to a point
  const pointDe = (r, s) => { let a = 0; for (let i = 1; i < r.p.length; i++) { const p = r.p[i - 1], q = r.p[i], d = hypot(q[0] - p[0], q[1] - p[1]); if (a + d >= s || i === r.p.length - 1) { const k = d ? max(0, min(1, (s - a) / d)) : 0; return [p[0] + (q[0] - p[0]) * k, p[1] + (q[1] - p[1]) * k, (q[0] - p[0]) / (d || 1), (q[1] - p[1]) / (d || 1)]; } a += d; } return [r.p[0][0], r.p[0][1], 1, 0]; };
  const longueur = r => { if (r.L) return r.L; let a = 0; for (let i = 1; i < r.p.length; i++) a += hypot(r.p[i][0] - r.p[i - 1][0], r.p[i][1] - r.p[i - 1][1]); return a; };
  function pres(x, z) { let m = null; o.rues().forEach((r, i) => { if (r.l < 6) return; let a = 0; for (let j = 1; j < r.p.length; j++) { const p = r.p[j - 1], q = r.p[j], d = hypot(q[0] - p[0], q[1] - p[1]) || 1, k = max(0, min(1, ((x - p[0]) * (q[0] - p[0]) + (z - p[1]) * (q[1] - p[1])) / (d * d))), e2 = hypot(x - p[0] - (q[0] - p[0]) * k, z - p[1] - (q[1] - p[1]) * k); if (!m || e2 < m.e) m = { i, s: a + d * k, e: e2 }; a += d; } }); return m; }
  // where the cars of a lane come from: AMONT metres before the crossing, along the street and, when it is too short, along the street that leads into it
  function source(R, s, d) { const rues = o.rues(), route = [[R, d]]; let r = R, dir = d, besoin = AMONT, dispo = d > 0 ? s : longueur(rues[R]) - s;
    for (let n = 0; dispo < besoin + 1 && n < 3; n++) { const debut = dir > 0 ? rues[r].p[0] : rues[r].p[rues[r].p.length - 1], cap0 = pointDe(rues[r], dir > 0 ? .5 : longueur(rues[r]) - .5); let mieux = null;
      rues.forEach((q, i) => { if (i === r || q.l < 4 || route.some(x => x[0] === i)) return; for (const d2 of [1, -1]) { const fin = d2 > 0 ? q.p[q.p.length - 1] : q.p[0]; if (hypot(fin[0] - debut[0], fin[1] - debut[1]) > 1.5) continue; const c = pointDe(q, d2 > 0 ? longueur(q) - .5 : .5), al = (c[2] * d2) * (cap0[2] * dir) + (c[3] * d2) * (cap0[3] * dir); if (!mieux || al > mieux.al) mieux = { i, d: d2, al }; } });
      if (!mieux || mieux.al < .2) break; besoin -= dispo; r = mieux.i; dir = mieux.d; route.unshift([r, dir]); dispo = longueur(rues[r]); }
    const L = longueur(rues[r]), recul = min(besoin, dispo - 1); return { route, s: route.length === 1 ? s - d * recul : dir > 0 ? L - recul : recul }; }      /* recul: metres before the end of the first street of the route (or before the crossing, on the street itself) */
  // how far before the crossing the nearest car of this lane is (metres ; 999: none)
  function avant(R, sc, d) { const rues = o.rues(); let m = 999; for (const a of o.autos()) { if (a.r < 0 || !a.o.visible && !a.mien) continue; let u = 999; if (a.r === R && a.d === d) { u = (sc - a.s) * d; if (u <= -3.5) continue; u = max(0, u); } else if (a.mien && a.mien.R === R && a.mien.d === d) { const ro = a.mien.route; u = a.d > 0 ? longueur(rues[a.r]) - a.s : a.s; for (let i = a.mien.i + 1; i < ro.length - 1; i++) u += longueur(rues[ro[i][0]]); u += d > 0 ? sc : longueur(rues[R]) - sc; } else continue;
      if (a.v < .5 && u > 20) continue;      /* a car that waits further than 20 m (a red light, a queue) cannot be there in time: the street counts as empty, as it would for whoever looks */
      if (u < m) m = u; } return m; }
  function envoyer(R, sc, d) { const src = G.sources[d > 0 ? 1 : 0], p = o.pos, libres = o.autos().filter(a => !a.bus && !a.mien && (a.r < 0 || hypot(a.x - p.x, a.z - p.z) > 85)); if (!libres.length) return false;
    libres.sort((a, b) => (a.r < 0 ? -1 : 0) - (b.r < 0 ? -1 : 0) || hypot(b.x - p.x, b.z - p.z) - hypot(a.x - p.x, a.z - p.z)); const a = libres[0], [r0, d0] = src.route[0], q = pointDe(o.rues()[r0], src.s);
    a.r = r0; a.d = d0; a.s = src.s; a.v = 8.5; a.x = q[0]; a.z = q[1]; a.y = undefined;      /* x, z: a car kept far away is put away again by the city (monde.js) */
    a.cap = atan2(q[2] * d0, q[3] * d0); a.immo = 0; a.attend = 0; a.k = 0; a.recule = 0; a.bloque = false; a.mien = { R, d, route: src.route, i: 0 }; return true; }
  function tenirLaRoute() { const rues = o.rues(); for (const a of o.autos()) { const m = a.mien; if (!m) continue; if (a.r < 0) { a.mien = null; continue; } const [r, d] = m.route[m.i]; if (a.r === r && a.d === d) continue; if (m.i + 1 < m.route.length) { m.i++; const [r2, d2] = m.route[m.i]; a.r = r2; a.d = d2; a.s = d2 > 0 ? .05 : longueur(rues[r2]) - .05; } else a.mien = null; } }

  // ---- what is drawn: a picture on the ground, the island, the apple, the star
  function sol(dessin, w, h, x, z, y, angle) { const c = document.createElement('canvas'); c.width = 256; c.height = round(256 * h / w); dessin(c.getContext('2d'), c.width, c.height); const m = new T.Mesh(new T.PlaneGeometry(w, h), new T.MeshBasicMaterial({ map: new T.CanvasTexture(c), transparent: true, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -4 })); m.rotation.set(-PI / 2, 0, angle); m.position.set(x, y, z); m.renderOrder = 3; g.add(m); return m; }
  const round = Math.round;
  const pasDessin = (c, w, h) => { c.fillStyle = '#ffc93c'; c.strokeStyle = '#1d2340'; c.lineWidth = 7; for (const k of [-1, 1]) { c.beginPath(); c.ellipse(w / 2 + k * w * .19, h * .56, w * .105, h * .25, 0, 0, 7); c.fill(); c.stroke(); c.beginPath(); c.ellipse(w / 2 + k * w * .19, h * .2, w * .085, h * .085, 0, 0, 7); c.fill(); c.stroke(); } };
  const yeuxDessin = (c, w, h) => { c.lineJoin = c.lineCap = 'round'; c.strokeStyle = '#1d2340'; c.lineWidth = 9; c.fillStyle = '#fff'; for (const k of [0, 1]) { c.beginPath(); c.arc(w * (.17 + k * .23), h / 2, h * .3, 0, 7); c.fill(); c.stroke(); } c.fillStyle = '#1d2340'; for (const k of [0, 1]) { c.beginPath(); c.arc(w * (.215 + k * .23), h / 2, h * .13, 0, 7); c.fill(); }
    c.fillStyle = '#ffc93c'; c.beginPath(); c.moveTo(w * .56, h * .36); c.lineTo(w * .76, h * .36); c.lineTo(w * .76, h * .16); c.lineTo(w * .97, h * .5); c.lineTo(w * .76, h * .84); c.lineTo(w * .76, h * .64); c.lineTo(w * .56, h * .64); c.closePath(); c.fill(); c.stroke(); };
  const etoile = () => { const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r = i % 2 ? .24 : .58, u = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(u) * r, cos(u) * r); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); return new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5200' })); };

  // ---- « traverser »: the geometry of one crossing place at s metres along the street
  function lieuA(R, s, n0) { const S = o.S(), r = o.rues()[R], p = pointDe(r, s), tg = [p[2], p[3]], n = [-tg[1], tg[0]].map(v => v * n0), bord = k => { let w = 1; while (w < 14 && S.case_(p[0] + n[0] * w * k, p[1] + n[1] * w * k) === 2) w += .25; return w + .55; }, wa = bord(1), wb = bord(-1);
    return { s, c: [p[0], p[1]], tg, n, a: [p[0] + n[0] * wa, p[1] + n[1] * wa], b: [p[0] - n[0] * wb, p[1] - n[1] * wb], wa, wb }; }
  function ouvrirTraverser(metres) { const S = o.S(), c = metres(M.ou[0], M.ou[1]), de = metres(M.de[0], M.de[1]), chez = metres(M.chez[0], M.chez[1]), m = pres(c[0], c[1]); if (!m || m.e > 8) return null;
    const R = m.i, r = o.rues()[R], p = pointDe(r, m.s), n0 = (de[0] - p[0]) * -p[3] + (de[1] - p[1]) * p[2] > 0 ? 1 : -1, ile = lieuA(R, m.s, n0), droit = lieuA(R, m.s + (M.droit || -16), n0), k = o.cote(), larg = min(r.l * .24, 2.2);
    // the lane on the side one starts from: the direction d whose cars drive on that side (monde.js: the car stands at −cos(cap), sin(cap) times the side, from the middle)
    const cote = d => { const cap = atan2(ile.tg[0] * d, ile.tg[1] * d); return (-cos(cap) * larg * k) * ile.n[0] + (sin(cap) * larg * k) * ile.n[1]; }, dN = cote(1) > 0 ? 1 : -1, am = d => [-ile.tg[0] * d, -ile.tg[1] * d];
    G = { R, dN, ile, droit, am, chez, sources: [source(R, m.s, -1), source(R, m.s, 1)], h: S.haut(c[0], c[1]) };
    // the places where one waits. vers: where one walks next ; voies: the lanes one is about to cross, each with the side its cars come from
    const L = (x, vers, voies, s, sur) => ({ x, vers, voies: voies.map(d => ({ d, am: am(d) })), s, sur: !!sur });
    G.aller = [L(ile.a, ile.c, [dN], ile.s), L(ile.c, ile.b, [-dN], ile.s, true)]; G.retour = [L(ile.b, ile.c, [-dN], ile.s), L(ile.c, ile.a, [dN], ile.s, true)]; G.direct = [L(droit.a, droit.b, [dN, -dN], droit.s)];
    const y = G.h; // the island: a pale slab and two posts
    { const w = 1.6, l = 5.2, b = new T.Mesh(new T.BoxGeometry(l, .16, w), new T.MeshLambertMaterial({ color: '#d9d4c7' })); b.position.set(ile.c[0], y + .08, ile.c[1]); b.rotation.y = -atan2(ile.tg[1], ile.tg[0]); g.add(b);
      for (const u of [-1, 1]) { const po = new T.Mesh(new T.CylinderGeometry(.15, .18, .44, 10), new T.MeshLambertMaterial({ color: '#f7f5ee' })), ha = new T.Mesh(new T.SphereGeometry(.18, 10, 8), new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#8a6200' })); po.position.set(ile.c[0] + ile.tg[0] * u * 2.3, y + .38, ile.c[1] + ile.tg[1] * u * 2.3); ha.position.copy(po.position); ha.position.y += .29;      /* low posts: from the island one looks along the street, over them */ g.add(po, ha); } }
    const face = q => atan2(-(q.vers[1] - q.x[1]), q.vers[0] - q.x[0]) - PI / 2;      // the picture's top away from whoever stands there
    const marque = (q, haut = 0) => sol(pasDessin, 1.15, 1.15, q.x[0], q.x[1], S.haut(q.x[0], q.x[1]) + haut + .04, face(q));
    G.marques = [marque(G.aller[0]), marque(G.aller[1], .16), marque(G.retour[0]), marque(G.direct[0])];
    // at 5: two eyes and an arrow on the road, in front of each place, towards the side the cars come from
    const fleche = (q, haut = 0) => { const a = q.voies[0].am, u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], d = hypot(u[0], u[1]) || 1, x = q.x[0] + u[0] / d * (q.sur ? 3.3 : 4.1), z = q.x[1] + u[1] / d * (q.sur ? 3.3 : 4.1); return sol(yeuxDessin, 3.3, 1.5, x, z, S.haut(x, z) + haut + .05, atan2(-a[1], a[0])); };
    G.fleches = [fleche(G.aller[0]), fleche(G.aller[1]), fleche(G.retour[0]), fleche(G.retour[1])];
    // the apple, and its star
    G.pomme = new T.Group(); { const f = new T.Mesh(new T.SphereGeometry(.17, 12, 10), new T.MeshLambertMaterial({ color: '#d8322b' })), q = new T.Mesh(new T.CylinderGeometry(.015, .02, .12, 5), new T.MeshLambertMaterial({ color: '#5a3a1a' })), fe = new T.Mesh(new T.SphereGeometry(.07, 6, 5), new T.MeshLambertMaterial({ color: '#4c9a3f' })); f.scale.y = .92; f.position.y = .17; q.position.y = .37; fe.position.set(.07, .38, 0); fe.scale.set(1.4, .4, .8); G.pomme.add(f, q, fe); } g.add(G.pomme);
    G.etoile = etoile(); g.add(G.etoile); G.place = { x: (ile.c[0] + droit.c[0]) / 2, z: (ile.c[1] + droit.c[1]) / 2, r: 17 }; if (o.place) o.place(G.place);      /* no parked car where one crosses: one must see, and be seen */
    return { nom: M.qui, x: chez[0], z: chez[1], sorte: 'faire' }; }
  const depart = () => niv() === 2 ? G.direct[0] : G.aller[0];
  function montrer() { if (!G) return; const n = niv(), su = o.su(M.fait), d = depart(), retour = e && e.retour, porte = e && e.porte; G.pomme.visible = !porte && !su && !retour; G.pomme.position.set(d.x[0] + G.ile.tg[0] * .75, o.S().haut(d.x[0], d.x[1]), d.x[1] + G.ile.tg[1] * .75);
    const ou = retour ? G.ile.a : d.x; G.etoile.visible = !su && (!porte || retour); G.etoile.position.set(ou[0], o.S().haut(ou[0], ou[1]) + 2.6, ou[1]);
    G.fleches.forEach((f, i) => { f.visible = n === 0 && !su && i < 2; }); G.marques[2].visible = n === 1; G.marques[3].visible = n === 2; }

  // ---- the crossing itself. e: { ph: 'regarde' | 'marche' | 'oups' | 'porte', l the list of places, i, vu: [seconds left for each lane], fixe, … }
  const lieu = () => e.l[e.i];
  function prendre(l, i) { const q = l[i]; if (o.place) o.place(G.place); e = { ...(e || {}), ditVide: false, aide: false, ph: 'regarde', l, i, vu: q.voies.map(() => 0), fixe: q.voies.map(() => 0), pret: false, depuis: 0 }; o.arret(); o.pos.x = q.x[0]; o.pos.z = q.x[1]; o.tete.set(atan2(q.vers[0] - q.x[0], -(q.vers[1] - q.x[1])), -.13); }
  function commencer() { const n = niv(), l = n === 2 ? G.direct : G.aller; e = { porte: true, fautes: 0, bateau: 1, cloche: n === 2 ? M.cloche || 70 : 0, prochains: [2, 5], pasVu: 0 }; prendre(l, 0); o.son('juste'); dit(n === 2 ? 'prise2' : 'prise', 8000); montrer(); barre(); }
  const barre = () => { if (!e) return o.barre('', null); o.barre(M.textes[e.retour ? 'barreRetour' : 'barre'], e.cloche ? max(0, e.cloche) : null); };
  const regardeVers = am => { const l = o.tete.get(), v = [sin(l), -cos(l)]; return Math.acos(max(-1, min(1, v[0] * am[0] + v[1] * am[1]))) < VOIT; };
  const cote = (q, am) => { const f = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]]; return -f[1] * am[0] + f[0] * am[1] > 0 ? 'droite' : 'gauche'; };      // seen by whoever faces the other pavement
  function clair(q, j) { const v = q.voies[j], u = avant(G.R, q.s, v.d); return u > (q.voies.length > 1 ? (j ? LIBRE2 : LIBRE) : LIBRE); }
  function va() { if (!e || e.ph !== 'regarde') return; const q = lieu(), vus = e.vu.map(v => v > 0), clairs = q.voies.map((v, j) => clair(q, j)), j = clairs.indexOf(false);
    if (j < 0 && vus.every(Boolean)) { e.ph = 'marche'; e.pas = 0; o.son('pas'); return; }
    e.fautes++; const k = j < 0 ? vus.indexOf(false) : j, c = cote(q, q.voies[k].am);
    if (j < 0) { o.son('non'); dit(c === 'droite' ? 'yeuxDroite' : 'yeuxGauche', 5000); return; }      /* the street is empty, but the eyes did not look: the feet stay */
    e.ph = 'oups'; e.t = 0; e.voie = q.voies[k].d; e.klaxon = false; e.mot = (vus[k] ? 'encore' : 'tut') + (c === 'droite' ? 'Droite' : 'Gauche'); }
  function livrer() { const n = niv(); o.son('fete'); if (D && D.p && D.p.geste) D.p.geste('Cheering'); e.porte = false;
    if (n === 1 && !e.retour) { e.retour = true; e.ph = 'libre'; montrer(); barre(); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes.merciRetour, suite: [[M.textes.ouiRetour, o.fermer]] }); return; }
    finir(); }
  function finir() { const n = niv(), b = e.bateau, f = e.fautes; e = null; o.barre('', null); o.gagner(M.fait); montrer(); if (D && D.p && D.p.geste) D.p.geste('Waving'); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[n === 2 ? (b > 1 ? 'fin2tard' : 'fin2') : n === 1 ? 'fin1' : 'fin0'], suite: [['Continuer', o.fermer]] }); G.fautes = f; G.bateau = b; }

  function tempsTraverser(dt, occupe) { const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5; tenirLaRoute();
    const d0 = depart(), loin = hypot(p.x - G.ile.c[0], p.z - G.ile.c[1]); if (loin > 120) { if (e && e.ph !== 'libre') { e = null; o.barre('', null); montrer(); } return; }
    // the traffic of the street. As long as nobody has looked towards a lane, its cars keep coming ; looked at, the last ones pass and the lane empties. At 11 the cars come by the clock, whoever looks.
    if (!su || e) for (const j of [0, 1]) { const d = j ? 1 : -1; let veut = 'peu'; if (n === 2) veut = 'horloge'; else if (e && e.ph === 'regarde') { const k = lieu().voies.findIndex(v => v.d === d); if (k >= 0) veut = e.vu[k] > 0 ? 'rien' : 'flot'; } else if (e && (e.ph === 'marche' || e.ph === 'oups')) veut = 'rien'; else if (!e && hypot(p.x - d0.x[0], p.z - d0.x[1]) < 28 && d === d0.voies[0].d) veut = 'flot';
      G.tic = G.tic || [1, 3]; G.tic[j] -= dt; if (G.tic[j] > 0 || veut === 'rien') { if (veut === 'rien') G.tic[j] = max(G.tic[j], .6); continue; }
      if (n === 2) { G.rang = G.rang || [0, 0]; const per = j ? [3.2, 3.2, 12.5] : [3.4, 11.5]; if (envoyer(G.R, G.ile.s, d)) { G.tic[j] = per[G.rang[j] % per.length]; G.rang[j]++; } else G.tic[j] = 1; continue; }
      if (envoyer(G.R, G.ile.s, d)) G.tic[j] = veut === 'flot' ? 4.1 : 8 + random() * 6; else G.tic[j] = 1; }
    if (occupe) return;
    if (!e) { if (!su && hypot(p.x - d0.x[0], p.z - d0.x[1]) < 1.6) commencer(); return; }
    if (e.cloche) { e.cloche -= dt; if (e.cloche <= 0) { e.cloche = M.cloche || 70; e.bateau++; o.son('non'); dit('cloche', 6000); } barre(); }
    if (e.ph === 'libre') {      // free feet: towards the one who waits, back to the gold steps one has left, or (at 8) to the gold steps of the way back
      const sur = q => hypot(p.x - q.x[0], p.z - q.x[1]) < 1.6;
      if (e.retour) { if (sur(G.retour[0])) { prendre(G.retour, 0); dit('retour', 6500); } return; }
      if (e.traverse) { if (hypot(p.x - G.chez[0], p.z - G.chez[1]) < 3.1) livrer(); return; }
      if (sur(G.aller[0])) prendre(G.aller, 0); else if (n === 2 && sur(G.direct[0])) prendre(G.direct, 0);
      return; }
    const q = lieu();
    if (e.ph === 'regarde') { p.x = q.x[0]; p.z = q.x[1]; e.depuis += dt; q.voies.forEach((v, j) => { if (regardeVers(v.am)) { e.fixe[j] += dt; if (e.fixe[j] > .35) e.vu[j] = n === 0 ? 6 : 4; } else { e.fixe[j] = 0; e.vu[j] = max(0, e.vu[j] - dt); } });
      if (n === 0 && !e.ditVide && e.vu.every(v => v > 0) && q.voies.every((v, j) => clair(q, j))) { e.vide = (e.vide || 0) + dt; if (e.vide > 2.5) { e.ditVide = true; dit('vasY', 4500); } } else e.vide = 0;      /* at 5: the street is empty and one still waits: a voice says so, once */
      if (e.depuis > 9 && !e.aide && e.vu.every(v => v <= 0)) { e.aide = true; dit(cote(q, q.voies[0].am) === 'droite' ? 'yeuxDroite' : 'yeuxGauche', 5500); } return; }
    if (e.ph === 'marche') { const dx = q.vers[0] - p.x, dz = q.vers[1] - p.z, d = hypot(dx, dz), a = VITE * dt; e.pas += dt; if (e.pas > .45) { e.pas = 0; o.son('pas'); }
      if (d <= a) { p.x = q.vers[0]; p.z = q.vers[1]; if (e.i + 1 < e.l.length) { prendre(e.l, e.i + 1); if (!e.ditIle) { e.ditIle = true; dit(e.retour ? 'ileRetour' : 'ile', 6500); } } else if (e.retour) finir(); else { e.ph = 'libre'; e.traverse = true; o.tete.set(atan2(G.chez[0] - p.x, -(G.chez[1] - p.z)), -.05); dit('arrive', 5000); } }
      else { p.x += dx / d * a; p.z += dz / d * a; } return; }
    if (e.ph === 'oups') { e.t += dt; const u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], L = hypot(u[0], u[1]) || 1, k = e.t < .45 ? e.t / .45 : e.t < 1.5 ? 1 : max(0, 1 - (e.t - 1.5) / .4), av = q.sur ? .45 : 1.25; p.x = q.x[0] + u[0] / L * av * k; p.z = q.x[1] + u[1] / L * av * k;
      if (!e.klaxon && e.t > .3) { e.klaxon = true; o.son('klaxon'); dit(e.mot, 6500); }
      if (e.t > .3 && e.t < 1.5) { const v = q.voies.find(v => v.d === e.voie), but = atan2(v.am[0], -v.am[1]), l = o.tete.get(); o.tete.set(l + atan2(sin(but - l), cos(but - l)) * min(1, dt * 5)); }      /* the head turns to the horn: one sees the car that has stopped, and where it came from */
      for (const a of o.autos()) if (a.r === G.R && a.d === e.voie) { const w = (q.s - a.s) * a.d; if (w > -1 && w < 45) { a.v = max(0, a.v - 16 * dt); a.k = 5; a.attend = 1; } }      /* the driver has seen the foot: the car stops */
      if (e.t >= 1.5) { const but = atan2(u[0], -u[1]), l = o.tete.get(); o.tete.set(e.t > 1.9 ? but : l + atan2(sin(but - l), cos(but - l)) * min(1, dt * 9)); }      /* and the head comes back to the front: the horn showed where they come from, the look that counts is the one the child makes */
      if (e.t > 1.9) { e.ph = 'regarde'; e.vu = e.vu.map(() => 0); e.fixe = e.fixe.map(() => 0); e.depuis = 0; p.x = q.x[0]; p.z = q.x[1]; } } }

  return {
    get actif() { return !!e; }, get tient() { return !!e && e.ph !== 'libre'; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...MOTS, ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M || M.sorte !== 'traverser') { M = null; return null; } g = new T.Group(); o.scene().add(g); const d = ouvrirTraverser(metres); if (!d) { g.removeFromParent(); M = g = null; return null; } montrer(); return D = d; },
    qui(d) { D = d; },      // the one who asks, once he stands in the street (his model comes later: d.p)
    parler() { if (!M) return; if (e && e.porte && e.traverse) return livrer(); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : e && e.retour ? 'merciRetour' : e && e.porte ? 'parIle' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps(dt, occupe) { if (M && G) { const a = e && e.ph, n = niv(); if (G.n !== n) { G.n = n; if (e) { e = null; o.barre('', null); } montrer(); } tempsTraverser(dt, occupe); if ((e && e.ph) !== a) montrer(); } },
    manche(az) { if (!e) return; const haut = az > .55, bas = az < -.55; if (haut && !e.pret) va(); e.pret = haut; if (bas && e.ph === 'regarde' && !lieu().sur && e.depuis > .6) { const q = lieu(), u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], L = hypot(u[0], u[1]) || 1; o.pos.x = q.x[0] - u[0] / L * 2.4; o.pos.z = q.x[1] - u[1] / L * 2.4; e.ph = 'libre'; } },
    bouton() { return e && e.ph === 'regarde' ? { t: 'J’y vais', f: va } : null; },
    mission() { if (!M || !G || o.su(M.fait)) return null; const d = e && e.retour ? { x: G.ile.a } : depart(); return { x: d.x[0], z: d.x[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const q = e && e.l ? lieu() : null, p = o.pos; let pres2 = 99; for (const a of o.autos()) if (a.r >= 0 && a.o.visible) pres2 = min(pres2, hypot(a.x - p.x, a.z - p.z));
      return { ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', i: e ? e.i : -1, niveau: niv(), porte: !!(e && e.porte), retour: !!(e && e.retour), fautes: e ? e.fautes : G.fautes || 0, bateau: e ? e.bateau : G.bateau || 0, cloche: e ? e.cloche : 0, vu: e && e.vu ? e.vu.map(v => v > 0) : [], clair: q ? q.voies.map((v, j) => clair(q, j)) : [], avant: q ? q.voies.map(v => round(avant(G.R, q.s, v.d))) : [],
        lieu: q ? { x: q.x, vers: q.vers, voies: q.voies.map(v => ({ d: v.d, am: v.am, cote: cote(q, v.am) })) } : null, depart: depart().x, autre: niv() === 2 ? G.aller[0].x : null, retourDe: G.retour[0].x, chez: G.chez, auto: +pres2.toFixed(2), dN: G.dN, rue: G.R, larg: [G.ile.wa, G.ile.wb] }; },
    arreter() { if (e) { e = null; o.barre('', null); montrer(); } }
  };
}
