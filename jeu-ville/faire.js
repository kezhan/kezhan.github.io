/* A mission one DOES (GR74): nothing to answer, the thing to understand decides whether it works. One engine, data by city (villes/ID.js, « faire »).
 *   const f = faire(o) ; f.ouvrir(m, metres) → who asks, to stand in the street, or null ; f.parler() ; f.temps(dt, occupe) every frame
 *   f.tient: the feet are held and the eye is in the child's head ; f.manche(az): the stick, pushed up or pulled back ; f.bouton(): the one button, or null
 *   f.mission(): { x, z } where the gold star turns, until the mission is done ; f.etat(): what the robot reads (outils/histoires.js) ; f.actif
 * o: { place({ x, z, r }) keeps a place free of parked cars, THREE, scene(), S(), pos, tete: { get(), set(lacet, tangage) }, autos(), rues(), cote(), niveau(), dire, carte, fermer, son, barre(text, seconds), gagner, su, arret() }
 * The first kind is « traverser »: really cross a street, where the cars come from the side one has to look at.
 *   m: { sorte: 'traverser', qui, nom, fait, chez: [lat, lon] where the one who asks stands (far pavement), ou: [lat, lon] the middle of the street, at the island,
 *        de: [lat, lon] a point of the pavement one starts from, droit: metres along the street to the place without an island (level 2), textes }
 * Before the step one has looked where the cars come from AND the other way (« regards »): the rule one takes home is « look where they come from, and both ways », not « right first ».
 * At 11 nothing presses: the one who waits holds a watch, one bets which way is quicker (straight across, or by the island), tries one, then the other on the way back if one likes, and the real times are compared.
 * The cars are the city's own (monde.js): the mission only sends them along the street. Nobody is ever hit: the foot stops before the lane, and the engine holds the child. */
import { sorteCadre } from './cadre.js?v=1'; import { sortes2 } from './faire2.js?v=3';      // the kinds of the other cities (Rome…)
const { sin, cos, abs, min, max, hypot, atan2, PI, random } = Math;
// the words every crossing shares ; a city's own words (who asks, what is carried) are in its file and come over these
const MOTS = {
  yeuxDroite: 'Tes yeux d’abord ! Tourne la tête à droite : les voitures viennent de là.', yeuxGauche: 'Tes yeux d’abord ! Tourne la tête à gauche : les voitures viennent de là.',
  tutDroite: 'Tûût ! Elle arrivait de ta droite. Regarde d’où viennent les voitures.', tutGauche: 'Tûût ! Elle arrivait de ta gauche. Regarde d’où viennent les voitures.',
  encoreDroite: 'Tûût ! Il en venait encore une, à droite. Attends que la rue soit vide.', encoreGauche: 'Tûût ! Il en venait encore une, à gauche. Attends que la rue soit vide.',
  parIle: 'Par les pas dorés ! C’est là que l’on traverse.', vasY: 'Plus personne : la rue est vide. Vas-y !',
  autreCote: 'Et de l’autre côté ? Regarde des deux côtés avant d’avancer.'
};
const VITE = 1.8, AMONT = 70, LIBRE = 50, LIBRE2 = 64, VOIT = .7;      // walking speed (m/s) ; where the cars are sent from, how far a lane must be empty (one half, the whole street), how wide the head must turn (rad from the street's own line)

/* ---- « ombre » (Seville): carry an ice cream from the seller's cart to the one who waits, on free feet. In the sun it melts in a few seconds, in the shade hardly at all: whoever walks in the shade arrives, whoever goes straight through the sun arrives with nothing, and goes back for another (never a dead end).
 *   m: { sorte: 'ombre', qui, nom, fait, glacier: [lat, lon] the cart, chez: [lat, lon] the one who waits (in the shade at every hour played), heures: [[13], [9, 13], [9, 13]] the hours played at each level, textes }
 * The shade is the game's own: one ray from the child towards the sun (o.soleil()), against everything that casts a shadow on the ground. The hour is held while one plays.
 * At 8 and 11 one carries twice, at two hours: the shade of the houses has changed sides, and the way that worked in the morning melts everything at 13 h. At 11 one bets first, and what is left is measured both times. */
const SOLEIL = 4.5, OMBRE = 170, ALLURE = 2.6, ABRI = 2.1;      // seconds of sun, and of shade, that melt a whole ice cream ; the pace of whoever carries one (m/s) ; the shade of the seller's parasol (m)
function sorteOmbre(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0, liste = null, tListe = -9; const rc = new T.Raycaster(), P0 = new T.Vector3(); rc.far = 300;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 6500) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, pres = (q, r) => hypot(o.pos.x - q[0], o.pos.z - q[1]) < r;
  // everything that casts a shadow, but the child, and what this mission draws (its parasol is counted apart: ABRI)
  function ombres() { if (liste && t - tListe < 4) return liste; tListe = t; const hors = new Set([g, o.perso()].filter(Boolean)); liste = []; o.scene().traverse(m => { if (!m.isMesh || !m.castShadow || m.isSkinnedMesh) return; for (let q = m; q; q = q.parent) if (hors.has(q) || !q.visible) return; liste.push(m); }); return liste; }
  function auSoleil(x, z) { if (hypot(x - G.glacier[0], z - G.glacier[1]) < ABRI) return false; const d = o.soleil(); if (!d || d.y < .05) return false; P0.set(x, o.S().haut(x, z) + 1.2, z); rc.set(P0, d); return rc.intersectObjects(ombres(), false).length === 0; }
  const mat = c => new T.MeshLambertMaterial({ color: c }), pose = (m, x, y, z) => { m.position.set(x, y, z); m.castShadow = true; return m; };
  function glace(k) { const c = new T.Group(), co = new T.Mesh(new T.ConeGeometry(.075 * k, .24 * k, 10), mat('#d9a35f')), b = new T.Mesh(new T.SphereGeometry(.1 * k, 12, 10), mat('#ff9fbd')); co.rotation.x = PI; co.position.y = .12 * k; b.position.y = .3 * k; c.add(co, b); c.boule = b; return c; }
  function dessiner() { const S = o.S(), [x, z] = G.glacier, y = S.haut(x, z), c = new T.Group(); c.position.set(x, y, z); c.rotation.y = G.cap;
    c.add(pose(new T.Mesh(new T.BoxGeometry(1.5, .75, .8), mat('#fff8ec')), 0, .75, 0), pose(new T.Mesh(new T.BoxGeometry(1.52, .16, .82), mat('#e2574c')), 0, .5, 0), pose(new T.Mesh(new T.CylinderGeometry(.035, .035, 2.1, 6), mat('#6b4a2a')), .55, 1.75, 0));
    for (const k of [-1, 1]) { const ro = pose(new T.Mesh(new T.CylinderGeometry(.3, .3, .08, 14), mat('#3a3f55')), -.45, .3, k * .44); ro.rotation.x = PI / 2; c.add(ro); }
    { const n = 12, geo = new T.ConeGeometry(1.75, .55, n, 1, true).toNonIndexed(), col = [], a = new T.Color('#e2574c'), b = new T.Color('#fff8ec'), P = geo.attributes.position; for (let i = 0; i < P.count; i += 3) { const u = (atan2(P.getZ(i) + P.getZ(i + 1) + P.getZ(i + 2), P.getX(i) + P.getX(i + 1) + P.getX(i + 2)) / (2 * PI) + 1) % 1, q = Math.floor(u * n) % 2 ? a : b; for (let j = 0; j < 3; j++) col.push(q.r, q.g, q.b); } geo.setAttribute('color', new T.Float32BufferAttribute(col, 3)); c.add(pose(new T.Mesh(geo, new T.MeshLambertMaterial({ vertexColors: true, side: T.DoubleSide })), .55, 2.75, 0)); }
    { const k = glace(2.4); k.position.set(-.35, 1.13, 0); c.add(k); }      /* the sign: a big ice cream on the cart */
    g.add(c); G.glace = glace(1.9); g.add(G.glace); G.gouttes = [0, 1, 2].map(() => { const m = new T.Mesh(new T.SphereGeometry(.035, 6, 5), mat('#ff9fbd')); g.add(m); return m; });
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, u = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(u) * r2, cos(u) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5200' })); g.add(G.etoile); }
  function montrer() { if (!G) return; const S = o.S(), su = o.su(M.fait), porte = e && e.ph === 'porte', ou = porte ? G.chez : G.glacier; G.etoile.visible = !su; G.etoile.position.set(ou[0], S.haut(ou[0], ou[1]) + (porte ? 2.9 : 3.7), ou[1]); G.glace.visible = !!porte; G.gouttes.forEach(m => { m.visible = false; }); }
  const barre = () => { if (!e) return o.barre('', null); const X = M.textes; o.barre(e.ph === 'porte' ? X.barre : X.barreGlacier, e.ph === 'porte' && niv() >= 1 ? max(1, e.reste * 100) : null, ' %'); };
  const heures = () => (M.heures || [[13], [9, 13], [9, 13]])[niv()], round = Math.round, pct = r2 => ' ' + max(1, round(r2 * 100)) + ' %. ';
  // While one carries, the ground must say at a glance where the shade is: the sun stronger and warmer, the light of the sky weaker and bluer. Light only: nothing is drawn on the ground.
  const LU = { l: null, a: null, li: -1, ai: -1 }, CHAUD = new T.Color('#ffd08a'), FROID = new T.Color('#7f9fe6'), SOL = new T.Color('#55627e');
  function contraste(oui) { const sc = o.scene(); if (!LU.l || LU.l.parent !== sc) { LU.l = sc.children.find(x => x.isDirectionalLight); LU.a = sc.children.find(x => x.isHemisphereLight); LU.li = LU.ai = -1; } const l = LU.l, a = LU.a; if (!l || !a) return;
    if (oui) { if (l.intensity !== LU.li || a.intensity !== LU.ai) { l.intensity = LU.li = l.intensity * 1.45; l.color.lerp(CHAUD, .55); a.intensity = LU.ai = a.intensity * .55; a.color.lerp(FROID, .6); a.groundColor.lerp(SOL, .6); } }      /* the game sets its light again with the hour: seen by the strength, and put back */
    else if (LU.li >= 0) { LU.li = LU.ai = -1; o.heure(o.heureLa()); } }
  const enChemin = () => !!e && (e.ph === 'porte' || e.ph === 'libre');
  function prendre() { const n = niv(), H = heures(); if (!e) e = { fautes: 0, tour: 0, restes: [], pari: null }; e.ph = 'porte'; e.reste = 1; e.soleil = false; e.auSoleil = 0; e.tOmbre = 0; e.ditCoule = e.ditTient = false; e.h = H[min(e.tour, H.length - 1)]; o.heure(e.h); o.son('juste'); dit(e.tour ? (n === 2 ? 'prise13b' : 'prise13') : n === 0 ? 'prise0' : 'prise', 7500); montrer(); barre(); }
  function suite() { if (!e || e.ph !== 'pari') return; o.fermer(); e.ph = 'voile'; o.voile(M.textes.plusTard, () => { if (!e) return; e.tour = 1; e.h = heures()[1]; o.heure(e.h); e.ph = 'libre'; montrer(); barre(); }); }
  function livrer() { const n = niv(), X = M.textes, H = heures(); o.son('fete'); if (D && D.p && D.p.geste) D.p.geste('Cheering'); e.restes[e.tour] = e.reste; G.glace.visible = false;
    if (e.tour + 1 < H.length) { e.ph = 'pari'; montrer(); o.barre('', null);
      if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci + ' ' + X.mesure9 + pct(e.reste) + X.pari, suite: [[X.pariMeme, () => { if (e) e.pari = 'meme'; suite(); }], [X.pariAilleurs, () => { if (e) e.pari = 'ailleurs'; suite(); }]] });
      else o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci + ' ' + X.merci1, suite: [[X.oui, suite]] }); return; }
    finir(); }
  function finir() { const n = niv(), X = M.textes, R = e.restes, der = R[R.length - 1]; let texte = X.merci + ' ';
    if (n === 0) texte += (der > .6 ? X.resteBeaucoup : X.restePeu) + ' ' + X.regle;
    else if (n === 1) texte += X.fin1 + ' ' + X.regle;
    else texte += X.mesure9 + pct(R[0]) + X.mesure13 + pct(R[1]) + (e.pari === 'ailleurs' ? ' ' + X.pariJuste : e.pari ? ' ' + X.pariFaux : '');
    G.fautes = e.fautes; G.restes = R.slice(); G.pari = e.pari; e = null; contraste(false); o.barre('', null); o.gagner(M.fait); montrer(); if (D && D.p && D.p.geste) D.p.geste('Waving'); if (n === 2) deuxCartes(o, M, texte, X.tourne.trim() + ' ' + X.cadran); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.n !== n) { G.n = n; if (e) { e = null; o.barre('', null); } montrer(); }
    if (e && hypot(p.x - G.glacier[0], p.z - G.glacier[1]) > 160) { e = null; contraste(false); o.barre('', null); montrer(); return; }      /* gone far away: the mission waits at the cart, from its beginning */
    if (e && e.ph !== 'voile' && abs(o.heureLa() - e.h) > .02) o.heure(e.h);
    contraste(enChemin()); if (e && e.ph === 'porte') e.porte = (e.porte || 0) + dt; else if (e) e.porte = 0;      /* the hour is held: the shade one has looked at stays where it is */
    if (occupe) return;
    if (!e) { if (!su && pres(G.glacier, 2.1)) prendre(); return; }
    if (e.ph === 'pari') return suite();      /* the card was closed without an answer: one goes on, with no bet */
    if (e.ph === 'libre') { if (pres(G.glacier, 2.1)) prendre(); return; }
    if (e.ph !== 'porte') return;
    e.tic = (e.tic || 0) - dt; if (e.tic <= 0) { e.tic = .12; e.soleil = auSoleil(p.x, p.z); }
    e.reste -= dt / (e.soleil ? SOLEIL : hypot(p.x - G.glacier[0], p.z - G.glacier[1]) < ABRI ? 1e9 : OMBRE); if (e.soleil) e.auSoleil += dt;
    if (e.soleil && e.auSoleil > .7 && !e.ditCoule) { e.ditCoule = true; dit(n === 0 ? 'coule0' : 'coule', 5000); } if (!e.soleil && e.ditCoule && !e.ditTient && n < 2 && e.reste > .08) { e.tOmbre += dt; if (e.tOmbre > 1.2) { e.ditTient = true; dit('tient', 4500); } }
    // the ice cream, beside the child, as big as what is left ; drops fall from it in the sun
    { const c = o.cap(), y = o.S().haut(p.x, p.z, p.y), k = .3 + .7 * max(0, e.reste), bx = p.x + cos(c) * .42 + sin(c) * .18, bz = p.z - sin(c) * .42 + cos(c) * .18; G.glace.position.set(bx, y + .9 + sin(t * 5) * .012, bz); G.glace.boule.scale.setScalar(k); G.gouttes.forEach((m, i) => { const u = (t * 1.6 + i / 3) % 1; m.visible = e.soleil; m.position.set(bx + (i - 1) * .05, y + 1.4 - u * 1.35, bz); }); }
    barre();
    if (e.reste <= 0) { e.fautes++; e.ph = 'libre'; o.son('non'); dit(n === 0 ? 'fondue0' : 'fondue', 8000); montrer(); barre(); return; }
    if (pres(G.chez, 2.7)) livrer(); }
  return {
    get actif() { return !!e; }, tient: false, get allure() { return e && e.ph === 'porte' ? ALLURE : 0; }, bouton: () => null,
    get seul() { return enChemin(); }, get fige() { return !!e && e.ph !== 'voile'; }, get vide() { return enChemin() ? (e.ph === 'porte' && e.porte < 1 ? 60 : 16) : 0; },      /* while one carries, and while one goes back for another: no other button, the hour stands still, and the passers-by of the lane go and walk elsewhere (all of them when the ice cream is taken, then those who come near) */
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; liste = null; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const a = metres(M.glacier[0], M.glacier[1]), b = metres(M.chez[0], M.chez[1]); G = { glacier: a, chez: b, cap: atan2(b[0] - a[0], b[1] - a[1]) }; dessiner(); if (o.place) o.place({ x: a[0], z: a[1], r: 6 }); montrer(); return D = { nom: M.qui, x: b[0], z: b[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche() {}, bouton: () => null,
    parler() { if (!M) return; if (e && e.ph === 'porte') return livrer(); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : e ? 'encore' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait)) return null; const q = e && e.ph === 'porte' ? G.chez : G.glacier; return { x: q[0], z: q[1], id: M.fait }; },
    voir: (x, z) => !!G && !auSoleil(x, z),      // is this place of the ground in the shade, now ? (what one sees on the ground: for the robot)
    etat() { if (!M || !G) return null; return { sorte: 'ombre', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: niv(), reste: e ? e.reste : null, soleil: !!(e && e.soleil), tour: e ? e.tour : 0, heure: e ? e.h : null, heures: heures(), restes: e ? e.restes : G.restes || [], fautes: e ? e.fautes : G.fautes || 0, pari: e ? e.pari : G.pari || null, glacier: G.glacier, chez: G.chez, fond: SOLEIL * ALLURE, auto: 99 }; },      /* fond: the metres of sun that melt a whole ice cream, at the pace of whoever carries it */
    fin() { if (e) { e = null; contraste(false); o.barre('', null); montrer(); } }
  };
}

/* ---- « heures » (Oslo): the same quay, the same clock, in December and in June. One stands at a clock and makes the day run with the stick (up: forward, down: back) ; the sky follows, and a lamp drawn by the mission lights when the night falls and goes out when the day breaks.
 * One stops the day when the lamp has just lit (or gone out) and touches the one button. Too early, or long after: a word says so, and one goes on, or comes back. Nothing to answer: whoever watches the light finds the hour.
 *   m: { sorte: 'heures', qui, nom, fait, ou: [lat, lon] the clock, vers: [lat, lon] what one faces, saisons: { decembre: [sunrise, sunset], juin: [sunrise, sunset] } in hours of the clock, textes }
 * At 5: December, the hour the lamp lights. At 8: December, then June (one who stops at December's hour is told it is still broad day). At 11: the whole day of each season, from the lamp going out to its lighting, and a bet on June's length in between.
 * The light: the hours between sunrise and sunset are spread over the game's own day (heure.js), the rest is its night ; in June the night stays blue, as a dusk. */
const FENETRE = 2.2;      // hours of the clock during which « it has just lit » is true
function sorteHeures(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 7000) => { const x = M.textes[k]; if (x) o.dire(x, ms); };
  const ETAPES = [[['decembre', 'coucher']], [['decembre', 'coucher'], ['juin', 'coucher']], [['decembre', 'lever'], ['decembre', 'coucher'], ['juin', 'lever'], ['juin', 'coucher']]];
  const etape = () => ETAPES[niv()][e.i], allumee = (s, c) => { const [a, b] = M.saisons[s]; return c < a || c >= b; };
  function lumiere(s, c) { const [a, b] = M.saisons[s], juin = s === 'juin', tw = juin ? 1.5 : 1.1; if (c < a - tw) return juin ? 5.6 : 0; if (c < a) return (juin ? 5.6 : 5) + (c - a + tw) / tw * (juin ? 1.3 : 1.9); if (c <= b) return 6.9 + (c - a) / (b - a) * 11.7; if (c < b + tw) return 18.6 + (c - b) / tw * (juin ? 2 : 2.9); return juin ? 20.6 : 22.5; }
  const mat = (c, em) => new T.MeshLambertMaterial({ color: c, emissive: em || '#000000' });
  function dessiner() { const S = o.S(), [x, z] = G.ou, y = S.haut(x, z), u = G.u, n = [-u[1], u[0]];
    const d = new T.Mesh(new T.CircleGeometry(.62, 24), new T.MeshBasicMaterial({ color: '#ffc93c', transparent: true, opacity: .85, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -4 })); d.rotation.x = -PI / 2; d.position.set(x, y + .04, z); d.renderOrder = 3; g.add(d); G.marque = d;
    const lx = x + u[0] * 4.2 + n[0] * .8, lz = z + u[1] * 4.2 + n[1] * .8, ly = S.haut(lx, lz), po = new T.Mesh(new T.CylinderGeometry(.055, .075, 2.1, 8), mat('#1f4a3a')), so = new T.Mesh(new T.CylinderGeometry(.16, .2, .14, 10), mat('#1f4a3a')), bo = new T.Mesh(new T.SphereGeometry(.21, 14, 10), mat('#efe9d8'));
    po.position.set(lx, ly + 1.05, lz); so.position.set(lx, ly + .07, lz); bo.position.set(lx, ly + 2.28, lz); po.castShadow = true; g.add(po, so, bo); G.boule = bo;
    const c = document.createElement('canvas'); c.width = c.height = 64; const k = c.getContext('2d'), gr = k.createRadialGradient(32, 32, 2, 32, 32, 32); gr.addColorStop(0, 'rgba(255,225,140,.95)'); gr.addColorStop(.35, 'rgba(255,205,100,.45)'); gr.addColorStop(1, 'rgba(255,200,90,0)'); k.fillStyle = gr; k.fillRect(0, 0, 64, 64);
    G.halo = new T.Sprite(new T.SpriteMaterial({ map: new T.CanvasTexture(c), transparent: true, depthWrite: false, blending: T.AdditiveBlending, fog: false })); G.halo.scale.setScalar(2.1); G.halo.position.copy(bo.position); g.add(G.halo);
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, mat('#ffc93c', '#7a5200')); G.etoile.position.set(x, y + 2.7, z); g.add(G.etoile); }
  function montrer() { if (!G) return; const su = o.su(M.fait), on = e ? allumee(etape()[0], e.c) : o.heureLa() < 6.6 || o.heureLa() > 18.8; G.etoile.visible = !su && !e; G.marque.visible = !su; G.halo.visible = on; G.boule.material.emissive.set(on ? '#ffc94d' : '#000000'); G.boule.material.emissiveIntensity = on ? 1.5 : 0; }
  const heure = c => { const h = Math.floor(c + 1e-6), m2 = Math.floor((c - h) * 12 + 1e-6) * 5; return (h % 24) + ':' + String(m2).padStart(2, '0'); };
  const barre = () => { if (!e) return o.barre('', null); o.barre(M.textes[etape()[0] === 'juin' ? 'barreJuin' : 'barreDec'], heure(e.c)); };
  const poser = () => { const l = lumiere(etape()[0], e.c); if (abs(o.heureLa() - l) > .015) o.heure(l); };
  function debut(mot) { const [s, but] = etape(); if (but === 'lever' || niv() < 2) e.c = but === 'lever' ? 0 : 12; e.az = 0; poser(); montrer(); barre(); if (mot) dit(mot, 9000); }
  function commencer() { e = { i: 0, c: 12, az: 0, fautes: 0, pari: null, h0: o.heureLa(), ph: 'horloge' }; o.arret(); o.son('juste'); o.tete.set(atan2(G.u[0], -G.u[1]), -.03); debut(niv() === 0 ? 'prise0' : niv() === 1 ? 'prise' : 'prise2'); }
  function rendre() { if (e && e.h0 !== undefined) o.heure(e.h0); e = null; o.barre('', null); montrer(); }      /* the city gets back the hour it had */
  function stop() { if (!e || e.ph !== 'horloge') return; const [s, but] = etape(), [a, b] = M.saisons[s], T0 = but === 'lever' ? a : b, X = M.textes, n = niv();
    if (e.c < T0) { e.fautes++; o.son('non'); return dit(but === 'coucher' && s === 'juin' && e.c >= M.saisons.decembre[1] ? 'commeDec' : but === 'coucher' ? 'tropTotAllume' : 'tropTotEteint', 7000); }
    if (e.c > T0 + FENETRE) { e.fautes++; o.son('non'); return dit(but === 'coucher' ? 'tropTardAllume' : 'tropTardEteint', 7500); }
    o.son('fete'); e.i++; const suite = ETAPES[n][e.i];
    if (!suite) return finir();
    if (suite[0] === s) { debut(); return dit(s === 'juin' ? 'leveJuin' : 'leveDec', 9000); }      /* at 11: the day has broken, one goes on to the evening */
    e.ph = 'carte'; o.barre('', null); const va = () => { o.fermer(); if (!e || e.ph !== 'carte') return; e.ph = 'voile'; o.voile(X.plusTard, () => { if (!e) return; e.ph = 'horloge'; debut(n === 2 ? 'priseJuin2' : 'priseJuin'); }); }; e.va = va;
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci2, suite: [6, 12, 19].map(p => [X['p' + p], () => { if (e) e.pari = p; va(); }]) }); else o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui, va]] }); }
  function finir() { const n = niv(), X = M.textes, p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.fin2 + (p === 19 ? ' ' + X.pariJuste : p ? ' ' + X.pariFaux : '');
    G.fautes = e.fautes; G.pari = p; rendre(); o.gagner(M.fait); montrer(); if (D && D.p && D.p.geste) D.p.geste('Cheering'); if (n === 2) deuxCartes(o, M, texte, X.penche + ' ' + X.chezToi); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.n !== n) { G.n = n; if (e) rendre(); montrer(); }
    if (!e) { const loin = hypot(p.x - G.ou[0], p.z - G.ou[1]); if (G.quitte && loin > 2.2) G.quitte = false; if (!occupe && !su && !G.quitte && loin < 1.1) commencer(); else if ((G.tic = (G.tic || 0) - dt) < 0) { G.tic = 1; montrer(); } return; }
    if (e.ph === 'carte' && !occupe) return e.va();      /* the card was closed without an answer: one goes on, with no bet */
    if (e.ph !== 'horloge') return; p.x = G.ou[0]; p.z = G.ou[1]; if (occupe) return;
    if (abs(e.az) > .2) { const avant = allumee(etape()[0], e.c); e.c = max(0, min(23.95, e.c + e.az * dt * (n === 0 ? .7 : 1.1))); if (allumee(etape()[0], e.c) !== avant) { o.son('juste'); dit(avant ? 'seteint' : 'sallume', 3500); } barre(); }
    poser(); montrer(); }
  return {
    get actif() { return !!e; }, get tient() { return !!e && e.ph === 'horloge'; }, allure: 0, get fige() { return !!e; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); if (e) rendre(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const a = metres(M.ou[0], M.ou[1]), b = metres(M.vers[0], M.vers[1]), l = hypot(b[0] - a[0], b[1] - a[1]) || 1, u = [(b[0] - a[0]) / l, (b[1] - a[1]) / l]; G = { ou: a, u, chez: [a[0] + u[0] * 1.8 - u[1] * 3.2, a[1] + u[1] * 1.8 + u[0] * 3.2] }; dessiner(); if (o.place) o.place({ x: a[0], z: a[1], r: 7 }); montrer(); return D = { nom: M.qui, x: G.chez[0], z: G.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az) { if (e) e.az = az; }, bouton() { if (!e || e.ph !== 'horloge') return null; return { t: M.textes[etape()[1] === 'lever' ? 'bEteint' : 'bAllume'], f: stop }; },
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || e) return null; return { x: G.ou[0], z: G.ou[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const s = e ? etape() : null; return { sorte: 'heures', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: niv(), i: e ? e.i : -1, etapes: ETAPES[niv()], saison: s ? s[0] : null, but: s ? s[1] : null, c: e ? e.c : null, lampe: e ? allumee(s[0], e.c) : null, lumiere: o.heureLa(), fautes: e ? e.fautes : G.fautes || 0, pari: e ? e.pari : G.pari || null, ou: G.ou, chez: G.chez, fenetre: FENETRE, saisons: M.saisons, auto: 99 }; },
    fin() { if (e) { rendre(); G.quitte = true; } }      /* left by the cross: one steps away before the clock takes one again */
  };
}

// the end at 11 is long for a phone: what was found first, then what it means, on a second card
const deuxCartes = (o, M, t1, t2) => o.carte({ nom: M.nom, portrait: M.qui, texte: t1, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: t2, suite: [['Continuer', o.fermer]] })]] });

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
  function envoyer(R, sc, d) { const src = (niv() === 2 ? G.sources2 : G.sources)[d > 0 ? 1 : 0], p = o.pos, vue = e && e.ph !== 'libre' && e.ph !== 'pari' ? o.tete.get() : null;
    // a car may be taken when it is put away, or far, or (while one sees through the child's eyes) out of sight: more than 22 m away and well outside what the eyes see. One's own cars come back once they have passed the crossing: without them the street runs out of cars at the red light, 55 m further.
    const hors = a => { if (vue === null) return false; const dx = a.x - p.x, dz = a.z - p.z, l = hypot(dx, dz); return l > 22 && (sin(vue) * dx - cos(vue) * dz) / l < .15; }, passe = a => !a.mien || a.r === a.mien.R && a.d === a.mien.d && (a.s - G.ile.s) * a.d > 35;
    const libres = o.autos().filter(a => !a.bus && (!a.mien && (a.r < 0 || hypot(a.x - p.x, a.z - p.z) > 85) || passe(a) && hors(a))); if (!libres.length) return false;
    libres.sort((a, b) => (a.r < 0 ? -1 : 0) - (b.r < 0 ? -1 : 0) || hypot(b.x - p.x, b.z - p.z) - hypot(a.x - p.x, a.z - p.z)); const a = libres[0], [r0, d0] = src.route[0], q = pointDe(o.rues()[r0], src.s); if (o.autos().some(b => b.r === r0 && b.d === d0 && abs(b.s - src.s) < 10)) return false;      /* never two cars sent into the same place: they would wait for each other there, and the street would fill by fits and starts */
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
    G = { R, dN, ile, droit, am, chez, sources: [source(R, m.s, -1), source(R, m.s, 1)], sources2: [1, -1].map(k => ({ route: [[R, -k]], s: max(2, min(longueur(r) - 2, m.s + k * AMONT)) })),      /* at 11 the cars come by a clock: they start on the street itself, after the lights of its ends, which would hold them back by fits and starts */ h: S.haut(c[0], c[1]) };
    // the places where one waits. vers: where one walks next ; voies: the lanes one is about to cross, each with the side its cars come from
    const L = (x, vers, voies, s, sur) => ({ x, vers, voies: voies.map(d => ({ d, am: am(d) })), regards: voies.length > 1 ? voies.map(am) : [am(voies[0]), am(-voies[0])], s, sur: !!sur });      /* regards: where one must have looked before the step: each lane's side, and the other way when there is one lane only */
    G.aller = [L(ile.a, ile.c, [dN], ile.s), L(ile.c, ile.b, [-dN], ile.s, true)]; G.retour = [L(ile.b, ile.c, [-dN], ile.s), L(ile.c, ile.a, [dN], ile.s, true)]; G.direct = [L(droit.a, droit.b, [dN, -dN], droit.s)]; G.directRetour = [L(droit.b, droit.a, [-dN, dN], droit.s)];
    const y = G.h; // the island: a pale slab and two posts
    { const w = 1.6, l = 5.2, b = new T.Mesh(new T.BoxGeometry(l, .16, w), new T.MeshLambertMaterial({ color: '#d9d4c7' })); b.position.set(ile.c[0], y + .08, ile.c[1]); b.rotation.y = -atan2(ile.tg[1], ile.tg[0]); g.add(b);
      for (const u of [-1, 1]) { const po = new T.Mesh(new T.CylinderGeometry(.15, .18, .44, 10), new T.MeshLambertMaterial({ color: '#f7f5ee' })), ha = new T.Mesh(new T.SphereGeometry(.18, 10, 8), new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#8a6200' })); po.position.set(ile.c[0] + ile.tg[0] * u * 2.3, y + .38, ile.c[1] + ile.tg[1] * u * 2.3); ha.position.copy(po.position); ha.position.y += .29;      /* low posts: from the island one looks along the street, over them */ g.add(po, ha); } }
    const face = q => atan2(-(q.vers[1] - q.x[1]), q.vers[0] - q.x[0]) - PI / 2;      // the picture's top away from whoever stands there
    const marque = (q, haut = 0) => sol(pasDessin, 1.15, 1.15, q.x[0], q.x[1], S.haut(q.x[0], q.x[1]) + haut + .04, face(q));
    G.marques = [marque(G.aller[0]), marque(G.aller[1], .16), marque(G.retour[0]), marque(G.direct[0]), marque(G.directRetour[0])];
    // at 5: two eyes and an arrow on the road, in front of each place, towards the side the cars come from
    const fleche = (q, haut = 0) => { const a = q.voies[0].am, u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], d = hypot(u[0], u[1]) || 1, x = q.x[0] + u[0] / d * (q.sur ? 3.3 : 4.1), z = q.x[1] + u[1] / d * (q.sur ? 3.3 : 4.1); return sol(yeuxDessin, 3.3, 1.5, x, z, S.haut(x, z) + haut + .05, atan2(-a[1], a[0])); };
    G.fleches = [fleche(G.aller[0]), fleche(G.aller[1]), fleche(G.retour[0]), fleche(G.retour[1])];
    // the apple, and its star
    G.pomme = new T.Group(); { const f = new T.Mesh(new T.SphereGeometry(.17, 12, 10), new T.MeshLambertMaterial({ color: '#d8322b' })), q = new T.Mesh(new T.CylinderGeometry(.015, .02, .12, 5), new T.MeshLambertMaterial({ color: '#5a3a1a' })), fe = new T.Mesh(new T.SphereGeometry(.07, 6, 5), new T.MeshLambertMaterial({ color: '#4c9a3f' })); f.scale.y = .92; f.position.y = .17; q.position.y = .37; fe.position.set(.07, .38, 0); fe.scale.set(1.4, .4, .8); G.pomme.add(f, q, fe); } g.add(G.pomme);
    G.etoile = etoile(); g.add(G.etoile); G.place = { x: (ile.c[0] + droit.c[0]) / 2, z: (ile.c[1] + droit.c[1]) / 2, r: 17 }; if (o.place) o.place(G.place);      /* no parked car where one crosses: one must see, and be seen */
    return { nom: M.qui, x: chez[0], z: chez[1], sorte: 'faire' }; }
  const depart = () => niv() === 2 ? G.direct[0] : G.aller[0];
  function montrer() { if (!G) return; const n = niv(), su = o.su(M.fait), d = depart(), retour = e && e.retour, porte = e && e.porte; G.pomme.visible = !porte && !su && !retour; G.pomme.position.set(d.x[0] + G.ile.tg[0] * .75, o.S().haut(d.x[0], d.x[1]), d.x[1] + G.ile.tg[1] * .75);
    const ou = retour ? e.retourL[0].x : d.x; G.etoile.visible = !su && (!porte || retour); G.etoile.position.set(ou[0], o.S().haut(ou[0], ou[1]) + 2.6, ou[1]);
    G.fleches.forEach((f, i) => { f.visible = n === 0 && !su && i < 2; }); G.marques[2].visible = n >= 1; G.marques[3].visible = G.marques[4].visible = n === 2; }

  // ---- the crossing itself. e: { ph: 'regarde' | 'marche' | 'oups' | 'porte', l the list of places, i, vu: [seconds left for each lane], fixe, … }
  const lieu = () => e.l[e.i];
  function prendre(l, i) { const q = l[i]; if (o.place) o.place(G.place); e = { ...(e || {}), ditVide: false, ditAutre: false, aide: false, ph: 'regarde', l, i, vu: q.regards.map(() => 0), fixe: q.regards.map(() => 0), pret: false, depuis: 0 }; if (i === 0 && niv() === 2) { e.montre = 0; e.chemin = l === G.direct || l === G.directRetour ? 'droit' : 'ile'; }      /* at 11 the watch starts at the kerb of the way one takes */ o.arret(); o.pos.x = q.x[0]; o.pos.z = q.x[1]; o.tete.set(atan2(q.vers[0] - q.x[0], -(q.vers[1] - q.x[1])), -.13); }
  function commencer() { const n = niv(); e = { porte: true, fautes: 0, montre: null, temps: {}, pari: null, retourL: G.retour }; o.son('juste');
    if (n === 2) { e.ph = 'pari'; o.arret(); montrer(); barre(); const X = M.textes, parie = p => () => { o.fermer(); if (e && e.ph === 'pari') { e.pari = p; prendre(G.direct, 0); dit('prise2', 8000); montrer(); barre(); } }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.pariIle, parie('ile')], [X.pariDroit, parie('droit')]] }); return; }      /* at 11: a bet first, then the watch */
    prendre(G.aller, 0); dit(n === 0 ? 'prise0' : 'prise', 8000); montrer(); barre(); }
  const barre = () => { if (!e) return o.barre('', null); o.barre(M.textes[e.retour ? 'barreRetour' : 'barre'], e.montre === null || e.montre === undefined ? null : max(1, e.montre)); };
  const regardeVers = am => { const l = o.tete.get(), v = [sin(l), -cos(l)]; return Math.acos(max(-1, min(1, v[0] * am[0] + v[1] * am[1]))) < VOIT; };
  const cote = (q, am) => { const f = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]]; return -f[1] * am[0] + f[0] * am[1] > 0 ? 'droite' : 'gauche'; };      // seen by whoever faces the other pavement
  function clair(q, j) { const v = q.voies[j], u = avant(G.R, q.s, v.d); return u > (q.voies.length > 1 ? (j ? LIBRE2 : LIBRE) : LIBRE); }
  function va() { if (!e || e.ph !== 'regarde') return; const q = lieu(), vus = e.vu.map(v => v > 0), clairs = q.voies.map((v, j) => clair(q, j)), j = clairs.indexOf(false), nv = q.voies.length;
    if (j < 0 && vus.every(Boolean)) { e.ph = 'marche'; e.pas = 0; o.son('pas'); return; }
    e.fautes++; const k = j < 0 ? vus.indexOf(false) : j, c = cote(q, q.regards[k]);
    if (j < 0) { o.son('non'); dit(k >= nv ? 'autreCote' : c === 'droite' ? 'yeuxDroite' : 'yeuxGauche', 5000); return; }      /* the street is empty, but the eyes did not look, or looked one way only: the feet stay */
    e.ph = 'oups'; e.t = 0; e.voie = q.voies[k].d; e.klaxon = false; e.mot = (vus[k] ? 'encore' : 'tut') + (c === 'droite' ? 'Droite' : 'Gauche'); }
  const secondes = t => ' ' + max(1, round(t)) + ' s. ';
  function livrer() { const n = niv(), X = M.textes; o.son('fete'); if (D && D.p && D.p.geste) D.p.geste('Cheering'); e.porte = false;
    if (n === 1 && !e.retour) { e.retour = true; e.retourL = G.retour; e.ph = 'libre'; montrer(); barre(); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merciRetour, suite: [[X.ouiRetour, o.fermer]] }); return; }
    if (n === 2 && !e.retour) { const c = e.chemin; e.retour = true; e.retourL = c === 'droit' ? G.retour : G.directRetour; e.ph = 'libre'; montrer(); barre();      /* the watch is read ; the other way is offered for the way back, and may be refused */
      o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci2 + ' ' + X[c === 'droit' ? 'tDroit' : 'tIle'] + secondes(e.temps[c]) + X.proposer, suite: [[X.autreChemin, o.fermer], [X.assez, () => { o.fermer(); if (e) finir(); }]] }); return; }
    finir(); }
  function finir() { const n = niv(), X = M.textes, T2 = e.temps, f = e.fautes, pari = e.pari; let texte = X[n === 1 ? 'fin1' : 'fin0'];
    if (n === 2) { const deux = T2.droit !== undefined && T2.ile !== undefined, gagne = deux ? (T2.ile <= T2.droit ? 'ile' : 'droit') : null;
      texte = (e.retour && deux ? X.signe + ' ' : '') + (T2.droit !== undefined ? X.tDroit + secondes(T2.droit) : '') + (T2.ile !== undefined ? X.tIle + secondes(T2.ile) : '') + (deux ? X[gagne === 'ile' ? 'fin2ile' : 'fin2droit'] + (pari === gagne ? ' ' + X.pariJuste : pari && gagne === 'ile' ? ' ' + X.pariFaux : '') : X.fin2un); }
    if (n < 2) texte += ' ' + X[n === 0 ? 'chezToi0' : 'chezToi']; G.fautes = f; G.temps = { ...T2 }; G.pari = pari; e = null; o.barre('', null); o.gagner(M.fait); montrer(); if (D && D.p && D.p.geste) D.p.geste('Waving'); if (n === 2) deuxCartes(o, M, texte, X.chezToi); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }

  function tempsTraverser(dt, occupe) { const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5; tenirLaRoute();
    const d0 = depart(), loin = hypot(p.x - G.ile.c[0], p.z - G.ile.c[1]); if (loin > 120) { if (e && e.ph !== 'libre') { e = null; o.barre('', null); montrer(); } return; }
    // the traffic of the street. As long as nobody has looked towards a lane, its cars keep coming ; looked at, the last ones pass and the lane empties. At 11 the cars come by the clock, whoever looks.
    if (!su || e) { const LR = longueur(o.rues()[G.R]); for (const a of o.autos()) if (!a.mien && !a.bus && a.r === G.R && (a.d > 0 ? a.s < 8 : a.s > LR - 8)) { a.r = -1; a.o.visible = false; } }      /* the street of the crossing takes only the cars the mission sends: a city car that turns into it, 55 m away or more, is put away at the corner, or the street would never be the one the child has looked at */
    // at 11, one clock of 64 s for both lanes: one lane is empty nine seconds in every sixteen, the other is taken during those nine seconds three times out of four, and both are empty together only once in the 64, for nine seconds: by the island two short waits, straight across one rare one (a car sent 53 m away is at the crossing 6 s later, and its lane counts as taken all that time). Whoever looks or not.
    if ((!su || e) && n === 2) { const avantH = G.h2 === undefined ? -1 : G.h2; G.h2 = (avantH < 0 ? 0 : avantH + dt); const HEURES = [[0, 16, 32, 48], [1.5, 6.5, 17.5, 22.5, 33.5, 38.5]]      /* measured on London's street: the first lane is taken from 6 to 10.5 s after each of its cars is sent, the second from 8 to 20 s after the first car of each pair */, marche = e && (e.ph === 'marche' || e.ph === 'oups'); for (const j of [0, 1]) for (const h of HEURES[j]) { const k0 = Math.floor((avantH - h) / 64), k1 = Math.floor((G.h2 - h) / 64); if ((k1 > k0 || avantH < 0 && h === 0) && !marche) envoyer(G.R, G.ile.s, j ? 1 : -1); } }      /* nobody is sent while the child walks across */
    if (!su || e) for (const j of [0, 1]) { const d = j ? 1 : -1; let veut = 'peu'; if (n === 2) veut = 'horloge'; else if (e && e.ph === 'regarde') { const k = lieu().voies.findIndex(v => v.d === d); if (k >= 0) veut = e.vu[k] > 0 ? 'rien' : 'flot'; else if (n === 0) veut = 'rien'; }      /* at 5, on the island, no car is sent into the lane one has just left: it would pass at arm's length, behind the child */ else if (e && (e.ph === 'marche' || e.ph === 'oups')) veut = 'rien'; else if (!e && hypot(p.x - d0.x[0], p.z - d0.x[1]) < 28 && d === d0.voies[0].d) veut = 'flot';
      G.tic = G.tic || [1, 3]; G.tic[j] -= dt; if (G.tic[j] > 0 || veut === 'rien') { if (veut === 'rien') G.tic[j] = max(G.tic[j], .6); continue; }
      if (n === 2) continue;
      if (envoyer(G.R, G.ile.s, d)) G.tic[j] = veut === 'flot' ? 4.1 : 8 + random() * 6; else G.tic[j] = 1; }
    if (occupe) return;
    if (!e) { if (!su && hypot(p.x - d0.x[0], p.z - d0.x[1]) < 1.6) commencer(); return; }
    if (e.ph === 'pari') { prendre(G.direct, 0); dit('prise2', 8000); montrer(); barre(); return; }      /* the card of the bet was closed without a bet: one goes on, with no bet */
    if (e.montre !== null && e.montre !== undefined && e.ph !== 'libre') { e.montre += dt; barre(); }
    if (e.ph === 'libre') {      // free feet: towards the one who waits, back to the gold steps one has left, or (at 8) to the gold steps of the way back
      const sur = q => hypot(p.x - q.x[0], p.z - q.x[1]) < 1.6;
      if (e.retour) { if (sur(e.retourL[0])) { prendre(e.retourL, 0); dit('retour', 6500); barre(); } return; }
      if (e.traverse) { if (hypot(p.x - G.chez[0], p.z - G.chez[1]) < 3.1) livrer(); return; }
      if (sur(G.aller[0])) { prendre(G.aller, 0); barre(); } else if (n === 2 && sur(G.direct[0])) { prendre(G.direct, 0); barre(); }
      return; }
    const q = lieu();
    if (e.ph === 'regarde') { p.x = q.x[0]; p.z = q.x[1]; e.depuis += dt; q.regards.forEach((am, j) => { if (regardeVers(am)) { e.fixe[j] += dt; if (e.fixe[j] > .35) e.vu[j] = n === 0 ? 8 : 6; } else { e.fixe[j] = 0; e.vu[j] = max(0, e.vu[j] - dt); } });
      if (n === 0 && !e.ditAutre && !e.vu.every(v => v > 0) && q.voies.every((v, j) => e.vu[j] > 0 && clair(q, j))) { e.autre = (e.autre || 0) + dt; if (e.autre > 2.2) { e.ditAutre = true; dit('autreCote', 4500); } } else e.autre = 0;      /* at 5: the cars' side is looked at and empty, the other way not yet: a voice asks for it, once */
      if (n === 0 && !e.ditVide && e.vu.every(v => v > 0) && q.voies.every((v, j) => clair(q, j))) { e.vide = (e.vide || 0) + dt; if (e.vide > 2.5) { e.ditVide = true; dit('vasY', 4500); } } else e.vide = 0;      /* at 5: the street is empty and one still waits: a voice says so, once */
      if (e.depuis > 9 && !e.aide && e.vu.every(v => v <= 0)) { e.aide = true; dit(cote(q, q.voies[0].am) === 'droite' ? 'yeuxDroite' : 'yeuxGauche', 5500); } return; }
    if (e.ph === 'marche') { const dx = q.vers[0] - p.x, dz = q.vers[1] - p.z, d = hypot(dx, dz), a = VITE * dt; e.pas += dt; if (e.pas > .45) { e.pas = 0; o.son('pas'); }
      if (d <= a) { p.x = q.vers[0]; p.z = q.vers[1]; if (e.i + 1 < e.l.length) { prendre(e.l, e.i + 1); if (!e.ditIle) { e.ditIle = true; dit(e.retour ? 'ileRetour' : 'ile', 6500); } } else { if (e.montre !== null && e.montre !== undefined) { e.temps[e.chemin] = e.montre; e.montre = null; } if (e.retour) finir(); else { e.ph = 'libre'; e.traverse = true; barre(); o.tete.set(atan2(G.chez[0] - p.x, -(G.chez[1] - p.z)), -.05); dit('arrive', 5000); } } }
      else { p.x += dx / d * a; p.z += dz / d * a; } return; }
    if (e.ph === 'oups') { e.t += dt; const u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], L = hypot(u[0], u[1]) || 1, k = e.t < .45 ? e.t / .45 : e.t < 1.5 ? 1 : max(0, 1 - (e.t - 1.5) / .4), av = q.sur ? (n === 0 ? .3 : .45) : n === 0 ? .8 : 1.25; p.x = q.x[0] + u[0] / L * av * k; p.z = q.x[1] + u[1] / L * av * k;
      if (!e.klaxon && e.t > .3) { e.klaxon = true; o.son('klaxon'); dit(e.mot, 6500); }
      if (e.t > .3 && e.t < 1.5) { const v = q.voies.find(v => v.d === e.voie), but = atan2(v.am[0], -v.am[1]), l = o.tete.get(); o.tete.set(l + atan2(sin(but - l), cos(but - l)) * min(1, dt * 5)); }      /* the head turns to the horn: one sees the car that has stopped, and where it came from */
      for (const a of o.autos()) if (a.r === G.R && a.d === e.voie) { const w = (q.s - a.s) * a.d; const loin = n === 0 ? (q.sur ? 9 : 6) : 0; if (w > loin - 1 && w < 45) { a.v = loin ? min(a.v, Math.sqrt(2 * 9 * max(0, w - loin))) : max(0, a.v - 16 * dt); a.k = 5; a.attend = 1; } }      /* the driver has seen the foot: the car stops. At 5 it stops six metres before the child, nine from the island where the lane is nearer (a car already nearer goes by, in its lane): a car that fills the eyes is too much for a small one */
      if (e.t >= 1.5) { const but = atan2(u[0], -u[1]), l = o.tete.get(); o.tete.set(e.t > 1.9 ? but : l + atan2(sin(but - l), cos(but - l)) * min(1, dt * 9)); }      /* and the head comes back to the front: the horn showed where they come from, the look that counts is the one the child makes */
      if (e.t > 1.9) { e.ph = 'regarde'; e.vu = e.vu.map(() => 0); e.fixe = e.fixe.map(() => 0); e.depuis = 0; p.x = q.x[0]; p.z = q.x[1]; } } }

  const traverser = {
    get actif() { return !!e; }, get tient() { return !!e && e.ph !== 'libre'; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...MOTS, ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M || M.sorte !== 'traverser') { M = null; return null; } g = new T.Group(); o.scene().add(g); const d = ouvrirTraverser(metres); if (!d) { g.removeFromParent(); M = g = null; return null; } montrer(); return D = d; },
    qui(d) { D = d; },      // the one who asks, once he stands in the street (his model comes later: d.p)
    parler() { if (!M) return; if (e && e.porte && e.traverse) return livrer(); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : e && e.retour ? (niv() === 2 ? 'retour2' : 'merciRetour') : e && e.porte ? 'parIle' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps(dt, occupe) { if (M && G) { const a = e && e.ph, n = niv(); if (G.n !== n) { G.n = n; if (e) { e = null; o.barre('', null); } montrer(); } tempsTraverser(dt, occupe); if ((e && e.ph) !== a) montrer(); } },
    manche(az) { if (!e) return; const haut = az > .55, bas = az < -.55; if (haut && !e.pret) va(); e.pret = haut; if (bas && e.ph === 'regarde' && !lieu().sur && e.depuis > .6) { const q = lieu(), u = [q.vers[0] - q.x[0], q.vers[1] - q.x[1]], L = hypot(u[0], u[1]) || 1; o.pos.x = q.x[0] - u[0] / L * 2.4; o.pos.z = q.x[1] - u[1] / L * 2.4; e.ph = 'libre'; e.montre = null; barre(); } },
    bouton() { return e && e.ph === 'regarde' ? { t: 'Je traverse', f: va } : null; },
    mission() { if (!M || !G || o.su(M.fait)) return null; const d = e && e.retour ? e.retourL[0] : depart(); return { x: d.x[0], z: d.x[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const q = e && e.l ? lieu() : null, p = o.pos; let pres2 = 99; for (const a of o.autos()) if (a.r >= 0 && a.o.visible) pres2 = min(pres2, hypot(a.x - p.x, a.z - p.z));
      return { ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', i: e ? e.i : -1, niveau: niv(), porte: !!(e && e.porte), retour: !!(e && e.retour), fautes: e ? e.fautes : G.fautes || 0, montre: e && e.montre !== undefined ? e.montre : null, temps: e ? e.temps : G.temps || {}, pari: e ? e.pari : G.pari || null, chemin: e ? e.chemin || null : null, vu: e && e.vu ? e.vu.map(v => v > 0) : [], clair: q ? q.voies.map((v, j) => clair(q, j)) : [], avant: q ? q.voies.map(v => round(avant(G.R, q.s, v.d))) : [],
        lieu: q ? { x: q.x, vers: q.vers, voies: q.voies.map(v => ({ d: v.d, am: v.am, cote: cote(q, v.am) })), regards: q.regards.map((am, k) => ({ am, cote: cote(q, am), voie: k < q.voies.length })) } : null, depart: depart().x, autre: niv() === 2 ? G.aller[0].x : null, retourDe: (e && e.retourL || G.retour)[0].x, chez: G.chez, auto: +pres2.toFixed(2), dN: G.dN, rue: G.R, larg: [G.ile.wa, G.ile.wb] }; },
    arreter() { if (e) { e = null; o.barre('', null); montrer(); } }
  };
  // one kind of mission at a time: the city's file says which (« sorte »)
  const sortes = { traverser, ombre: sorteOmbre(o), heures: sorteHeures(o), cadre: sorteCadre(o), ...sortes2(o, { deuxCartes }) }; let K = traverser;
  return { get actif() { return K.actif; }, get tient() { return K.tient; }, get allure() { return K.allure || 0; }, get seul() { return !!(K.tient || K.seul); }, get fige() { return !!K.fige; }, get vide() { return K.tient ? K.videTenu || 3.2 : K.vide || 0; }, ouvrir(m, metres) { for (const k in sortes) sortes[k].ouvrir(null); K = m && sortes[m.sorte] || traverser; return m && sortes[m.sorte] ? K.ouvrir(m, metres) : null; },
    qui: d => K.qui(d), parler: () => K.parler(), temps: (dt, occupe) => K.temps(dt, occupe), manche: (az, ax) => K.manche(az, ax), bouton: () => K.bouton(), mission: () => K.mission(), etat: () => K.etat(), arreter: () => (K.fin || K.arreter)(), voir: (x, z) => K.voir ? K.voir(x, z) : null };
}
