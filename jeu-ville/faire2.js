/* More missions one DOES (GR74, second part): the kinds of the other cities. Same contract as the kinds of faire.js (see its header): a city gives data only, in villes/ID.js (« faire »).
 *   export sortes2(o, aide) → { arche, … } ; aide: { deuxCartes } from faire.js
 *
 * ---- « arche » (Rome): an arch of wedge stones on its wooden frame. One carries the stone one has chosen to the arch, takes the wood away with the one button when one thinks it will hold, then walks under it.
 *   m: { sorte: 'arche', qui, nom, fait, ou: [lat, lon] the middle of the arch, vers: [lat, lon] what one sees through it (one comes from the other side), textes }
 * The arch holds only when every place is filled by a wedge: until then the wood carries the stones. Take the wood away too soon, and every stone slides and tumbles (nobody stands under: the button shows only from in front) ;
 * they hop back on the wood, nothing is lost. A block with straight sides, set in the last place, drops straight through, and the rest follows.
 * At 5: the top stone is missing, it lies beside the arch. At 8: twice, and the second time two stones lie there, a wedge and a block. At 11: a bet first (the top stone is in, one stone of the side is missing: how many fall ?),
 * the wood is taken away to see, the fallen stones are counted, then one closes the arch.
 *
 * ---- « viser » (La Défense): the great straight line. Two stakes stand on it. One steps on the painted band across the line: the feet are held there, one sees through one's own eyes, and the stick slides one along the band,
 * to the left or to the right. Where the near stake hides the far one, one is on the line: the one button plants one's own stake. A string of light then runs from stake to stake: it reaches one's stake, or it passes beside it.
 *   m: { sorte: 'viser', qui, nom, fait, de: [lat, lon] one end of the line, vers: [lat, lon] the other end, a: metres from « de » to the first band, loin: metres from that band to « vers », large: width of what stands at « vers », textes }
 * Nothing on the screen says « you are there »: only the two stakes, one behind the other. At 5: once. At 8: twice, the second time from the other end of the stakes, looking the other way (one's first stake is the third in the row).
 * At 11: a bet first (a stake 10 cm beside the line: does the line still touch the arch, kilometres away ?), then one's own gap is measured and carried to the far end: so many times farther, so many times wider.
 *
 * ---- « mur » (Berlin): the line of cobbles is where a wall stood. One walks on the cobbles, and the wall rises under one's steps (1961).  One finds oneself on the far side, and tries to walk back to the one who asks: the wall stops the feet.
 * The years pass (by themselves at 5 ; at 8 and 11 only while one walks along the wall, one year every two metres: 28 years are long), a sign on the wall shows the year ; in 1989 the wall sinks, and one walks across.
 *   m: { sorte: 'mur', qui, nom, fait, ligne: [[x, z]…] a piece of the line in the city's metres (taken from « marques » in outils/villes.json), arc: [i0, i1] the part one walks, vers: [x, z] a place on the side of the one who asks, chez: [x, z] where that one stands, textes }
 * At 8: twice, the second time from the other side: the wall stopped both sides. At 11: a bet first (a child of 10 in 1961: how old when the wall opens ?), and the sign adds the years to the ten as one walks.
 * Sober: two imagined friends, and nothing about those who were hurt. */
const { sin, cos, tan, abs, min, max, hypot, atan2, PI, round, floor } = Math;
const TANG = .12;      // the head a little up when the wood goes: the top stone and the ground are both in the eyes
const N = 7, RI = 1.25, EP = .5, HP = 1.5, PROF = .56, PIL = .72;      // wedges in the arch ; inner radius, thickness of the ring, height of the piers, depth, width of a pier (m)
const TOURS = [[{ manque: 3, sol: ['coin'] }], [{ manque: 3, sol: ['coin'] }, { manque: 3, sol: ['coin', 'bloc'] }], [{ manque: 1, sol: ['coin', 'bloc'], pari: true }]];      // what is missing (3: the top) and what lies on the ground, at each level, for each time
function sorteArche(o, aide) {
  const T = o.THREE; let M = null, g = null, A = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 6500) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, mat = c => new T.MeshLambertMaterial({ color: c });
  const local = (x, z) => { const dx = x - G.c[0], dz = z - G.c[1]; return [dx * G.n[0] + dz * G.n[1], dx * G.u[0] + dz * G.u[1]]; }, monde = (X, Z) => [G.c[0] + X * G.n[0] + Z * G.u[0], G.c[1] + X * G.n[1] + Z * G.u[1]];
  const milieu = i => (i + .5) * PI / N, place = i => { const a = milieu(i), r = RI + EP / 2; return [cos(a) * r, HP + sin(a) * r]; };
  const cfg = () => TOURS[niv()][min(e ? e.tour : 0, TOURS[niv()].length - 1)];
  function coin(i) { const a0 = i * PI / N + .012, a1 = (i + 1) * PI / N - .012, [cx, cy] = place(i), f = new T.Shape(), R = RI + EP; f.moveTo(cos(a0) * RI - cx, HP + sin(a0) * RI - cy); f.absarc(-cx, HP - cy, RI, a0, a1, false); f.lineTo(cos(a1) * R - cx, HP + sin(a1) * R - cy); f.absarc(-cx, HP - cy, R, a1, a0, true); f.closePath();
    const q = new T.ExtrudeGeometry(f, { depth: PROF, bevelEnabled: false, curveSegments: 5 }); q.translate(0, 0, -PROF / 2); const m = new T.Mesh(q, mat(i % 2 ? '#eadcbd' : '#dccba6')); m.castShadow = true; return m; }
  function dessiner() { const S = o.S(), y = S.haut(G.c[0], G.c[1]); A = new T.Group(); A.position.set(G.c[0], y, G.c[1]); A.rotation.y = atan2(G.u[0], G.u[1]); g.add(A);
    for (const k of [-1, 1]) { const pi = new T.Mesh(new T.BoxGeometry(PIL, HP, PROF + .1), mat('#cdbb95')), ch = new T.Mesh(new T.BoxGeometry(PIL + .14, .12, PROF + .2), mat('#eadcbd')); pi.position.set(k * (RI + EP / 2), HP / 2, 0); ch.position.set(k * (RI + EP / 2), HP - .06, 0); pi.castShadow = true; A.add(pi, ch); }
    // the wooden frame: a half disc under the stones, on two posts
    G.bois = new T.Group(); { const f = new T.Shape(); f.moveTo(RI - .03, 0); f.absarc(0, 0, RI - .03, 0, PI, false); f.closePath(); const q = new T.ExtrudeGeometry(f, { depth: PROF - .12, bevelEnabled: false, curveSegments: 14 }); q.translate(0, HP, -(PROF - .12) / 2); const d = new T.Mesh(q, mat('#b07a3c')); d.castShadow = true; G.bois.add(d);
      for (const k of [-1, 0, 1]) { const po = new T.Mesh(new T.BoxGeometry(.13, HP, .13), mat('#8f5f2a')); po.position.set(k * (RI - .2), HP / 2, 0); G.bois.add(po); } for (const h of [.45, 1.05]) { const tr = new T.Mesh(new T.BoxGeometry(2 * RI - .3, .09, .07), mat('#8f5f2a')); tr.position.set(0, h, .08); G.bois.add(tr); } } A.add(G.bois);
    // the stones: seven wedges, and one block with straight sides (as wide as the bottom of a place)
    G.pierres = []; for (let i = 0; i < N; i++) { const m = coin(i); A.add(m); G.pierres.push({ id: i, coin: true, m, p: [0, 0, 0], r: 0, k: 1, etat: 'pose', lieu: i }); }
    { const m = new T.Mesh(new T.BoxGeometry(2 * RI * sin(PI / N / 2) - .02, EP, PROF), mat('#b9b2a4')); m.castShadow = true; A.add(m); G.bloc = { id: 'bloc', coin: false, m, p: [0, 0, 0], r: 0, k: 1, etat: 'cache', lieu: -1 }; G.pierres.push(G.bloc); }
    G.ronds = [0, 1].map(() => { const d = new T.Mesh(new T.CircleGeometry(.62, 24), new T.MeshBasicMaterial({ color: '#ffc93c', transparent: true, opacity: .8, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -4 })); d.rotation.x = -PI / 2; d.renderOrder = 3; A.add(d); return d; });
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5200' })); A.add(G.etoile); }
  // where a stone lies on the ground (in front of the arch, on the side away from the one who asks), and how it sits in a place of the arch
  const SOL = [[2.6, -3.4], [4.2, -1.2]], auSol = (s, j) => ({ p: [SOL[j][0], s.coin ? .34 : .27, SOL[j][1]], r: s.coin ? PI / 2 - milieu(s.id) : 0, k: 1 }), enPlace = (s, i) => { const [x, y] = place(i); return { p: [x, y, 0], r: s.coin ? 0 : milieu(i) - PI / 2, k: 1 }; };
  const poser = (s, q) => { s.p = q.p.slice(); s.r = q.r; s.k = q.k; s.vol = null; }, voler = (s, q, d = .55) => { s.vol = { de: { p: s.p.slice(), r: s.r, k: s.k }, a: q, t: 0, d }; };
  const manquante = () => G.pierres[cfg().manque], pleine = () => G.pierres.some(s => s.etat === 'pose' && s.lieu === cfg().manque), complet = () => manquante().etat === 'pose';
  // the arch as it stands at the beginning of a time: every wedge in its place but one ; on the ground, what this time offers (at 11, only after the wood was taken away once)
  function ranger(fini) { const c = cfg(); G.pierres.forEach(s => { s.etat = s.coin ? 'pose' : 'cache'; s.lieu = s.coin ? s.id : -1; s.chute = null; if (s.coin) poser(s, enPlace(s, s.id)); }); G.kBois = fini ? 1 : 0;
    if (!fini) { const cache = !!c.pari && !(e && e.essai); c.sol.forEach((k, j) => { const s = k === 'coin' ? G.pierres[c.manque] : G.bloc; s.sol = j; s.etat = cache ? 'cache' : 'sol'; s.lieu = -1; poser(s, auSol(s, j)); }); } montrer(); }
  function montrer() { if (!G) return; const su = o.su(M.fait), P = G.passe; G.pierres.forEach(s => { s.m.visible = s.etat !== 'cache'; s.m.position.set(...s.p); s.m.rotation.set(0, 0, s.r); s.m.scale.setScalar(s.k); });
    const k = G.kBois, k1 = min(1, k * 2), k2 = max(0, k * 2 - 1); G.bois.position.set(-k2 * (RI + PIL + .9), 0, k1 * 1.25); G.bois.visible = true;
    G.ronds.forEach((d, j) => { const s = G.pierres.find(s => s.etat === 'sol' && s.sol === j); d.visible = !!s && !!e && e.ph === 'libre'; d.position.set(SOL[j][0], .05, SOL[j][1]); });
    G.etoile.visible = !su; if (e && e.ph === 'tient') G.etoile.position.set(0, 2.3, P); else G.etoile.position.set(0, HP + RI + EP + 1.7, 0); }
  const barre = () => { if (!e) return o.barre('', null); o.barre(M.textes[e.ph === 'tient' ? 'barrePasse' : 'barre'], null); };
  const porte = () => G.pierres.find(s => s.etat === 'porte');
  function debut(tour) { e.tour = tour; e.essai = false; e.ph = 'libre'; e.dits = {}; ranger(false); barre(); }
  function commencer() { const n = niv(), X = M.textes; e = { tour: 0, fautes: 0, tombees: null, compte: null, pari: null, ph: 'libre', dits: {} }; o.son('juste'); debut(0);
    if (n === 2) { e.ph = 'pari'; o.arret(); const parie = p => () => { o.fermer(); if (e && e.ph === 'pari') { e.pari = p; e.ph = 'libre'; dit('prise2', 9000); montrer(); } }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, parie(0)], [X.p1, parie(1)], [X.p6, parie(6)]] }); return; }
    dit(n === 0 ? 'prise0' : 'prise', 9000); }
  // the one button: take the wood away. It shows from in front of the arch only, a step back: nobody stands under the stones
  const devant = () => { const [X, Z] = local(o.pos.x, o.pos.z); return abs(X) < 2.7 && Z < -1.3 && Z > -5.2; };
  const regarder = haut => o.tete.set(atan2(G.c[0] - o.pos.x, -(G.c[1] - o.pos.z)), haut);      // the eyes go to the arch: what happens there is the whole point
  function tirer() { if (!e || e.ph !== 'libre' || porte()) return; e.ph = 'bois'; e.t = 0; e.juge = false; o.arret(); o.son('pas'); { const [X, Z] = local(o.pos.x, o.pos.z), q = monde(X, min(Z, -4.7)); o.pos.x = q[0]; o.pos.z = q[1]; }      /* a step back: the whole arch is in the eyes, from the ground to the top stone */ regarder(TANG); montrer(); }
  function tomber() { const bloc = G.bloc.etat === 'pose', la = G.pierres.filter(s => s.etat === 'pose'); e.tombees = la.length; if (cfg().pari && !e.essai) e.compte = la.length; else e.fautes++;      /* at 11 the first time is the trial one was asked to make: not a mistake */ o.son('non');
    la.forEach(s => { const x = s.p[0], haut = s.coin ? abs(s.id - (N - 1) / 2) : 0; s.chute = { t: -(s === G.bloc ? 0 : bloc ? .45 + haut * .08 : haut * .13), vx: s === G.bloc ? 0 : -x * .9 + (s.id % 2 ? .25 : -.25), vy: 0, vz: s === G.bloc ? 0 : ((s.id * 37) % 7 - 3) * .1, w: s === G.bloc ? 0 : (x > 0 ? 1 : -1) * (1.5 + (s.id % 3) * .7) }; });
    e.mot = bloc ? 'chuteBloc' : niv() === 2 && !e.essai ? 'chute2' : 'chute'; }
  function remettre() { e.ph = 'remet'; e.t = 0; const c = cfg(); if (c.pari && !e.essai) { e.essai = true; c.sol.forEach((k, j) => { const s = k === 'coin' ? G.pierres[c.manque] : G.bloc; s.etat = 'sol'; s.sol = j; poser(s, { ...auSol(s, j), k: .01 }); voler(s, auSol(s, j)); }); }
    G.pierres.forEach(s => { if (!s.chute) return; s.chute = null; if (s === G.bloc) { s.etat = 'sol'; s.lieu = -1; voler(s, auSol(s, s.sol), .8); } else voler(s, enPlace(s, s.lieu), .8); }); }
  function prendre(s) { const autre = porte(); if (autre) { autre.etat = 'sol'; voler(autre, auSol(autre, autre.sol)); } s.etat = 'porte'; s.vol = null; o.son('juste'); if (!e.dits.pris) { e.dits.pris = true; dit(niv() === 0 ? 'pris0' : 'pris', 6000); } montrer(); }
  function mettre(s) { const i = cfg().manque, la = G.pierres.find(q => q.etat === 'pose' && q.lieu === i); if (la) { la.etat = 'sol'; la.lieu = -1; voler(la, auSol(la, la.sol)); }      /* the place is taken: the stone that was there goes back to the ground */ s.etat = 'pose'; s.lieu = i; voler(s, enPlace(s, i)); o.son('pas'); o.arret(); regarder(); dit(s.coin ? (niv() === 0 ? 'posee0' : 'posee') : 'poseeBloc', 6500); montrer(); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); e.ph = 'voile'; o.voile(M.textes.plusTard, () => { if (!e) return; debut(e.tour + 1); const q = monde(0, -5.2); o.arret(); o.pos.x = q[0]; o.pos.z = q[1]; regarder();      /* the new arch is seen from in front, whole */ dit('prise1b', 9000); }); }
  function passe() { const n = niv(), X = M.textes; o.son('fete'); if (D && D.p && D.p.geste) D.p.geste('Cheering');
    if (e.tour + 1 < TOURS[n].length) { e.ph = 'carte'; o.barre('', null); montrer(); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui, suite]] }); return; }
    const p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.compte + ' ' + e.compte + '.' + (p === 6 ? ' ' + X.pariJuste : p !== null ? ' ' + X.pariFaux : '') + ' ' + X.fin2;
    G.fautes = e.fautes; G.pari = p; G.tombees = e.tombees; e = null; o.barre('', null); o.gagner(M.fait); ranger(true); if (n === 2) aide.deuxCartes(o, M, texte, X.sens + ' ' + X.chezToi); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  // the piers, and the wood while it is there, stop the feet: one is put back on the side one came from
  function murs() { const p = o.pos, [X, Z] = local(p.x, p.z), c = RI + EP / 2, plein = G.kBois < .5 && !o.su(M.fait) ? abs(X) < c + PIL / 2 + .3 : abs(abs(X) - c) < PIL / 2 + .3; if (!plein || abs(Z) > .62) { G.cote = Z < 0 ? -1 : 1; return; } const [x, z] = monde(X, (G.cote || -1) * .63); p.x = x; p.z = z; }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); } ranger(su); }
    const loin = hypot(p.x - G.c[0], p.z - G.c[1]); if (loin < 6) murs();
    if (e && loin > 60) { e = null; o.barre('', null); ranger(su); return; }      /* gone far away: the arch waits, from its beginning */
    // stones in the air: flying to a place, or falling
    let bouge = false; for (const s of G.pierres) { if (s.vol) { bouge = true; const v = s.vol; v.t += dt; const k = min(1, v.t / v.d), q = k * k * (3 - 2 * k); for (let i = 0; i < 3; i++) s.p[i] = v.de.p[i] + (v.a.p[i] - v.de.p[i]) * q; s.p[1] += sin(k * PI) * .5; s.r = v.de.r + (v.a.r - v.de.r) * q; s.k = v.de.k + (v.a.k - v.de.k) * q; if (k >= 1) poser(s, v.a); }
      const c = s.chute; if (c) { bouge = true; c.t += dt; if (c.t > 0 && !c.fin) { const bas = s.coin ? .3 : .27; c.vy -= 9.5 * dt; s.p[0] += c.vx * dt; s.p[1] += c.vy * dt; s.p[2] += c.vz * dt; s.r += c.w * dt; if (s.p[1] <= bas) { s.p[1] = bas; if (c.vy < -2.2) { c.vy = -c.vy * .25; c.vx *= .5; c.w *= .5; } else c.fin = true; } } } }
    if (e && e.ph === 'bois') { bouge = true; e.t += dt; G.kBois = min(1, e.t / 1.2);
      if (!e.juge && e.t > .55) { e.juge = true; if (complet()) e.tient = true; else { e.tient = false; tomber(); } }
      if (e.juge && !e.tient && e.t > 1.3 && !e.ditChute) { e.ditChute = true; dit(e.mot, 8000); }
      if (e.tient && e.t > 1.5) { e.ph = 'tient'; e.passe = false; o.son('fete'); dit(n === 0 ? 'tient0' : 'tient', 8000); if (D && D.p && D.p.geste) D.p.geste('Cheering'); barre(); }
      else if (!e.tient && e.t > (cfg().pari && !e.essai ? 8 : 5.5)) {      /* the stones lie there long enough to be looked at, and counted at 11 */ e.ditChute = false; remettre(); } }
    else if (e && e.ph === 'remet') { bouge = true; e.t += dt; G.kBois = max(0, 1 - e.t / .8); if (e.t > 1) { e.ph = 'libre'; if (cfg().pari && !e.dits.apres) { e.dits.apres = true; dit('apres2', 9000); } } }
    const po = e && porte(); if (po) { bouge = true; const c = o.cap(), [X, Z] = local(p.x + cos(c) * .5 + sin(c) * .2, p.z - sin(c) * .5 + cos(c) * .2); po.p = [X, .95 + sin(t * 5) * .015, Z]; po.r = po.coin ? PI / 2 - milieu(po.id) : 0; po.k = .62; }
    if (bouge) montrer();
    if (occupe) return;
    if (!e) { const [X, Z] = local(p.x, p.z); const la = abs(X) < 3.2 && Z < -.8 && Z > -6.5; if (!la) G.quitte = false; else if (!su && !G.quitte) commencer(); return; }      /* the mission begins in front of the arch: beside it, one may talk to the one who asks first */
    if (e.ph === 'pari') { e.ph = 'libre'; dit('prise2', 9000); montrer(); return; }      /* the card of the bet was closed without a bet: one goes on, with no bet */
    if (e.ph === 'carte') return suite();
    if (e.ph === 'tient') { const [X, Z] = local(p.x, p.z); if (e.z !== undefined && e.z * Z < 0 && abs(X) < RI - .1) e.passe = true; e.z = Z || e.z; if (e.passe && abs(Z) > 1.1) passe(); return; }
    if (e.ph !== 'libre') return;
    const [X, Z] = local(p.x, p.z);
    if (po && abs(X) < 1.9 && Z < -.5 && Z > -2.2 && !po.vol) return mettre(po);
    for (const s of G.pierres) if (s.etat === 'sol' && !s.vol && hypot(X - s.p[0], Z - s.p[2]) < 1.05) { prendre(s); break; } }      /* walking onto the other stone while one carries: the first goes back to its place, the other is taken */
  return {
    get actif() { return !!e; }, get tient() { return !!e && (e.ph === 'bois' || e.ph === 'remet'); },      /* while the wood goes: the feet are held and one sees through the child's own eyes, so that nothing hides the arch */ get allure() { return e && porte() ? 2.6 : 0; }, fige: false,
    get seul() { return !!e; }, get vide() { return e ? 7 : 0; },      /* at the arch: its one button or none, and the passers-by walk elsewhere */
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; A = null; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const c = metres(M.ou[0], M.ou[1]), b = metres(M.vers[0], M.vers[1]), l = hypot(b[0] - c[0], b[1] - c[1]) || 1, u = [(b[0] - c[0]) / l, (b[1] - c[1]) / l], n = [u[1], -u[0]]; G = { c, u, n, passe: 2.4, kBois: 0 }; G.chez = monde(-3.9, -2.3); dessiner(); ranger(o.su(M.fait)); if (o.place) o.place({ x: c[0], z: c[1], r: 8 }); return D = { nom: M.qui, x: G.chez[0], z: G.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche() {}, bouton() { return e && e.ph === 'libre' && !porte() && devant() ? { t: M.textes.bouton, f: tirer } : null; },
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait)) return null; return { x: G.c[0], z: G.c[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const c = cfg(), po = e && porte(); return { sorte: 'arche', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: niv(), tour: e ? e.tour : 0, tours: TOURS[niv()].length, manque: c.manque, complet: complet(), pleine: pleine(), bois: G.kBois < .5, porte: po ? po.id : null, fautes: e ? e.fautes : G.fautes || 0, tombees: e ? e.tombees : G.tombees || null, compte: e ? e.compte : null, pari: e ? e.pari : G.pari === undefined ? null : G.pari, essai: !!(e && e.essai),
      pierres: G.pierres.filter(s => s.etat !== 'cache').map(s => { const [x, z] = monde(s.p[0], s.p[2]); return { id: s.id, coin: s.coin, etat: s.etat, lieu: s.lieu, x, z, y: s.p[1], vol: !!s.vol || !!s.chute }; }), centre: G.c, devant: monde(-1.3, -3.3), pose: monde(0, -1.4), dessous: monde(0, 0), apres: monde(0, G.passe), cote: monde(-(RI + PIL + 1.6), -.2), chez: G.chez, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); ranger(o.su(M.fait)); G.quitte = true; } }      /* left by the cross: one steps away before the arch takes one again */
  };
}

const RECUL = 2.3, PRES = 6, ECART = 6, LONG = 5.5, DEPART = 1.4, TOL = [.22, .16, .12], TV = [1, 2, 1];      // the step back to see one's stake and the string ; the near stake from the band, the far one behind it (m) ; half the band ; where one steps on it ; how near the line counts, and how many times, by level
function sorteViser(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 7000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, basic = (c, op = 1) => new T.MeshBasicMaterial({ color: c, transparent: op < 1, opacity: op, depthWrite: op >= 1 });
  const pt = a => [G.c[0] + G.u[0] * a, G.c[1] + G.u[1] * a];      // a point of the line, so many metres from its first end
  // a time: the band (so many metres along the line), and the way one looks from it (-1: back towards the first end)
  const tour = i => i ? { a: M.a - PRES - ECART - PRES, sens: 1, cote: 1 } : { a: M.a, sens: -1, cote: -1 }, face = c => [G.u[0] * c.sens, G.u[1] * c.sens], droite = c => { const f = face(c); return [-f[1], f[0]]; };
  const lieu = (c, s, av = 0) => { const b = pt(c.a), r = droite(c), f = face(c); return [b[0] + r[0] * s + f[0] * av, b[1] + r[1] * s + f[1] * av]; };
  function piquet(c1, c2, h, boule) { const p = new T.Group(), n = round(h / .5); for (let i = 0; i < n; i++) { const m = new T.Mesh(new T.CylinderGeometry(.055, .055, h / n, 10), new T.MeshLambertMaterial({ color: i % 2 ? c2 : c1 })); m.position.y = (i + .5) * h / n; m.castShadow = true; p.add(m); }
    if (boule) { const b = new T.Mesh(new T.SphereGeometry(.2, 14, 10), new T.MeshLambertMaterial({ color: boule })); b.position.y = h + .16; p.add(b); } g.add(p); return p; }
  const planter = (p, q) => { p.position.set(q[0], o.S().haut(q[0], q[1]), q[1]); };
  function dessiner() { const S = o.S(), y = q => S.haut(q[0], q[1]) + .03;
    G.p1 = piquet('#e2543b', '#ffffff', 2); planter(G.p1, pt(M.a - PRES)); G.p2 = piquet('#2f6fd0', '#ffffff', 4.2, '#ffc93c'); planter(G.p2, pt(M.a - PRES - ECART));
    G.miens = [0, 1].map(() => { const p = piquet('#2e9e5b', '#ffffff', 2); p.visible = false; return p; });
    G.bandes = [0, 1].map(i => { const c = tour(i), b = new T.Mesh(new T.PlaneGeometry(2 * LONG, .55), basic('#ffffff', .85)), q = pt(c.a); b.rotation.set(-PI / 2, 0, atan2(G.u[0], G.u[1])); b.position.set(q[0], y(q), q[1]); b.renderOrder = 2; g.add(b);
      const d = new T.Mesh(new T.CircleGeometry(.7, 24), basic('#ffc93c', .9)), k = lieu(c, c.cote * DEPART); d.rotation.x = -PI / 2; d.position.set(k[0], y(k) + .01, k[1]); d.renderOrder = 3; g.add(d); return { b, d }; });
    G.fil = new T.Mesh(new T.BoxGeometry(.09, .03, 1), basic('#ffd84a')); G.fil.visible = false; g.add(G.fil);
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); g.add(G.etoile); }
  // the string of light: from the far stake of the time, along the true line, as far as « k » of the way to the place where it ends
  function fil(de, a, k) { const x = de[0] + (a[0] - de[0]) * k, z = de[1] + (a[1] - de[1]) * k, l = hypot(x - de[0], z - de[1]); G.fil.visible = l > .05; if (l <= .05) return; G.fil.scale.z = l; G.fil.position.set((de[0] + x) / 2, o.S().haut(x, z) + .06, (de[1] + z) / 2); G.fil.rotation.y = atan2(x - de[0], z - de[1]); }
  function montrer() { if (!G) return; const su = o.su(M.fait);
    G.miens.forEach((p, i) => { if (su && !G.ou[i]) G.ou[i] = lieu(tour(i), 0); const la = su ? i < (G.nFaits || TV[niv()]) : e ? i < e.tour || i === e.tour && (e.ph === 'juge' || e.ph === 'bon') : false; p.visible = la && !!G.ou[i]; if (p.visible) planter(p, G.ou[i]); });
    G.bandes.forEach((q, i) => { const la = !su && i < TV[niv()] && (!e || i >= e.tour); q.b.visible = la; q.d.visible = la && (!e || i > e.tour || e.ph === 'marche'); });
    const c = tour(e ? min(e.tour, 1) : 0), k = lieu(c, c.cote * DEPART); G.etoile.visible = !su && (!e || e.ph === 'marche'); G.etoile.position.set(k[0], o.S().haut(k[0], k[1]) + 2.6, k[1]);
    if (su) { const i = (G.nFaits || TV[niv()]) - 1; fil(G.ou[0], i ? G.ou[1] : pt(M.a - PRES - ECART), 1); } else if (!e || e.ph === 'vise' || e.ph === 'pari') G.fil.visible = false; }      /* while one sights, no string on the ground: it would draw the line one is looking for */
  const regarder = (c, bas = 0) => { const f = face(c); o.tete.set(atan2(f[0], -f[1]), bas); };
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function viser(i) { const c = tour(i); e.tour = i; e.ph = 'vise'; e.s = c.cote * DEPART; e.ax = 0; e.bouge = 0; o.arret(); const q = lieu(c, e.s); o.pos.x = q[0]; o.pos.z = q[1]; regarder(c); barre(); montrer(); }
  function commencer() { const n = niv(), X = M.textes; e = { tour: 0, fautes: 0, pari: null, mesure: null, ph: 'vise', s: 0, ax: 0, dits: {} }; G.ou = []; o.son('juste'); viser(0);
    if (n === 2) { e.ph = 'pari'; const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); e.ph = 'vise'; dit('prise2', 10000); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); }
    else dit(n === 0 ? 'prise0' : 'prise', 10000); }
  function planterIci() { if (!e || e.ph !== 'vise') return; const c = tour(e.tour); e.ph = 'juge'; e.t = 0; e.juste = abs(e.s) <= TOL[niv()]; G.ou[e.tour] = lieu(c, e.s); o.son('pas'); montrer(); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); e.ph = 'marche'; e.tour = 1; barre(); montrer(); dit('marche', 10000); }
  function fini() { const n = niv(), X = M.textes, cm = round(abs(e.mesure) * 100), la = abs(e.mesure) * (M.loin + PRES) / PRES, m = round(la), touche = la <= M.large / 2, p = e.pari;
    const texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + cm + '. ' + X.laBas + ' ' + X.laBas2 + ' ' + m + '. ' + (touche ? X.touche : X.manque) + (p === null ? '' : ' ' + (p === 2 ? X.pariJuste : X.pariFaux));
    G.fautes = e.fautes; G.pari = p; G.mesure = e.mesure; G.nFaits = TV[n]; e = null; o.barre('', null); o.gagner(M.fait); montrer(); if (D && D.p && D.p.geste) D.p.geste('Cheering');
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), su = o.su(M.fait); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); } montrer(); }
    if (e && hypot(p.x - G.b[0], p.z - G.b[1]) > 90) { e = null; o.barre('', null); montrer(); return; }
    if (e && (e.ph === 'vise' || e.ph === 'pari')) { const c = tour(e.tour); o.arret();      /* held: a way asked for before one stepped on the band is forgotten */ if (e.ph === 'vise' && !occupe) { const v = e.ax * (.25 + .75 * abs(e.ax)) * 1.1; e.s = max(-LONG, min(LONG, e.s + v * dt)); e.bouge += abs(v) * dt; } const q = lieu(c, e.s); p.x = q[0]; p.z = q[1]; regarder(c); }
    else if (e && (e.ph === 'juge' || e.ph === 'bon')) { const c = tour(e.tour); e.t += dt; const k = e.ph === 'bon' ? min(1, (e.t - 1.7) / .9) : 0, q = lieu(c, e.s + 1.5 * k, -RECUL * min(1, e.t * 2.5)), v = pt(c.a + c.sens * PRES); p.x = q[0]; p.z = q[1]; o.tete.set(atan2(v[0] - p.x, -(v[1] - p.z)) * k + (1 - k) * o.tete.get(), -min(.22, e.t * .5)); if (!k) regarder(c, -min(.22, e.t * .5));      /* right: a step aside too, and the string is seen running from stake to stake */      /* a step back: the stake one has planted and the string are both in the eyes */
      // the string runs from the far stake to the band: on the line, whatever one did
      const loinP = e.tour ? G.ou[0] : pt(M.a - PRES - ECART), bout = lieu(c, 0); fil(loinP, bout, min(1, e.t / 1.6));
      if (e.ph === 'juge' && e.t > 1.7) { if (e.juste) { e.ph = 'bon'; e.t = 1.7; o.son('fete'); if (e.tour === 0) e.mesure = e.s; dit(e.tour + 1 < TV[n] ? 'bon1' : n === 0 ? 'bon0' : 'bon', 7000); }
        else if (!e.dit) { e.dit = true; e.fautes++; o.son('non'); const pas = abs(e.s) > .8; dit((e.s > 0 ? 'gauche' : 'droite') + (pas ? '' : 'Peu'), 7000); } }
      if (e.ph === 'juge' && e.t > 5.2) { e.dit = false; G.ou[e.tour] = null; e.ph = 'vise'; e.bouge = 0; regarder(c); montrer(); }
      else if (e.ph === 'bon' && e.t > 4.4 && !occupe) { if (e.tour + 1 < TV[n]) { e.ph = 'carte'; o.barre('', null); o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes.merci1, suite: [[M.textes.oui, suite]] }); } else fini(); return; } }
    if (occupe) return;
    if (!e) { const c = tour(0), k = lieu(c, c.cote * DEPART), la = hypot(p.x - k[0], p.z - k[1]) < .9; if (!la) G.quitte = false; else if (!su && !G.quitte) commencer(); return; }
    if (e.ph === 'pari') { e.ph = 'vise'; dit('prise2', 10000); return; }      /* the card of the bet was closed without a bet */
    if (e.ph === 'carte') return suite();
    if (e.ph === 'marche') { const c = tour(1), k = lieu(c, c.cote * DEPART); if (hypot(p.x - k[0], p.z - k[1]) < 1) { viser(1); dit('prise1b', 10000); } } }
  return {
    get actif() { return !!e; }, get tient() { return !!e && e.ph !== 'marche' && e.ph !== 'carte'; }, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 13 : 0; }, get videTenu() { return 13; },      /* nobody walks between the eye and the stakes */
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const c = metres(M.de[0], M.de[1]), b = metres(M.vers[0], M.vers[1]), l = hypot(b[0] - c[0], b[1] - c[1]) || 1; G = { c, u: [(b[0] - c[0]) / l, (b[1] - c[1]) / l], ou: [] }; G.b = pt(M.a); G.chez = lieu(tour(0), -DEPART - 4.5, -1); dessiner(); montrer(); if (o.place) o.place({ x: G.b[0], z: G.b[1], r: 9 }); return D = { nom: M.qui, x: G.chez[0], z: G.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az, ax) { if (e) e.ax = ax || 0; return !!e; }, bouton() { return e && e.ph === 'vise' ? { t: M.textes.bouton, f: planterIci } : null; },
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait)) return null; const c = tour(e ? min(1, e.tour) : 0), k = lieu(c, c.cote * DEPART); return { x: k[0], z: k[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const c = tour(e ? min(1, e.tour) : 0); return { sorte: 'viser', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: niv(), tour: e ? e.tour : 0, tours: TV[niv()], s: e ? e.s : null, tol: TOL[niv()], long: LONG, fautes: e ? e.fautes : G.fautes || 0, pari: e ? e.pari : G.pari === undefined ? null : G.pari, mesure: e ? e.mesure : G.mesure === undefined ? null : G.mesure,
      disque: lieu(c, c.cote * DEPART), chez: G.chez, p1: pt(M.a - PRES), p2: pt(M.a - PRES - ECART), miens: G.miens.map((q, i) => q.visible ? [q.position.x, q.position.z] : null), fil: G.fil.visible ? G.fil.scale.z : 0, facteur: (M.loin + PRES) / PRES, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); G.ou = []; G.quitte = true; montrer(); } }
  };
}

const DALLE = 3, HMUR = 3.2, AN0 = 1961, AN1 = 1989, PAR_AN = 2, TM = [1, 2, 1];      // a slab of the wall (m), its height ; the years ; metres walked along the wall for one year ; how many times, by level
function sorteMur(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 7500) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, gris = () => new T.MeshLambertMaterial({ color: '#b6b9bd' });
  // the nearest point of the line: how far, where, and on which side one is (c > 0: the gate's side)
  const pres = (x, z) => { const L = M.ligne; let m = null; for (let i = 1; i < L.length; i++) { const a = L[i - 1], b = L[i], ux = b[0] - a[0], uz = b[1] - a[1], k = max(0, min(1, ((x - a[0]) * ux + (z - a[1]) * uz) / (ux * ux + uz * uz))), px = a[0] + ux * k, pz = a[1] + uz * k, d = hypot(x - px, z - pz); if (!m || d < m.d) m = { d, x: px, z: pz, u: [ux / hypot(ux, uz), uz / hypot(ux, uz)], c: (ux * (z - a[1]) - uz * (x - a[0])) * G.est }; } return m; };
  const cote = (x, z) => pres(x, z).c > 0 ? 1 : -1;
  function dessiner() { const S = o.S(), L = M.ligne, [i0, i1] = M.arc; G.dalles = []; G.reste = new T.Group(); g.add(G.reste);
    const bloc = (a, b, ou) => { const l = hypot(b[0] - a[0], b[1] - a[1]), m = new T.Mesh(new T.BoxGeometry(.3, HMUR, l + .04), gris()), x = (a[0] + b[0]) / 2, z = (a[1] + b[1]) / 2; m.rotation.y = atan2(b[0] - a[0], b[1] - a[1]); m.userData = { x, z, y: S.haut(x, z) }; m.position.set(x, m.userData.y - HMUR / 2 - .1, z); m.castShadow = true; ou.add(m); return m; };
    for (let i = 1; i < L.length; i++) { if (i > i0 && i <= i1) { const a = L[i - 1], b = L[i], l = hypot(b[0] - a[0], b[1] - a[1]), n = max(1, round(l / DALLE)); for (let k = 0; k < n; k++) { const p = [a[0] + (b[0] - a[0]) * k / n, a[1] + (b[1] - a[1]) * k / n], q = [a[0] + (b[0] - a[0]) * (k + 1) / n, a[1] + (b[1] - a[1]) * (k + 1) / n]; G.dalles.push({ m: bloc(p, q, g), h: 0, haut: false }); } } else bloc(L[i - 1], L[i], G.reste); }
    G.hr = 0; G.toile = document.createElement('canvas'); G.toile.width = 256; G.toile.height = 160; G.tex = new T.CanvasTexture(G.toile); G.pancarte = new T.Sprite(new T.SpriteMaterial({ map: G.tex, depthTest: false })); G.pancarte.scale.set(1.9, 1.19, 1); G.pancarte.renderOrder = 9; G.pancarte.visible = false; g.add(G.pancarte);
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); g.add(G.etoile); }
  // the sign on the wall: the year, and at 11 the sum of the years on the child's ten
  function ecrire() { const an = Math.floor(e.an + 1e-6); if (G.ecrit === an + '/' + niv()) return; G.ecrit = an + '/' + niv(); const c = G.toile.getContext('2d'); c.clearRect(0, 0, 256, 160); c.fillStyle = '#1d2340'; c.beginPath(); c.roundRect(8, 8, 240, 144, 22); c.fill(); c.fillStyle = '#fff'; c.textAlign = 'center'; c.font = '800 ' + (niv() === 2 ? 70 : 92) + 'px sans-serif'; c.fillText(String(an), 128, niv() === 2 ? 76 : 112); if (niv() === 2) { c.fillStyle = '#ffc93c'; c.font = '700 40px sans-serif'; c.fillText('10 + ' + (an - AN0) + ' = ' + (10 + an - AN0), 128, 130); } G.tex.needsUpdate = true; }
  const lever = v => { G.dalles.forEach(d => { d.haut = v; }); G.tout = v; };
  const but = () => e && e.tour ? G.ouest : G.but;
  function montrer() { if (!G) return; const su = o.su(M.fait), S = o.S(); let q = null; if (!su) { if (!e || e.ph === 'trace' || e.ph === 'pari') { const d = G.dalles.find(d => !d.haut) || G.dalles[0]; q = [d.m.userData.x, d.m.userData.z]; } else if (e.ph === 'ferme' || e.ph === 'ouvert') q = but(); }
    G.etoile.visible = !!q; if (q) G.etoile.position.set(q[0], S.haut(q[0], q[1]) + (e && e.ph !== 'trace' && e.ph !== 'pari' ? 2.6 : 4.4), q[1]); G.pancarte.visible = !!e && e.ph === 'ferme'; }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function commencer() { const n = niv(), X = M.textes; e = { tour: 0, ph: 'trace', an: AN0, cote: -1, bute: false, butes: 0, pari: null, compte: 0, dits: {} }; lever(false); o.son('juste'); barre(); montrer();
    if (n === 2) { e.ph = 'pari'; const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); e.ph = 'trace'; dit('trace', 9000); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(18)], [X.p1, choix(28)], [X.p2, choix(38)]] }); } else dit(n === 0 ? 'trace0' : 'trace', 9000); }
  // the wall stands: one is put on one's side of it, a step away
  function fermer(c) { e.ph = 'ferme'; e.cote = c; e.an = AN0; e.bute = false; e.dit89 = false; lever(true); const p = o.pos, m = pres(p.x, p.z); if (m.d < 1.6 || cote(p.x, p.z) !== c) { o.arret(); p.x = m.x - G.w[0] * 1.8 * c; p.z = m.z - G.w[1] * 1.8 * c; } G.ecrit = ''; ecrire(); o.son('pas'); montrer(); }
  function ouvrir() { e.ph = 'ouvert'; lever(false); o.son('fete'); dit(e.tour ? 'ouvert2' : 'ouvert', 9000); montrer(); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); e.tour = 1; barre(); fermer(1); dit('debout2', 9000); }
  function arrive() { const n = niv(), X = M.textes; if (D && D.p && D.p.geste) D.p.geste('Cheering');
    if (e.tour + 1 < TM[n]) { e.ph = 'carte'; o.barre('', null); montrer(); o.son('fete'); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui, suite]] }); return; }
    const p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.compte + ' ' + (AN1 - AN0) + '. ' + X.age + ' ' + (10 + AN1 - AN0) + '. ' + (p === null ? '' : p === 38 ? X.pariJuste + ' ' : X.pariFaux + ' ') + X.fin2;
    G.butes = e.butes; G.pari = p; e = null; o.barre('', null); o.gagner(M.fait); lever(false); montrer(); if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), su = o.su(M.fait), S = o.S(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); lever(false); } montrer(); }
    // the slabs rise and sink
    for (const d of G.dalles) { const v = d.haut ? 1 : 0; if (d.h !== v) { d.h = d.h < v ? min(v, d.h + dt * 2.4) : max(v, d.h - dt * 1.1); d.m.position.y = d.m.userData.y - HMUR / 2 - .1 + (HMUR + .1) * d.h; } }
    { const v = G.tout ? 1 : 0; if (G.hr !== v) { G.hr = G.hr < v ? min(v, G.hr + dt * 1.6) : max(v, G.hr - dt * 1.1); G.reste.children.forEach(m => { m.position.y = m.userData.y - HMUR / 2 - .1 + (HMUR + .1) * G.hr; }); } G.reste.visible = G.hr > 0; }
    const m = pres(p.x, p.z);
    if (e && m.d > 130) { e = null; o.barre('', null); lever(false); montrer(); return; }
    if (e && e.ph === 'ferme') {      // the wall stops the feet: one stays on one's side, and may walk along it
      const c = m.c > 0 ? 1 : -1; if (m.d < .75 || c !== e.cote) { const l = m.d || 1, s = c === e.cote ? 1 : -1, x = m.x + (p.x - m.x) / l * s * .76, z = m.z + (p.z - m.z) / l * s * .76; p.x = x; p.z = z; if (!e.bute) { e.bute = true; e.butes++; o.son('non'); dit(n === 0 ? 'bute0' : 'bute', 9000); } else if (t - (e.tb || 0) > 6 && e.an < AN0 + 1) { e.butes++; o.son('non'); } e.tb = t; }
      const pas = e.der ? abs((p.x - e.der[0]) * m.u[0] + (p.z - e.der[1]) * m.u[1]) : 0; e.der = [p.x, p.z];      // only the steps along the wall count: walking to it and away from it does not make a year pass
      if (e.bute && !occupe) { e.an = min(AN1, e.an + (n === 0 ? dt * 7 : m.d < 6 && pas < 1 ? pas / PAR_AN : 0)); if (e.an >= AN1) { e.compte = AN1 - AN0; ecrire(); ouvrir(); } }
      if (e.ph === 'ferme') { ecrire(); G.pancarte.position.set(m.x, S.haut(m.x, m.z) + HMUR - .75, m.z); } }
    if (occupe) return;
    if (!e) { const [i0, i1] = M.arc, la = m.d < 1.6 && G.dalles.some(d => hypot(p.x - d.m.userData.x, p.z - d.m.userData.z) < 2.5); if (!la) G.quitte = false; else if (!su && !G.quitte) commencer(); return; }
    if (e.ph === 'pari') { e.ph = 'trace'; dit('trace', 9000); return; }
    if (e.ph === 'carte') return suite();
    if (e.ph === 'trace') { let neuf = false; for (const d of G.dalles) if (!d.haut && hypot(p.x - d.m.userData.x, p.z - d.m.userData.z) < 2.3) { d.haut = true; neuf = true; } if (neuf) { o.son('pas'); montrer(); if (G.dalles.every(d => d.haut)) { fermer(-1); dit('debout', 10000); } } return; }
    if (e.ph === 'ouvert') { const b = but(); if (hypot(p.x - b[0], p.z - b[1]) < 3) arrive(); } }
  return {
    get actif() { return !!e; }, tient: false, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 7 : 0; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const P = M.vers; G = { est: 1 }; G.est = pres(P[0], P[1]).c > 0 ? 1 : -1; const L = M.ligne, [i0, i1] = M.arc, a = L[i0], b = L[i1], mi = [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2], dx = mi[0] - P[0], dz = mi[1] - P[1], l = hypot(dx, dz) || 1;
      G.w = [dx / l, dz / l]; G.but = P.slice(); G.ouest = [mi[0] + dx / l * 5, mi[1] + dz / l * 5]; G.chez = M.chez; G.longe = c => [a, b].map(q => { const v = c > 0 ? -1 : 1; return [q[0] + dx / l * 2.2 * v, q[1] + dz / l * 2.2 * v]; }); dessiner(); montrer(); if (o.place) o.place({ x: mi[0], z: mi[1], r: 9 }); return D = { nom: M.qui, x: G.chez[0], z: G.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche() {}, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || !G.etoile.visible) return null; return { x: G.etoile.position.x, z: G.etoile.position.z, id: M.fait }; },
    etat() { if (!M || !G) return null; const p = o.pos, m = pres(p.x, p.z); return { sorte: 'mur', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: niv(), tour: e ? e.tour : 0, tours: TM[niv()], an: e ? e.an : null, cote: m.c > 0 ? 1 : -1, pres: m.d, levees: G.dalles.filter(d => d.haut).length, dalles: G.dalles.map(d => [d.m.userData.x, d.m.userData.z]), haut: G.dalles.reduce((s, d) => s + d.h, 0) / G.dalles.length, reste: G.hr, bute: !!(e && e.bute), butes: e ? e.butes : G.butes || 0,
      pari: e ? e.pari : G.pari === undefined ? null : G.pari, but: e && e.tour ? G.ouest : G.but, ouest: e && e.tour ? G.but : G.ouest, longe: G.longe(e ? e.cote : -1), chez: G.chez, pancarte: G.pancarte.visible ? G.ecrit : null, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); lever(false); G.quitte = true; montrer(); } }
  };
}

/* « secouer » (Tokyo): two small towers stand on a table that moves, in front of the pagoda ; one of them has a pillar hung in its middle. One pushes the stick left and right: the table follows the stick, and
 * each tower answers as a weight on a spring does (worked out, not drawn by hand). Shaken at the tower's own rhythm, the tower without a pillar sways wider and wider, and its golden tile drops ; the pillar,
 * which swings at a slower rhythm of its own, holds the other one back. Too fast or too slow, nothing falls, and a word says why.
 *   m: { sorte: 'secouer', qui, nom, fait, ici: [x, z] the middle of the table, depuis: [x, z] where one stands, chez: [x, z] the one who asks, textes }
 * 5: once. 8: twice ; the second time the pillar has changed tower and the towers are taller, so their rhythm is slower. 11: a bet first (how much will the top of the tower with a pillar have moved ?), and the two measures at the end. */
const ETAGE = .65, NET = [5, 7], PERIODE = [1.6, 2.4], SEUIL = [.36, .45, .55], COURSE = .12, ZETA = .04, MU = .3, ACCORD = .78, ZPIL = .3, ECARTT = 1.5, TSEC = [1, 2, 1];      // a storey (m) ; storeys and period (s) of the towers, first and second time ; the sway of the top at which the tile drops, by level (m) ; how far the table goes (m) ; the tower's own damping ; the pillar: its weight against the tower's, its rhythm against the tower's, its damping ; half the gap between the towers ; how many times, by level
function sorteSecouer(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0, ax = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 8000) => { const x = M.textes[k]; if (x) o.dire(x, ms); };
  const ou = (k, u, h) => [M.ici[0] + G.r[0] * (k * ECARTT + u), h, M.ici[1] + G.r[1] * (k * ECARTT + u)];      // a place above the table: tower k (-1 left, 1 right), u metres to the right of its foot, h metres up
  function dessiner() { const S = o.S(), y0 = S.haut(M.ici[0], M.ici[1]), mat = c => new T.MeshLambertMaterial({ color: c }), cap = atan2(G.r[0], G.r[1]); G.y = y0 + .3;
    const boite = (l, h, p, c, ou2) => { const m = new T.Mesh(new T.BoxGeometry(l, h, p), mat(c)); m.castShadow = true; (ou2 || g).add(m); return m; };
    G.table = new T.Group(); G.table.rotation.y = cap - PI / 2; g.add(G.table); boite(ECARTT * 2 + 3.4, .3, 3, '#8d6e4f', G.table).position.y = .15;      // the table's long side lies along « r »
    const regle = new T.Group(); regle.rotation.y = cap - PI / 2; regle.position.set(M.ici[0] - G.f[0] * 1.9, y0 + .03, M.ici[1] - G.f[1] * 1.9); g.add(regle); for (let i = -8; i <= 8; i++) boite(.25, .06, .5, i % 2 ? '#20243c' : '#fff', regle).position.x = i * .25;      // a ruler that does not move, in front of the table: one sees the table go
    G.tours = [-1, 1].map(k => { const etages = []; for (let i = 0; i < NET[1]; i++) { const q = new T.Group(), l = .36 - i * .015; for (const [a, b] of [[-1, -1], [1, -1], [-1, 1], [1, 1]]) boite(.09, ETAGE, .09, '#b3402e', q).position.set(a * l, ETAGE / 2, b * l); const toit = boite(1.3 - i * .05, .11, 1.3 - i * .05, '#3d4a57', q); toit.position.y = ETAGE; q.rotation.y = cap; g.add(q); etages.push(q); }
      const tuile = new T.Mesh(new T.ConeGeometry(.2, .42, 4), new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#6b4a00' })); tuile.castShadow = true; g.add(tuile);
      const pilier = new T.Mesh(new T.CylinderGeometry(.1, .1, 1, 10), mat('#fff6dc')); g.add(pilier); const poids = new T.Mesh(new T.SphereGeometry(.24, 14, 10), mat('#1f3fa8')); g.add(poids); return { k, etages, tuile, pilier, poids, y: 0, vy: 0, p: 0, vp: 0, max: 0, chute: null }; });
    const d = new T.Mesh(new T.CylinderGeometry(.8, .8, .05, 24), mat('#ffc93c')); d.position.set(M.depuis[0], S.haut(M.depuis[0], M.depuis[1]) + .04, M.depuis[1]); g.add(d); G.disque = d;
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); G.etoile.position.set(d.position.x, d.position.y + 2.6, d.position.z); g.add(G.etoile);
    G.x = 0; G.tour = 0; poser(0); placer(); }
  const avec = k2 => (G.tour ? -1 : 1) === k2;      // which tower has the pillar: the right one first, the left one the second time
  // the towers are set for a time (0 or 1): storeys shown, pillar in one of them, tiles back on top, all at rest
  function poser(tour) { G.tour = tour; G.x = 0; for (const c of G.tours) { c.y = c.vy = c.p = c.vp = c.max = 0; c.chute = null; c.etages.forEach((q, i) => { q.visible = i < NET[tour]; }); c.pilier.visible = c.poids.visible = avec(c.k); c.tuile.visible = true; } }
  function placer() { const n = NET[G.tour], up = new T.Vector3(0, 1, 0); G.table.position.set(M.ici[0] + G.r[0] * G.x, G.y - .3, M.ici[1] + G.r[1] * G.x);
    for (const c of G.tours) { const u = c.y - G.x; c.etages.forEach((q, i) => { if (i >= n) return; const a = ou(c.k, G.x + u * sin(PI / 2 * i / n), G.y + i * ETAGE); q.position.set(a[0], a[1], a[2]); });
      if (!c.chute) { const a = ou(c.k, c.y, G.y + n * ETAGE + .27); c.tuile.position.set(a[0], a[1], a[2]); c.tuile.rotation.set(0, atan2(G.r[0], G.r[1]), 0); } else { const h = c.chute, a = ou(c.k, h.u, max(G.y + .25, h.h)); c.tuile.position.set(a[0], a[1], a[2]); c.tuile.rotation.z = h.r; }
      if (c.pilier.visible) { const haut = ou(c.k, c.y, G.y + n * ETAGE - .05), bas = ou(c.k, c.p, G.y + .45), v = new T.Vector3(bas[0] - haut[0], bas[1] - haut[1], bas[2] - haut[2]), l = v.length(); c.pilier.position.set((haut[0] + bas[0]) / 2, (haut[1] + bas[1]) / 2, (haut[2] + bas[2]) / 2); c.pilier.scale.set(1, l, 1); c.pilier.quaternion.setFromUnitVectors(up, v.multiplyScalar(-1 / l)); c.poids.position.set(bas[0], bas[1], bas[2]); } } }
  // one small step of time: the table goes after the stick, each tower is pulled back to its foot, and the pillar to the top it hangs from
  function pas(h, vers) { const P = PERIODE[G.tour], w = 2 * PI / P, wd = w * ACCORD, tau = .3 * P / 1.6, vx = (vers - G.x) / tau; G.x += vx * h;
    for (const c of G.tours) { let a = -w * w * (c.y - G.x) - 2 * ZETA * w * (c.vy - vx); if (avec(c.k)) { const f = wd * wd * (c.p - c.y) + 2 * ZPIL * wd * (c.vp - c.vy); a += MU * f; c.vp -= f * h; c.p += c.vp * h; } else { c.p = c.y; c.vp = c.vy; } c.vy += a * h; c.y += c.vy * h; } }
  function montrer() { if (!G) return; G.etoile.visible = G.disque.visible = !e && !o.su(M.fait); }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function secouer(tour) { poser(tour); e.tour = tour; e.ph = 'secoue'; e.t = 0; e.sens = 0; e.tr = 0; e.demis = []; e.td = 0; e.mot = ''; barre(); dit(tour ? 'secoue2' : niv() === 0 ? 'secoue0' : 'secoue', 10000); }
  function commencer() { const n = niv(), X = M.textes; e = { tour: 0, ph: 'secoue', pari: null, essais: 0, mesures: [] }; o.arret(); o.pos.x = M.depuis[0]; o.pos.z = M.depuis[1]; o.son('juste'); montrer();
    if (n === 2) { poser(0); e.ph = 'pari'; barre(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); secouer(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else secouer(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); secouer(1); }
  const classe = (a, b) => a < b * 1.3 ? 0 : a < b * 2 ? 1 : 2;      // how much less the tower with a pillar moved: as much, a little less, at least twice less
  function arrive() { const n = niv(), X = M.textes, [a, b] = e.mesures[e.mesures.length - 1];
    if (e.tour + 1 < TSEC[n]) { e.ph = 'carte'; o.son('fete'); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); return; }
    const v = classe(a, b), p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.sans + ' ' + round(a * 100) + '. ' + X.avec + ' ' + round(b * 100) + '. ' + X['v' + v] + ' ' + (p === null ? '' : p === v ? X.pariJuste : X.pariFaux);
    G.mesure = [a, b]; G.pari = p; G.essais = e.essais; e = null; o.tete.set(o.tete.get(), -.16); o.barre('', null); o.gagner(M.fait); montrer(); if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); poser(0); } montrer(); }
    const joue = !!e && (e.ph === 'secoue' || e.ph === 'tombe') && !occupe, vers = joue && e.ph === 'secoue' ? max(-1, min(1, ax)) * COURSE : 0;
    for (let r = min(.1, dt); r > 1e-6; r -= 1 / 120) pas(min(r, 1 / 120), vers);
    for (const c of G.tours) if (c.chute) { const h = c.chute; h.v -= 9.8 * dt; h.h += h.v * dt; if (h.h > G.y + .25) { h.u += h.vu * dt; h.r += h.vu * dt * 3; } }
    placer();
    if (e && hypot(p.x - M.ici[0], p.z - M.ici[1]) > 60) { e = null; o.barre('', null); poser(0); montrer(); return; }
    if (e && e.ph !== 'carte') { o.arret(); p.x = M.depuis[0]; p.z = M.depuis[1]; o.tete.set(atan2(G.f[0], -G.f[1]), .14); }      // one stands on the disc, and looks at the two towers
    if (occupe) return;
    if (!e) { const la = hypot(p.x - M.depuis[0], p.z - M.depuis[1]) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    if (e.ph === 'pari') return secouer(0);
    if (e.ph === 'carte') return suite();
    if (e.ph === 'tombe') { e.t += dt; if (e.t > 3) arrive(); return; }
    // one shakes: the rhythm of the stick is read from its turns, and a word says whether it is the tower's
    e.t += dt; const s = ax > .3 ? 1 : ax < -.3 ? -1 : 0; if (s && s !== e.sens) { if (e.sens) { e.demis.push(e.t - e.tr); if (e.demis.length > 3) e.demis.shift(); o.son('pas'); } e.sens = s; e.tr = e.t; }
    for (const c of G.tours) { const u = abs(c.y - G.x); c.max = max(c.max, u); if (!c.chute && u > SEUIL[n]) { c.chute = { u: c.y, h: G.y + NET[G.tour] * ETAGE + .27, v: 1.5, vu: (c.y > G.x ? 1 : -1) * 1.6, r: 0 }; } }
    const sans = G.tours.find(c => !avec(c.k)), pil = G.tours.find(c => avec(c.k));
    if (sans.chute) { e.ph = 'tombe'; e.t = 0; e.mesures.push([sans.max, pil.max]); o.son('juste'); dit('tombe', 6000); return; }
    if (e.t - e.td > 5) { e.td = e.t; const d = e.demis, vieux = e.t - e.tr > 2.5, k = d.length < 2 || vieux ? 0 : d.reduce((a, b) => a + b, 0) / d.length / (PERIODE[G.tour] / 2), mot = !k ? 'rien' : k < .82 ? 'vite' : k > 1.22 ? 'lent' : 'bon'; if (mot === 'vite' || mot === 'lent') { e.essais++; if (e.mot !== mot) o.son('non'); } e.mot = mot; e.rythme = k; dit(mot, 6000); } }
  return {
    get actif() { return !!e; }, get tient() { return !!e && e.ph !== 'carte'; }, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 13 : 0; }, videTenu: 13,
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; ax = 0; if (!M) return null; g = new T.Group(); o.scene().add(g);
      const dx = M.ici[0] - M.depuis[0], dz = M.ici[1] - M.depuis[1], l = hypot(dx, dz) || 1; G = { f: [dx / l, dz / l] }; G.r = [-G.f[1], G.f[0]]; dessiner(); montrer(); if (o.place) o.place({ x: (M.ici[0] + M.depuis[0]) / 2, z: (M.ici[1] + M.depuis[1]) / 2, r: l / 2 + 3 }); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az, x) { ax = x || 0; return !!e; }, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || e) return null; return { x: M.depuis[0], z: M.depuis[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(), u = G.tours.map(c => c.y - G.x); return { sorte: 'secouer', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, tour: e ? e.tour : 0, tours: TSEC[n], periode: PERIODE[G.tour], seuil: SEUIL[n], table: G.x, u, max: G.tours.map(c => c.max), tuiles: G.tours.map(c => !c.chute), pilier: G.tours.findIndex(c => avec(c.k)), etages: NET[G.tour], mot: e ? e.mot : '', rythme: e ? e.rythme || 0 : 0, essais: e ? e.essais : G.essais || 0,
      pari: e ? e.pari : G.pari === undefined ? null : G.pari, mesure: e && e.mesures.length ? e.mesures[e.mesures.length - 1] : G.mesure || null, disque: M.depuis, chez: M.chez, ici: M.ici, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); poser(0); G.quitte = true; montrer(); } }
  };
}

/* « cap » (Beijing): the palace is built on one line from south to north: whoever keeps the needle of the compass on N walks into the middle of each gate without looking for it.
 * One steps on a disc on that line, far from a gate. At 8 and 11 the eyes are on the ground (one sees the paving and the compass, not the gate): the stick turns and walks. A ribbon is laid behind one's steps.
 * At the gate's line the eyes lift: a lantern stands on the middle line, and one sees how far beside it one has come. Too far: a word says which way the needle had turned, and one starts again from the disc.
 *   m: { sorte: 'cap', qui, nom, fait, axe: x of the middle line (the city's metres), legs: [{ de: z of the disc, a: z of the line where the eyes lift, porte: [x, z] where one walks next }…], chez: [x, z], textes }
 * 5: one leg, eyes free: keep N on top and walk ; one ends in the middle door. 8: two legs, eyes down ; the second twice as long, starting turned the other way. 11: a bet first (10 degrees off, how far beside ?), one leg, then the gap measured and the angle it makes. */
const TOLC = [6, 5, 4.5], TC = [1, 2, 1], VITC = 3.4, BAS = -.62, OEILC = 1.5;      // how far beside the middle still counts, by level (m) ; how many legs ; walking speed with the eyes down (m/s) ; how far down one looks
function sorteCap(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0, man = [0, 0];
  const niv = () => min(2, o.niveau()), dit = (k, ms = 8000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, leg = () => M.legs[e ? e.leg : 0], sens = L => L.a < L.de ? -1 : 1;
  function dessiner() { const S = o.S(), mat = c => new T.MeshLambertMaterial({ color: c }); G.disques = M.legs.map(L => { const d = new T.Mesh(new T.CylinderGeometry(.9, .9, .05, 24), mat('#ffc93c')); d.position.set(M.axe, S.haut(M.axe, L.de) + .04, L.de); g.add(d); return d; });
    G.lanterne = new T.Group(); const pied = new T.Mesh(new T.CylinderGeometry(.09, .09, 2.2, 8), mat('#7a1f1f')); pied.position.y = 1.1; const feu = new T.Mesh(new T.SphereGeometry(.42, 14, 10), new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#a86a00' })); feu.position.y = 2.5; G.lanterne.add(pied, feu); G.lanterne.visible = false; g.add(G.lanterne);
    G.ruban = new T.Group(); g.add(G.ruban); G.matRuban = mat('#d7263d'); G.bout = new T.Mesh(new T.BoxGeometry(.22, .04, 1), G.matRuban); G.bout.visible = false; g.add(G.bout);      // the ribbon's end, unrolling just ahead of the feet: walking is felt
    // the compass held in the hands, large in the lower middle of the view while the eyes are down: a dial that turns (N in red), under a fixed mark
    { const c = document.createElement('canvas'); c.width = c.height = 256; const x = c.getContext('2d'); x.translate(128, 128); x.fillStyle = '#fff6dc'; x.beginPath(); x.arc(0, 0, 124, 0, 2 * PI); x.fill(); x.lineWidth = 8; x.strokeStyle = '#20243c'; x.stroke();
      for (let i = 0; i < 16; i++) { x.save(); x.rotate(i * PI / 8); x.fillStyle = '#20243c'; x.fillRect(-2, -118, 4, i % 4 ? 12 : 22); x.restore(); } x.fillStyle = '#d7263d'; x.beginPath(); x.moveTo(0, -70); x.lineTo(16, 0); x.lineTo(-16, 0); x.fill(); x.fillStyle = '#20243c'; x.beginPath(); x.moveTo(0, 70); x.lineTo(16, 0); x.lineTo(-16, 0); x.fill();
      x.fillStyle = '#d7263d'; x.font = 'bold 44px sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText('N', 0, -92);
      const bm = op => new T.MeshBasicMaterial({ ...op, transparent: true, depthTest: false, depthWrite: false }); G.main = new T.Group(); G.main.rotation.order = 'YXZ'; G.cadran = new T.Mesh(new T.CircleGeometry(.17, 40), bm({ map: new T.CanvasTexture(c) })); G.cadran.position.set(0, -.2, -1); G.cadran.renderOrder = 998;
      const rep = new T.Shape(); rep.moveTo(0, -.045); rep.lineTo(.035, .02); rep.lineTo(-.035, .02); const repere = new T.Mesh(new T.ShapeGeometry(rep), bm({ color: '#20243c' })); repere.position.set(0, -.2 + .2, -1); repere.renderOrder = 999; G.main.add(G.cadran, repere); G.main.visible = false; g.add(G.main); }
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); g.add(G.etoile); }
  const vider = () => { while (G.ruban.children.length) { const m = G.ruban.children.pop(); m.geometry.dispose(); } };
  function montrer() { if (!G) return; const su = o.su(M.fait), S = o.S(), i = e ? e.leg : 0, L = M.legs[i]; G.disques.forEach((d, k) => { d.visible = !su && k === i && (!e || e.ph === 'va'); });
    let q = null; if (!su) { if (!e || e.ph === 'va') q = [M.axe, L.de]; else if (e.ph === 'passe') q = L.porte; } G.etoile.visible = !!q; if (q) G.etoile.position.set(q[0], S.haut(q[0], q[1]) + 2.6, q[1]); }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  // one leg begins: one stands on the disc, turned away from the north
  function partir(i) { const L = M.legs[i], S = o.S(); e.leg = i; e.ph = 'marche'; e.cap = i ? -2.3 : 1.4; e.tt = 0; e.t = 0; e.pose = [M.axe, L.de]; e.ecart = null; vider(); G.lanterne.visible = false; o.arret(); o.pos.x = M.axe; o.pos.z = L.de; barre(); montrer(); dit(niv() === 0 ? 'marche0' : i ? 'marche2' : 'marche', 11000); }
  function commencer() { const n = niv(), X = M.textes; e = { leg: 0, ph: 'marche', pari: null, essais: 0, mesures: [] }; o.son('juste');
    if (n === 2) { e.ph = 'pari'; o.arret(); barre(); montrer(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); partir(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else partir(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); partir(1); }
  // the line of the gate is reached: the eyes lift, the lantern shows the middle, and the gap is said
  function juger() { const L = leg(), n = niv(), p = o.pos, S = o.S(), ec = p.x - M.axe, bon = abs(ec) <= TOLC[n]; e.ecart = ec; e.long = abs(L.a - L.de); e.t = 0; e.mesures.push([abs(ec), e.long]); G.lanterne.position.set(M.axe, S.haut(M.axe, L.a), L.a); G.lanterne.visible = true;
    if (bon) { e.ph = 'passe'; o.son('fete'); if (n > 0) o.tete.set(sens(L) < 0 ? 0 : PI, -.16); dit(n === 0 ? 'bon0' : 'bon', 9000); } else { e.ph = 'rate'; e.essais++; o.son('non'); dit((ec * sens(L) < 0 ? 'est' : 'ouest') + (n === 0 ? '0' : ''), 9000); } montrer(); }
  function arrive() { const n = niv(), X = M.textes, [ec, long] = e.mesures[e.mesures.length - 1];
    if (e.leg + 1 < TC[n]) { e.ph = 'carte'; o.barre('', null); montrer(); o.son('fete'); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); return; }
    const deg = round(atan2(ec, long) * 180 / PI), p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + round(ec) + '. ' + X.angle + ' ' + deg + '. ' + X.dix + ' ' + (p === null ? '' : p === 1 ? X.pariJuste : X.pariFaux);
    G.mesure = [ec, long]; G.pari = p; G.essais = e.essais; e = null; o.barre('', null); o.gagner(M.fait); G.lanterne.visible = false; montrer(); if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function ruban(p) { const a = e.pose, l = hypot(p.x - a[0], p.z - a[1]); if (l < 1.2 || G.ruban.children.length > 160) return; const S = o.S(), m = new T.Mesh(new T.BoxGeometry(.22, .04, l), G.matRuban); m.position.set((a[0] + p.x) / 2, S.haut(p.x, p.z) + .05, (a[1] + p.z) / 2); m.rotation.y = atan2(p.x - a[0], p.z - a[1]); G.ruban.add(m); e.pose = [p.x, p.z]; }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), S = o.S(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); vider(); G.lanterne.visible = false; } montrer(); }
    if (e && hypot(p.x - M.axe, p.z - leg().de) > 260) { e = null; o.barre('', null); vider(); G.lanterne.visible = false; montrer(); return; }
    const tenu = !!e && n > 0 && (e.ph === 'marche' || e.ph === 'rate' || e.ph === 'pari'); if (!tenu || e.ph !== 'marche' || occupe) { G.main.visible = false; G.bout.visible = false; }
    if (tenu && !occupe && e.ph === 'marche') {      // eyes on the ground: the stick turns (slowly at first, so that a short push turns a little) and walks
      const [az, ax] = man; e.tt = abs(ax) > .2 ? e.tt + dt : 0; e.cap += ax * min(1, .08 + e.tt * 1.6) * 1.5 * dt; if (az > .2) { const X = p.x + sin(e.cap) * VITC * az * dt, Z = p.z - cos(e.cap) * VITC * az * dt; if (S.passe(p.x, p.z, p.y, X, Z, .35)) { p.x = X; p.z = Z; } } o.arret(); o.tete.set(e.cap, BAS);
      G.main.visible = true; G.main.position.set(p.x, S.haut(p.x, p.z) + OEILC, p.z); G.main.rotation.set(BAS, -e.cap, 0); G.cadran.rotation.z = e.cap;
      const a = e.pose, bx = p.x + sin(e.cap) * 1.1, bz = p.z - cos(e.cap) * 1.1, l = hypot(bx - a[0], bz - a[1]); G.bout.visible = l > .3; G.bout.scale.z = max(.01, l); G.bout.position.set((a[0] + bx) / 2, S.haut(p.x, p.z) + .05, (a[1] + bz) / 2); G.bout.rotation.y = atan2(bx - a[0], bz - a[1]); }
    else if (tenu) { G.main.visible = false; G.bout.visible = false; o.arret(); e.t += occupe ? 0 : dt; if (e.ph === 'rate' && e.t >= 0) { const L2 = leg(), vers = atan2(M.axe - p.x, -(L2.a - sens(L2) * 6 - p.z)); let d = vers - e.cap; d = atan2(sin(d), cos(d)); e.cap += d * min(1, dt * 2.2); }      /* missed: the eyes lift, and the head turns to the lantern: one sees how far it is */
      o.tete.set(e.cap === undefined ? 0 : e.cap, e.ph === 'rate' ? max(BAS, -.05 - max(0, .57 - e.t)) : BAS); }
    if (occupe) return;
    if (!e) { const la = hypot(p.x - M.axe, p.z - M.legs[0].de) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    if (e.ph === 'pari') return partir(0);
    if (e.ph === 'carte') return suite();
    const L = leg();
    if (e.ph === 'va') { if (hypot(p.x - M.axe, p.z - L.de) < .9) partir(e.leg); return; }
    if (e.ph === 'marche') { ruban(p); if ((p.z - L.a) * sens(L) >= 0) juger(); else if (n === 0 && abs(p.x - M.axe) > 40) { e.ph = 'va'; vider(); montrer(); dit('loin', 8000); } return; }
    if (e.ph === 'rate') { if (n === 0) { e.ph = 'passe'; montrer(); return; } if (e.t > 5.5) o.voile(M.textes.encore, () => { if (!e) return; partir(e.leg); }); if (e.t > 5.5) e.t = -99; return; }
    if (e.ph === 'passe') { if (hypot(p.x - L.porte[0], p.z - L.porte[1]) < 2.6) arrive(); } }
  return {
    get actif() { return !!e; }, get tient() { return !!e && niv() > 0 && (e.ph === 'marche' || e.ph === 'rate' || e.ph === 'pari'); }, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 3.2 : 0; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; man = [0, 0]; if (!M) return null; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az, ax) { man = [az || 0, ax || 0]; return !!e; }, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || !G.etoile.visible) return null; return { x: G.etoile.position.x, z: G.etoile.position.z, id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(), L = M.legs[e ? e.leg : 0]; return { sorte: 'cap', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, leg: e ? e.leg : 0, legs: TC[n], tol: TOLC[n], axe: M.axe, de: L.de, a: L.a, porte: L.porte, cap: e && e.cap !== undefined ? e.cap : null, ecart: e ? e.ecart : null, yeux: !!e && n > 0 && e.ph === 'marche', boussole: !!G.main && G.main.visible, ruban: G.ruban.children.length, lanterne: G.lanterne.visible, essais: e ? e.essais : G.essais || 0,
      pari: e ? e.pari : G.pari === undefined ? null : G.pari, mesure: e && e.mesures.length ? e.mesures[e.mesures.length - 1] : G.mesure || null, chez: M.chez, auto: 99 }; },
    fin() { if (e) { if (niv() > 0) o.tete.set(o.tete.get(), -.16); e = null; o.barre('', null); vider(); G.lanterne.visible = false; G.quitte = true; montrer(); } }
  };
}

/* « empiler » (Shanghai): on the old quay the stone houses of a hundred years ago ; across the river the glass towers. How many old houses, one on the other, make a tower ? One measures it with the eyes.
 * One stands on a disc on the quay, feet held. A copy of the old hotel flies over the river and lands beside the tower, at the tower's own distance (so that the eye compares truly). The stick lifts the gaze, and a gold bar
 * shows its height on pile and tower: stopped on the roof of the pile, another copy lands on it. When the pile is as high as it can go, one stops the bar on the tower's top. Stopped there too early: a red bar shows where the pile ends on the tower.
 *   m: { sorte: 'empiler', qui, nom, fait, ici: [x, z], chez: [x, z], unite: { x, z, h } the real old house (h: its top, metres), tours: [{ x, z, h, cote: -1 | 1 which side the pile stands }…], textes }
 * 5: the first tower, each step spoken. 8: both towers. 11: a bet first, the tall tower, then the count and what is left over. The pile and the bar are drawn over everything (invented for the game). */
const TE = [[0], [0, 1], [1]], TOLE = [30, 24, 20], LARG = 60, ECARTE = 112;      // which towers by level ; how near the bar must stop (m) ; width of a copy (m) ; pile to tower (m)
function sorteEmpiler(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0, man = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 9000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, u = () => M.unite.h;
  const dessus = (c, ordre) => { const m = new T.MeshBasicMaterial({ color: c, transparent: true, depthTest: false, depthWrite: false }); m.ordre = ordre; return m; };
  // where a tower's pile stands, and how one looks at it from the disc
  function lieu(k) { const q = M.tours[k], dx = q.x - M.ici[0], dz = q.z - M.ici[1], d = hypot(dx, dz), b = atan2(dx, -dz), da = ECARTE / d * q.cote; return { d, b, h: q.h, plein: floor(q.h / u()), pile: [M.ici[0] + d * sin(b + da), M.ici[1] - d * cos(b + da)], vue: b + da / 2, milieu: [M.ici[0] + d * sin(b + da / 2), M.ici[1] - d * cos(b + da / 2)] }; }
  function copie() { const c = new T.Group(), h = u(), corps = new T.Mesh(new T.BoxGeometry(LARG, h * .8, 26), dessus('#e9d8b0')); corps.position.y = h * .4; const bande = new T.Mesh(new T.BoxGeometry(LARG + 2, h * .05, 27), dessus('#8a6a3a')); bande.position.y = h * .025; const toit = new T.Mesh(new T.ConeGeometry(17, h * .2, 4), dessus('#2f9d6b')); toit.position.y = h * .9; toit.rotation.y = PI / 4; c.add(corps, bande, toit); return c; }
  function dessiner() { const S = o.S(), mat = c => new T.MeshLambertMaterial({ color: c }); const d = new T.Mesh(new T.CylinderGeometry(.9, .9, .05, 24), mat('#ffc93c')); d.position.set(M.ici[0], S.haut(M.ici[0], M.ici[1]) + .04, M.ici[1]); g.add(d); G.disque = d;
    const f = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; f[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(f, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); G.etoile.position.set(M.ici[0], S.haut(M.ici[0], M.ici[1]) + 2.6, M.ici[1]); g.add(G.etoile);
    G.oeil = S.haut(M.ici[0], M.ici[1]) + 1.5; G.piles = M.tours.map(() => { const p = new T.Group(); g.add(p); return p; }); G.n = M.tours.map(() => 0);
    G.cadre = new T.LineSegments(new T.EdgesGeometry(new T.BoxGeometry(34, u(), 70)), new T.LineBasicMaterial({ color: '#ffc93c', depthTest: false, transparent: true })); G.cadre.position.set(M.unite.x, u() / 2, M.unite.z); G.cadre.renderOrder = 40; G.cadre.visible = false; g.add(G.cadre);
    G.vol = copie(); G.vol.visible = false; g.add(G.vol); G.vol.traverse(m => { m.renderOrder = 60; });
    G.barre = new T.Mesh(new T.BoxGeometry(ECARTE * 2.1, 8, 8), dessus('#ffc93c')); G.barre.renderOrder = 80; G.barre.visible = false; g.add(G.barre); G.rouge = new T.Mesh(new T.BoxGeometry(ECARTE * 2.1, 8, 8), dessus('#e5484d')); G.rouge.renderOrder = 79; G.rouge.visible = false; g.add(G.rouge);
    const cv = document.createElement('canvas'); cv.width = cv.height = 128; G.toile = cv; G.tex = new T.CanvasTexture(cv); G.nombre = new T.Sprite(new T.SpriteMaterial({ map: G.tex, depthTest: false, transparent: true })); G.nombre.scale.set(104, 104, 1); G.nombre.renderOrder = 90; G.nombre.visible = false; g.add(G.nombre); }
  function ecrire(n) { const c = G.toile.getContext('2d'); c.clearRect(0, 0, 128, 128); c.fillStyle = '#1d2340'; c.beginPath(); c.arc(64, 64, 58, 0, 7); c.fill(); c.fillStyle = '#ffc93c'; c.font = 'bold 84px sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(String(n), 64, 70); G.tex.needsUpdate = true; }
  function vider(k) { const p = G.piles[k]; while (p.children.length) p.remove(p.children[0]); G.n[k] = 0; }
  // one more copy on the pile of tower k (it comes down from above)
  function poser(k) { const L = lieu(k), c = copie(), n = G.n[k]; c.position.set(L.pile[0], n * u(), L.pile[1]); c.rotation.y = -L.vue; c.traverse(m => { m.renderOrder = 50 + n; }); c.chute = 130; G.piles[k].add(c); G.n[k] = n + 1; ecrire(n + 1); const cote = M.tours[k].cote, da = (ECARTE * .5 + 90) / L.d * cote; G.nombre.position.set(M.ici[0] + L.d * sin(L.b + cote * ECARTE / L.d + da), (n + .5) * u(), M.ici[1] - L.d * cos(L.b + cote * ECARTE / L.d + da)); G.nombre.visible = true; }
  function montrer() { if (!G) return; const su = o.su(M.fait); G.disque.visible = !su && !e; G.etoile.visible = !su && !e; }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function finir() { if (!G) return; G.barre.visible = G.rouge.visible = G.cadre.visible = G.vol.visible = G.nombre.visible = false; M.tours.forEach((q, k) => vider(k)); }
  // tower number i of this level begins: the copy flies to its foot (from the old house the first time, from the first pile then)
  function partir(i) { const k = TE[niv()][i], L = lieu(k), de = i ? lieu(TE[niv()][i - 1]).pile : [M.unite.x, M.unite.z]; e.i = i; e.k = k; e.ph = 'prend'; e.t = 0; e.de = de; e.l0 = o.tete.get(); e.p = .05; e.repos = 0; e.tt = 0; G.rouge.visible = false; G.barre.visible = false; G.cadre.visible = !i; barre(); montrer(); dit(i ? 'prend2' : 'prend', 8000); }
  function commencer() { const n = niv(), X = M.textes; e = { i: 0, k: 0, ph: 'prend', pari: null, essais: 0 }; finir(); o.son('juste'); o.arret(); o.pos.x = M.ici[0]; o.pos.z = M.ici[1];
    if (n === 2) { e.ph = 'pari'; barre(); montrer(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); partir(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else partir(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); partir(e.i + 1); }
  function reussi() { const n = niv(), X = M.textes; o.son('fete'); G.barre.visible = false;
    if (e.i + 1 < TE[n].length) { e.ph = 'carte'; o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); return; }
    const p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + (p === 1 ? X.pariJuste : X.pariFaux); G.compte = G.n.slice(); G.pari = p; G.essais = e.essais; e = null; o.tete.set(o.tete.get(), -.16); o.barre('', null); o.gagner(M.fait); montrer();
    const fermer = () => { finir(); o.fermer(); }; if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', fermer]] }); }
  const tour = (a, b, k) => a + atan2(sin(b - a), cos(b - a)) * k, doux = k => k * k * (3 - 2 * k);
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(); t += dt; G.etoile.rotation.y = t * 1.5;
    for (const pile of G.piles) for (const c of pile.children) if (c.chute > 0) { c.chute = max(0, c.chute - dt * 320); c.position.y = (c.parent.children.indexOf(c)) * u() + c.chute; if (!c.chute) o.son('pas'); }
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); finir(); } montrer(); }
    if (!e) { if (occupe) return; const la = hypot(p.x - M.ici[0], p.z - M.ici[1]) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    o.arret(); p.x = M.ici[0]; p.z = M.ici[1];
    if (e.ph === 'carte') { const L = lieu(e.k); o.tete.set(L.vue, .2); if (!occupe) suite(); return; }
    if (e.ph === 'pari') { if (!occupe) partir(0); return; }
    const L = lieu(e.k), H = u();
    if (e.ph === 'prend') { if (!occupe) e.t += dt; const a = e.t, vers = atan2(e.de[0] - p.x, -(e.de[1] - p.z)), d0 = hypot(e.de[0] - p.x, e.de[1] - p.z), T1 = e.i ? .8 : 1.4, T2 = e.i ? 1 : 2.6, T3 = 3;
      if (a < T1) o.tete.set(tour(e.l0, vers, doux(a / T1)), e.i ? .1 : .06);
      else if (a < T2) o.tete.set(vers, e.i ? .1 : .06);
      else { const k = doux(min(1, (a - T2) / T3)), x = e.de[0] + (L.pile[0] - e.de[0]) * k, z = e.de[1] + (L.pile[1] - e.de[1]) * k, y = sin(k * PI) * 160; G.cadre.visible = false; G.vol.visible = k < 1; G.vol.position.set(x, y, z); G.vol.rotation.y = -atan2(x - p.x, -(z - p.z)); o.tete.set(tour(vers, L.vue, k), atan2(y + H / 2 - G.oeil, d0 + (L.d - d0) * k) * .8 + .05 * k);
        if (k >= 1) { G.vol.visible = false; vider(e.k); poser(e.k); G.piles[e.k].children[0].chute = 0; e.ph = 'empile'; e.p = .012; e.repos = 0; e.vu = null; G.barre.visible = true; dit(n === 0 ? 'empile0' : e.i ? 'empile2' : 'empile', 8000); } }
      return; }
    // stacking: the stick lifts the gaze ; the bar is where one looks, on pile and tower
    if (!occupe) { const az = man; e.tt = abs(az) > .2 ? e.tt + dt : 0; e.p = max(-.02, min(.56, e.p + az * min(1, .12 + e.tt * 1.3) * .17 * dt)); e.repos = abs(az) > .2 ? 0 : e.repos + dt; }
    const hy = G.oeil + L.d * tan(e.p), nb = G.n[e.k], toit = nb * H, tol = TOLE[n]; e.hy = hy; o.tete.set(L.vue, e.p); G.barre.position.set(L.milieu[0], hy, L.milieu[1]); G.barre.rotation.y = -L.vue;
    if (e.rouge > 0) { e.rouge -= dt; if (e.rouge <= 0) G.rouge.visible = false; }
    if (occupe) return;
    if (e.repos > .45 && e.vu !== nb + ':' + round(hy / 8)) {      // the bar has stopped: on the tower's top, on the roof of the pile, or elsewhere
      const plein = nb >= L.plein;
      if (abs(hy - L.h) < tol || (plein && abs(hy - toit) < tol)) { e.vu = nb + ':' + round(hy / 8); if (plein) return reussi(); e.essais++; o.son('non'); G.rouge.position.set(L.milieu[0], toit, L.milieu[1]); G.rouge.rotation.y = -L.vue; G.rouge.visible = true; e.rouge = 6; dit('manque', 9000); }
      else if (abs(hy - toit) < tol) { e.vu = (nb + 1) + ':' + round(hy / 8); poser(e.k); o.son('juste'); if (n === 0 && nb + 1 >= L.plein) dit('sommet0', 9000); else if (n > 0 && nb + 1 === 3) dit('quand', 7000); } } }
  return {
    get actif() { return !!e; }, get tient() { return !!e; }, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 13 : 0; }, videTenu: 13,
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; man = 0; if (!M) return null; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az) { man = az || 0; return !!e; }, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || e) return null; return { x: M.ici[0], z: M.ici[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(), k = e ? e.k : TE[n][0], L = lieu(k); return { sorte: 'empiler', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, i: e ? e.i : 0, tours: TE[n].length, k, n: G.n[k], plein: L.plein, unite: u(), sommet: L.h, toit: G.n[k] * u(), hy: e && e.hy !== undefined ? e.hy : null, tol: TOLE[n], loin: round(L.d), rouge: G.rouge.visible, barre: G.barre.visible,
      essais: e ? e.essais : G.essais || 0, pari: e ? e.pari : G.pari === undefined ? null : G.pari, compte: G.compte || null, ici: M.ici, chez: M.chez, auto: 99 }; },
    fin() { if (e) { o.tete.set(o.tete.get(), -.16); e = null; o.barre('', null); finir(); G.quitte = true; montrer(); } }
  };
}

/* « charger » (Wenzhou): a boat to load at the quay of the island. A loaded boat sinks ; loaded on one side it leans, and the water comes in over the edge. One holds the crane: the stick carries the crate over the deck,
 * left or right of the mast, and pulled down it sets the crate. The boat (seen from behind, from the quay) sinks a little with each crate, towards the red line on its hull, and its mast leans to the heavier side:
 * weight times distance from the middle, on each side. The edge under water: the crate slides off and comes back. Past the red line: the crane takes the crate back. Full and upright: the stick pushed up, and the boat leaves.
 *   m: { sorte: 'charger', qui, nom, fait, ici: [x, z] the disc, vers: [x, z] from the disc to the water (any length), loin: disc to stern (m), eau: height of the water's surface (the terrain only knows the river bed), pres: how far towards the water one is carried to look (m, the bank may not be walkable), chez: [x, z], textes }
 * 5: four crates, left or right only ; it leaves by itself when full and upright. 8: twice: like crates and one too many, then big crates that weigh two. 11: a bet on where a small crate balances a big one, then the lean measured.
 * The boat and its numbers are imagined (see sources.md). */
const LB = 11, DEMI = 2.5, FRANC = 1, TRAIT = .6, KP = .08, RECULB = 8.5, COTE5 = 1.3, MAT = .55;      // boat length, half width, deck above the water when empty, how far it may sink (m) ; lean per unit of weight times metre (rad) ; disc to stern ; where crates go at 5 ; half width kept by the mast
const ECH = 1.12;      // the boat is drawn this much larger than its own metres, to be read from the bank
const TAS = [[[1, 1, 1, 1]], [[1, 1, 1, 1, 1, 1, 1], [2, 1, 1, 2]], [[1, 2, 1]]], CAP = [4, 6, 6], TOLP = [.09, .07, .045];      // the heap by level and round ; how much the boat holds ; how upright it must be to leave (rad)
function sorteCharger(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0, man = [0, 0];
  const niv = () => min(2, o.niveau()), dit = (k, ms = 9000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, mat = c => new T.MeshLambertMaterial({ color: c });
  const boite = (w, h, d, c) => new T.Mesh(new T.BoxGeometry(w, h, d), mat(c)), taille = w => w > 1 ? 1.25 : .85;
  function caisse(w) { const c = boite(taille(w), taille(w), taille(w), w > 1 ? '#b5651d' : '#e8b45a'), b = boite(taille(w) + .04, .12, taille(w) + .04, '#7a4a1a'); c.add(b); c.poids = w; return c; }
  function dessiner() { const S = o.S(), l = hypot(M.vers[0], M.vers[1]), f = [M.vers[0] / l, M.vers[1] / l], ici = M.ici; G.f = f; G.lacet = atan2(f[0], -f[1]); G.sol = S.haut(ici[0], ici[1]);
    const loin = M.loin || RECULB, pres = M.pres || 0; G.vue = [ici[0] + f[0] * pres, ici[1] + f[1] * pres]; const cx = ici[0] + f[0] * (loin + LB * ECH / 2), cz = ici[1] + f[1] * (loin + LB * ECH / 2); G.eau = isFinite(M.eau) ? M.eau : S.haut(cx, cz); G.c = [cx, cz];
    const d = new T.Mesh(new T.CylinderGeometry(.9, .9, .05, 24), mat('#ffc93c')); d.position.set(ici[0], G.sol + .04, ici[1]); g.add(d); G.disque = d;
    const st = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; st[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(st, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); G.etoile.position.set(ici[0], G.sol + 2.6, ici[1]); g.add(G.etoile);
    // the boat: local z towards the bow, local x to the left of who looks from the quay ; « roulis » leans it
    G.bateau = new T.Group(); G.bateau.position.set(cx, G.eau, cz); G.bateau.rotation.y = atan2(f[0], f[1]); G.bateau.scale.setScalar(ECH); g.add(G.bateau); G.roulis = new T.Group(); G.bateau.add(G.roulis);
    const coque = boite(DEMI * 2, 1.7, LB, '#8a5a2b'); coque.position.y = FRANC - .85; G.roulis.add(coque); const proue = boite(DEMI * 1.42, 1.7, DEMI * 1.42, '#8a5a2b'); proue.rotation.y = PI / 4; proue.position.set(0, FRANC - .85, LB / 2); G.roulis.add(proue);
    const pont = boite(DEMI * 2 - .3, .06, LB - .3, '#d9b77a'); pont.position.y = FRANC + .01; G.roulis.add(pont);
    for (const x of [-2, -1, 1, 2]) { const m = boite(.07, .02, LB - 1.4, '#ffffff'); m.position.set(x, FRANC + .05, -.3); G.roulis.add(m); }
    const bande = boite(DEMI * 2 + .06, .14, LB + .06, '#e5484d'); bande.position.y = FRANC - TRAIT; G.roulis.add(bande);      // the red line, all round the hull
    const mt = new T.Mesh(new T.CylinderGeometry(.13, .16, 7, 10), mat('#5a3a1a')); mt.position.set(0, FRANC + 3.5, 1.2); G.roulis.add(mt); const drapeau = boite(1.3, .7, .05, '#e5484d'); drapeau.position.set(.7, FRANC + 6.5, 1.2); G.roulis.add(drapeau);
    const trappe = boite(MAT * 2, .3, LB - 2.4, '#6b4a2a'); trappe.position.set(0, FRANC + .15, -.2); G.roulis.add(trappe);
    G.pont = new T.Group(); G.roulis.add(G.pont);
    // the crane stands on the quay: a post, an arm over the boat, a rope down to the crate
    const r = [-f[1], f[0]], px = G.vue[0] - r[0] * 3.6 + f[0] * 2, pz = G.vue[1] - r[1] * 3.6 + f[1] * 2, poteau = new T.Mesh(new T.CylinderGeometry(.2, .26, 9, 10), mat('#3f6b8a')); poteau.position.set(px, G.sol + 4.5, pz); g.add(poteau); G.haut = G.sol + 8.6;
    const bras = new T.Mesh(new T.CylinderGeometry(.14, .14, 1, 8), mat('#3f6b8a')), a0 = new T.Vector3(px, G.haut, pz), a1 = new T.Vector3(cx, G.haut, cz), v = a1.clone().sub(a0); bras.scale.y = v.length() + 2; bras.position.copy(a0).addScaledVector(v, .5); bras.quaternion.setFromUnitVectors(new T.Vector3(0, 1, 0), v.normalize()); g.add(bras);
    const travers = new T.Mesh(new T.CylinderGeometry(.12, .12, 5.4, 8), mat('#3f6b8a')); travers.rotation.z = PI / 2; travers.rotation.y = -atan2(r[1], r[0]); travers.position.set(cx, G.haut, cz); g.add(travers);
    G.corde = new T.Mesh(new T.CylinderGeometry(.03, .03, 1, 6), mat('#2b2b2b')); g.add(G.corde); G.pendue = new T.Group(); g.add(G.pendue); G.tas = new T.Group(); g.add(G.tas); G.r = r; }
  // where a point of the deck is in the world (sx metres to the right of who looks, lz along the boat), the boat as it leans and sinks now
  function lieu(sx, lz, h) { const v = new T.Vector3(-sx, FRANC + h, lz); G.roulis.updateWorldMatrix(true, false); return v.applyMatrix4(G.roulis.matrixWorld); }
  const somme = () => e.pose.reduce((a, c) => a + c[0], 0), couple = () => e.pose.reduce((a, c) => a + c[0] * c[1], 0), pente = () => KP * couple(), marge = () => FRANC - TRAIT * somme() / CAP[niv()];
  function tas() { while (G.tas.children.length) G.tas.remove(G.tas.children[0]); if (!e) return; const r = G.r, f = G.f; e.tas.forEach((w, i) => { const c = caisse(w); const x = G.vue[0] + r[0] * (5 + (i % 2) * 1.5) + f[0] * (3.4 + floor(i / 2) * 1.5), z = G.vue[1] + r[1] * (5 + (i % 2) * 1.5) + f[1] * (3.4 + floor(i / 2) * 1.5); c.scale.setScalar(ECH); c.position.set(x, o.S().haut(x, z) + taille(w) * ECH / 2, z); G.tas.add(c); }); }
  function pont() { while (G.pont.children.length) G.pont.remove(G.pont.children[0]); if (!e) return; const rang = [0, 0]; for (const [w, x] of e.pose) { const k = x < 0 ? 0 : 1, c = caisse(w); c.position.set(-x, FRANC + .06 + taille(w) / 2, -LB / 2 + 1.1 + rang[k]); rang[k] += taille(w) + .25; G.pont.add(c); } }
  function pendre() { while (G.pendue.children.length) G.pendue.remove(G.pendue.children[0]); e.w = e.tas.length ? e.tas.shift() : 0; if (e.w) G.pendue.add(caisse(e.w)); e.bas = 0; tas(); }
  function montrer() { if (!G) return; const su = o.su(M.fait); G.disque.visible = !su && !e; G.etoile.visible = !su && !e; G.bateau.visible = !su || !!G.part; G.corde.visible = G.pendue.visible = !!e && e.ph === 'grue'; }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function partir(i) { const n = niv(); e.i = i; e.ph = 'grue'; e.tas = TAS[n][i].slice(); e.pose = n === 2 ? [[2, -1]] : []; e.x = n === 0 ? COTE5 : 1.5; e.vers = e.x; e.haut = 0; e.glisse = null; e.plein = false; e.echecs = 0; e.premier = n === 2; G.dz = 0; G.part = 0; G.bateau.visible = true; G.bateau.position.set(G.c[0], G.eau, G.c[1]); pont(); pendre(); barre(); montrer(); dit(n === 0 ? 'grue0' : i ? 'grue2' : n === 2 ? 'grue11' : 'grue', 11000); }
  function commencer() { const n = niv(), X = M.textes; e = { i: 0, ph: 'grue', pari: null, essais: 0, trop: 0, pose: [], tas: [] }; o.son('juste'); o.arret();
    if (n === 2) { e.ph = 'pari'; e.pose = [[2, -1]]; pont(); barre(); montrer(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); partir(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else partir(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); partir(e.i + 1); }
  function arrive() { const n = niv(), X = M.textes, deg = round(abs(pente()) * 180 / PI);
    if (e.i + 1 < TAS[n].length) { e.ph = 'carte'; o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); return; }
    const p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + deg + '. ' + X.loi + ' ' + (p === 1 ? X.pariJuste : X.pariFaux); G.mesure = deg; G.pari = p; G.essais = e.essais; G.premier = e.mesure1 === undefined ? null : e.mesure1; e = null; o.pos.x = M.ici[0]; o.pos.z = M.ici[1]; G.quitte = true; o.tete.set(o.tete.get(), -.16); o.barre('', null); o.gagner(M.fait); tas(); montrer();
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  // the crate is set on the deck: the boat answers
  function poser() { const n = niv(), w = e.w, x = e.x; e.pose.push([w, x]); while (G.pendue.children.length) G.pendue.remove(G.pendue.children[0]); e.w = 0; pont(); o.son('pas');
    if (somme() > CAP[n]) { e.trop++; e.retour = { t: 1.6, mot: 'trop' }; return; }
    if (DEMI * sin(abs(pente())) >= marge()) { e.essais++; e.retour = { t: 1.6, mot: 'penche', glisse: true }; o.son('non'); return; }
    if (e.premier) { e.premier = false; e.mesure1 = round(abs(pente()) * 180 / PI); dit(abs(pente()) < .03 ? 'droit' : 'penche11', 9000); }
    if (somme() === CAP[n] && abs(pente()) > TOLP[n]) { e.essais++; e.retour = { t: 2.2, mot: 'travers' }; o.son('non'); return; }
    if (n === 0 && somme() === CAP[n]) { e.ph = 'part'; e.t = 0; o.son('fete'); montrer(); return; }
    e.echecs = 0; e.attend = .7; }
  function reprendre() { const [w] = e.pose.pop(), mot = e.retour.mot; e.retour = null; e.tas.unshift(w); let aussi = false; if (mot !== 'trop' && ++e.echecs >= 2 && e.pose.length > (niv() === 2 ? 1 : 0)) { const [w2] = e.pose.pop(); e.tas.splice(1, 0, w2); aussi = true; }      /* the same crate fails again: the crane also takes back the one before, so that no load is a dead end */
    pont(); dit(aussi ? 'defait' : mot, 9000); if (mot === 'trop') { e.plein = true; e.w = 0; tas(); montrer(); } else pendre(); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); tas(); pont(); } montrer(); }
    // the boat goes to where its load puts it
    const charge = e ? somme() : 0, ang = e ? pente() : 0, k = min(1, dt * 2.4); G.enf = (G.enf || 0) + (TRAIT * charge / CAP[n] - (G.enf || 0)) * k; G.ang = (G.ang || 0) + (ang - (G.ang || 0)) * k; G.roulis.rotation.z = G.ang + sin(t * 1.3) * .006; G.roulis.position.y = -G.enf + sin(t * .9) * .03;
    if (!e) { if (G.part > 0) { G.part = max(0, G.part - dt); G.dz += dt * 2.5; G.bateau.position.set(G.c[0] + G.f[0] * G.dz, G.eau, G.c[1] + G.f[1] * G.dz); if (!G.part) montrer(); } if (occupe) return; const la = hypot(p.x - M.ici[0], p.z - M.ici[1]) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    o.arret(); p.x = G.vue[0]; p.z = G.vue[1]; o.tete.set(G.lacet, .1);      /* looked at from a little below the horizon line: the mast, its flag and the hanging crate sit under the messages, not behind them */
    if (e.ph === 'carte') { if (!occupe) suite(); return; }
    if (e.ph === 'pari') { if (!occupe) partir(0); return; }
    if (e.ph === 'part') { e.t += dt; G.dz += dt * 2.5; G.bateau.position.set(G.c[0] + G.f[0] * G.dz, G.eau, G.c[1] + G.f[1] * G.dz); if (e.t > 2.6 && !occupe) { G.part = 6; arrive(); } return; }
    if (occupe) return;
    if (e.retour) { e.retour.t -= dt; if (e.retour.glisse && G.pont.children.length) { const c = G.pont.children[G.pont.children.length - 1], [, x] = e.pose[e.pose.length - 1], q = max(0, 1.6 - e.retour.t - .5); c.position.x += (x > 0 ? -1 : 1) * q * dt * 6; if (abs(c.position.x) > DEMI) c.position.y -= dt * 4; } if (e.retour.t <= 0) reprendre(); return; }
    if (e.attend > 0) { e.attend -= dt; if (e.attend <= 0) { if (e.tas.length) pendre(); else { e.w = 0; e.plein = true; } montrer(); } return; }
    const [az, ax] = man;
    if (e.w) {      // a crate hangs: the stick carries it, and pulled down it goes down
      if (n === 0) { if (ax > .3) e.vers = COTE5; else if (ax < -.3) e.vers = -COTE5; e.x += max(-dt * 4, min(dt * 4, e.vers - e.x)); } else e.x = max(-2, min(2, e.x + ax * 1.5 * dt));
      const pret = n === 0 ? abs(e.x - e.vers) < .05 : true;
      if (az < -.5 && pret) { if (abs(e.x) < MAT + taille(e.w) / 2 - .3) { if (!e.ditMat || t - e.ditMat > 4) { e.ditMat = t; dit('mat', 5000); } } else e.bas = min(1, e.bas + dt * 1.8); } else e.bas = max(0, e.bas - dt * 2);
      if (e.bas >= 1) return poser(); }
    if (az > .6) { e.haut += dt; if (e.haut > .45) { e.haut = -1; if (somme() < CAP[n]) { dit('place', 8000); o.son('non'); } else if (abs(pente()) > TOLP[n]) { dit('travers2', 8000); o.son('non'); } else { e.ph = 'part'; e.t = 0; o.son('fete'); montrer(); } } } else e.haut = 0;
    // the crate and its rope
    if (e.w && G.pendue.children.length) { const bas = lieu(e.x, -LB / 2 + 1.1 + e.pose.filter(c => (c[1] < 0) === (e.x < 0)).reduce((a, c) => a + taille(c[0]) + .25, 0), .06 + taille(e.w) / 2), y0 = G.eau + (FRANC + 2.3) * ECH, y = y0 + (bas.y - y0) * e.bas, c = G.pendue.children[0]; c.position.set(bas.x, y, bas.z); c.rotation.y = G.bateau.rotation.y; c.scale.setScalar(ECH); const l = G.haut + 4 - y; G.corde.scale.y = l; G.corde.position.set(bas.x, y + l / 2, bas.z); G.corde.visible = true; } else G.corde.visible = false; }
  return {
    get actif() { return !!e; }, get tient() { return !!e; }, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 13 : 0; }, videTenu: 13,
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; man = [0, 0]; if (!M) return null; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche(az, ax) { man = [az || 0, ax || 0]; return !!e; }, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || e) return null; return { x: M.ici[0], z: M.ici[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(); return { sorte: 'charger', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, i: e ? e.i : 0, tours: TAS[n].length, cap: CAP[n], charge: e ? somme() : 0, pente: e ? pente() * 180 / PI : 0, montre: (G.ang || 0) * 180 / PI, enfonce: G.enf || 0, marge: e ? marge() : FRANC, x: e ? e.x : 0, poids: e ? e.w : 0, tas: e ? e.tas.slice() : [], pose: e ? e.pose.map(c => c.slice()) : [], retour: !!(e && e.retour), plein: !!(e && e.plein),
      tol: TOLP[n] * 180 / PI, essais: e ? e.essais : G.essais || 0, trop: e ? e.trop : 0, pari: e ? e.pari : G.pari === undefined ? null : G.pari, mesure: G.mesure === undefined ? null : G.mesure, premier: e ? (e.mesure1 === undefined ? null : e.mesure1) : G.premier, ici: M.ici, chez: M.chez, auto: 99 }; },
    fin() { if (e) { o.tete.set(o.tete.get(), -.16); e = null; o.pos.x = M.ici[0]; o.pos.z = M.ici[1]; o.barre('', null); tas(); pont(); G.quitte = true; montrer(); } }
  };
}

/* « mener » (the Jardin d’Acclimatation): to acclimatise is to give each one, here, what it had at home. A boarder from far away follows the child ; one walks it to the place where it will thrive:
 * the snowy rock (cold height), the glasshouse with flowers (warmth, nectar), the mulberry tree (its leaves). At the wrong place it sulks and a word says why ; it follows again. At the right one it eats.
 *   m: { sorte: 'mener', qui, nom, fait, ici: [x, z] the disc where they wait, chez: [x, z], lieux: { froid: [x, z], chaud: [x, z], murier: [x, z] }, textes }
 * 5: the alpaca, two places. 8: the alpaca, then the lori ; three places. 11: a bet on the silkworms first, then the three ; the end says how many places were tried for the worms.
 * The three places and the animals are drawn here, by us ; the rock and the glasshouse are invented for the game (sources.md). */
const AM = [['alpaga'], ['alpaga', 'lori'], ['vers', 'alpaga', 'lori']], LM = [['froid', 'chaud'], ['froid', 'chaud', 'murier'], ['froid', 'chaud', 'murier']], CHEZ = { alpaga: 'froid', lori: 'chaud', vers: 'murier' }, RL = 3, SUIT = 1.8;      // who comes, by level ; which places stand ; whose home is where ; radius of a place ; how far behind it follows (m)
function sorteMener(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 9000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, mat = (c, op) => new T.MeshLambertMaterial(op ? { color: c, transparent: true, opacity: op } : { color: c });
  const boite = (w, h, d, c) => new T.Mesh(new T.BoxGeometry(w, h, d), mat(c)), boule = (r, c) => new T.Mesh(new T.SphereGeometry(r, 12, 9), mat(c));
  // the three boarders: each a small group, its head apart (it goes down to eat), its front towards +z
  function animal(k) { const a = new T.Group(), tete = new T.Group(); a.add(tete); a.tete = tete;
    if (k === 'alpaga') { const c = '#f3ead8', c2 = '#e6dcc6', fonce = '#5a4636', touffe = (r, x, y, z, sx = 1, sy = 1, sz = 1, col = c, ou = a) => { const m = boule(r, col); m.scale.set(sx, sy, sz); m.position.set(x, y, z); m.castShadow = true; ou.add(m); return m; };
      // a woolly body: one long ball and curls of wool over it ; four legs with wool down to the knee ; a tuft of a tail
      touffe(.4, 0, .98, 0, .85, .85, 1.45); for (const [x, y, z, r] of [[-.2, 1.18, -.3, .2], [.2, 1.18, -.3, .2], [-.22, 1.2, .1, .2], [.22, 1.2, .1, .2], [0, 1.27, -.1, .22], [0, 1.24, .32, .2], [-.27, .95, -.2, .19], [.27, .95, -.2, .19], [-.27, .95, .25, .19], [.27, .95, .25, .19], [0, 1.05, -.52, .2]]) touffe(r, x, y, z, 1, 1, 1, c2);
      touffe(.1, 0, 1.08, -.66, 1, 1, 1.1);
      for (const [x, z] of [[-.17, -.38], [.17, -.38], [-.17, .38], [.17, .38]]) { const p = new T.Mesh(new T.CylinderGeometry(.06, .05, .5, 8), mat(c2)); p.position.set(x, .27, z); p.castShadow = true; a.add(p); touffe(.12, x, .62, z, 1, 1.5, 1); const sabot = new T.Mesh(new T.CylinderGeometry(.055, .06, .06, 8), mat(fonce)); sabot.position.set(x, .03, z); a.add(sabot); }
      // the neck and the head turn together about the shoulders (it goes down to graze)
      tete.position.set(0, 1.12, .46); const cou = new T.Mesh(new T.CylinderGeometry(.13, .17, .72, 10), mat(c)); cou.position.set(0, .36, .06); cou.rotation.x = .12; cou.castShadow = true; tete.add(cou); for (const [y, z] of [[.12, .04], [.34, .07], [.55, .1]]) touffe(.17, 0, y, z, 1, .8, 1, c2, tete);
      touffe(.19, 0, .82, .16, .95, .95, 1.05, c, tete); touffe(.11, 0, .77, .36, .95, .8, 1.15, '#fbf5e8', tete); touffe(.13, 0, .98, .1, 1, .8, 1, c2, tete);      /* head, muzzle, a mop of wool between the ears */
      touffe(.035, 0, .79, .47, 1.3, .8, .6, fonce, tete); const bouche = boite(.09, .012, .02, fonce); bouche.position.set(0, .72, .44); tete.add(bouche);
      for (const x of [-1, 1]) { touffe(.034, x * .125, .87, .27, 1, 1, 1, '#1d1a18', tete); touffe(.012, x * .135, .885, .296, 1, 1, 1, '#ffffff', tete); const o2 = new T.Mesh(new T.ConeGeometry(.055, .2, 8), mat(c)); o2.position.set(x * .13, 1.06, .08); o2.rotation.z = -x * .35; o2.castShadow = true; tete.add(o2); const o3 = new T.Mesh(new T.ConeGeometry(.03, .13, 6), mat('#e9b9a8')); o3.position.set(x * .13, 1.05, .105); o3.rotation.z = -x * .35; tete.add(o3); } }
    else if (k === 'lori') { const corps = boule(.16, '#2fa84f'); corps.scale.set(1, 1.1, 1.5); corps.position.y = 1.25; const ventre = boule(.12, '#e5484d'); ventre.position.set(0, 1.2, .12); a.add(corps, ventre); tete.position.set(0, 1.36, .2); const t2 = boule(.11, '#2f5fd8'); const bec = new T.Mesh(new T.ConeGeometry(.045, .12, 8), mat('#f08a24')); bec.rotation.x = PI / 2; bec.position.set(0, -.02, .13); tete.add(t2, bec); a.ailes = [-1, 1].map(x => { const w = boite(.34, .03, .2, '#2fa84f'); w.position.set(x * .2, 1.3, 0); a.add(w); return w; }); const queue = boite(.08, .03, .3, '#2fa84f'); queue.position.set(0, 1.2, -.3); a.add(queue); }
    else { const bac = boite(.75, .16, .55, '#a9743a'); bac.position.y = .34; a.add(bac); for (const [x, z] of [[-.3, -.2], [.3, -.2], [-.3, .2], [.3, .2]]) { const r = new T.Mesh(new T.CylinderGeometry(.13, .13, .06, 12), mat('#4a3420')); r.rotation.z = PI / 2; r.position.set(x * 1.25, .13, z); a.add(r); } const lit = boite(.66, .04, .46, '#5fae4a'); lit.position.y = .44; a.add(lit); tete.position.y = .48; a.vers = []; for (let i = 0; i < 7; i++) { const v = boule(.045, '#fbf7ea'); v.scale.set(1, .8, 2.6); v.position.set(-.24 + (i % 4) * .16, 0, -.1 + floor(i / 4) * .22); v.rotation.y = i; tete.add(v); a.vers.push(v); } }
    a.sorte = k; return a; }
  function lieu(k, x, z) { const S = o.S(), y = S.haut(x, z), L = new T.Group(); L.position.set(x, y, z); const rond = new T.Mesh(new T.CylinderGeometry(RL, RL, .04, 28), mat(k === 'froid' ? '#dff1ff' : k === 'chaud' ? '#ffd9a8' : '#cfeaa8')); rond.position.y = .03; L.add(rond);
    if (k === 'froid') { const r = new T.Mesh(new T.ConeGeometry(1.5, 2.2, 7), mat('#8d949c')); r.position.set(-1.1, 1.1, -1.2); const n = new T.Mesh(new T.ConeGeometry(.75, 1.05, 7), mat('#ffffff')); n.position.set(-1.1, 1.75, -1.2); const r2 = new T.Mesh(new T.ConeGeometry(1, 1.3, 6), mat('#9aa1a8')); r2.position.set(1.2, .65, -1.5); const n2 = new T.Mesh(new T.ConeGeometry(.5, .6, 6), mat('#ffffff')); n2.position.set(1.2, 1.02, -1.5); L.add(r, n, r2, n2); for (let i = 0; i < 9; i++) { const h = boite(.05, .22, .05, '#7fb86a'); h.position.set(cos(i * 2.1) * (1 + (i % 3) * .5), .12, sin(i * 2.1) * (1 + (i % 3) * .5) + .6); L.add(h); } for (let i = 0; i < 5; i++) { const f = new T.Mesh(new T.CylinderGeometry(.5, .5, .03, 10), mat('#ffffff')); f.position.set(cos(i * 1.3) * 1.9, .06, sin(i * 1.3) * 1.9); L.add(f); } }
    else if (k === 'chaud') { for (const [px, pz] of [[-1.7, -1.7], [1.7, -1.7], [-1.7, 1.7], [1.7, 1.7]]) { const p = boite(.1, 2.5, .1, '#f4f6f8'); p.position.set(px, 1.25, pz); L.add(p); } const toit = new T.Mesh(new T.ConeGeometry(2.6, 1, 4), mat('#bfe6ff', .35)); toit.rotation.y = PI / 4; toit.position.y = 3; L.add(toit); for (const [px, pz, w, d] of [[0, -1.7, 3.4, .04], [-1.7, 0, .04, 3.4], [1.7, 0, .04, 3.4]]) { const v = new T.Mesh(new T.BoxGeometry(w, 2.4, d), mat('#bfe6ff', .28)); v.position.set(px, 1.25, pz); L.add(v); }
      const soleil = boule(.3, '#ffc93c'); soleil.material.emissive = new T.Color('#b07a00'); soleil.position.set(0, 2.2, -1.2); L.add(soleil); ['#e5484d', '#f2b632', '#ef7fb0', '#8e5bd0', '#e5484d', '#f2b632', '#ef7fb0'].forEach((c, i) => { const a = i * .9, r = 1 + (i % 2) * .45, tige = boite(.05, .6, .05, '#3f9d4a'); tige.position.set(cos(a) * r, .3, sin(a) * r - .2); const fl = boule(.17, c); fl.position.set(cos(a) * r, .66, sin(a) * r - .2); L.add(tige, fl); }); }
    else { const tronc = new T.Mesh(new T.CylinderGeometry(.2, .28, 2, 10), mat('#6b4a2a')); tronc.position.set(0, 1, -1.3); L.add(tronc); for (const [px, py, pz, r] of [[0, 2.6, -1.3, 1.3], [-.9, 2.2, -1, .9], [.9, 2.3, -1.1, 1], [0, 2.1, -.3, .85]]) { const f = boule(r, '#3f8f3a'); f.position.set(px, py, pz); L.add(f); } for (let i = 0; i < 8; i++) { const b = boule(.08, '#6a2c91'); b.position.set(cos(i * 1.7) * 1.1, 1.75 + (i % 3) * .3, -1 + sin(i * 1.7) * .9); L.add(b); } for (let i = 0; i < 6; i++) { const f = boite(.3, .02, .2, '#4fa545'); f.position.set(cos(i * 1.1) * 1.2, .06, sin(i * 1.1) * 1.2 + .3); f.rotation.y = i; L.add(f); } }
    g.add(L); return L; }
  function dessiner() { const S = o.S(), ici = M.ici; const d = new T.Mesh(new T.CylinderGeometry(.9, .9, .05, 24), mat('#ffc93c')); d.position.set(ici[0], S.haut(ici[0], ici[1]) + .04, ici[1]); g.add(d); G.disque = d;
    const st = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; st[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(st, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); g.add(G.etoile);
    G.lieux = {}; for (const k in M.lieux) G.lieux[k] = lieu(k, M.lieux[k][0], M.lieux[k][1]); G.btes = {}; for (const k of ['alpaga', 'lori', 'vers']) { const a = animal(k); a.visible = false; g.add(a); G.btes[k] = a; } }
  function montrer() { if (!G) return; const su = o.su(M.fait), n = niv(); G.disque.visible = !su && !e; for (const k in G.lieux) G.lieux[k].visible = LM[n].includes(k) || su; G.etoile.visible = !su && (!e || (e.ph === 'mene' && !e.pris)); const S = o.S(); if (G.etoile.visible) G.etoile.position.set(M.ici[0], S.haut(M.ici[0], M.ici[1]) + 2.6, M.ici[1]); }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  // boarder number i comes out at the disc and follows
  function venir(i) { const n = niv(), k = AM[n][i], a = G.btes[k], S = o.S(); e.i = i; e.k = k; e.ph = 'mene'; e.t = 0; e.la = null; e.vus = []; e.pris = false; a.visible = true; a.position.set(M.ici[0] + 1.2, S.haut(M.ici[0] + 1.2, M.ici[1]), M.ici[1] + .6); a.mange = false; barre(); montrer(); dit(k + (n === 0 ? '0' : ''), 11000); }
  function commencer() { const n = niv(), X = M.textes; e = { i: 0, ph: 'mene', pari: null, essais: 0, essaisVers: 0 }; for (const k in G.btes) { G.btes[k].visible = false; G.btes[k].mange = false; } o.son('juste');
    if (n === 2) { e.ph = 'pari'; o.arret(); barre(); montrer(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); venir(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else venir(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); venir(e.i + 1); }
  function content() { const n = niv(), X = M.textes;
    if (e.i + 1 < AM[n].length) { if (n === 1) { e.ph = 'carte'; o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); } else venir(e.i + 1); return; }
    const p = e.pari, texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + e.essaisVers + '. ' + X.seul + ' ' + (p === 2 ? X.pariJuste : X.pariFaux); G.pari = p; G.essais = e.essais; G.essaisVers = e.essaisVers; e = null; o.barre('', null); o.gagner(M.fait); montrer();
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function bouger(a, dt) { const S = o.S(), ph = a.etatA || 'suit'; a.position.y = S.haut(a.position.x, a.position.z) + (a.sorte === 'lori' ? sin(t * 5) * .05 : 0); if (a.ailes) a.ailes.forEach((w, i) => { w.rotation.z = (i ? 1 : -1) * sin(t * (ph === 'suit' ? 22 : 6)) * .7; });
    a.tete.rotation.x = ph === 'mange' ? .75 + sin(t * 7) * .2 : 0; a.rotation.z = ph === 'boude' ? sin(t * 38) * .035 : 0; const ech = a.sorte === 'alpaga' ? .9 : a.sorte === 'lori' ? .8 : 1; a.scale.set(ech, ech * (ph === 'boude' && a.sorte === 'alpaga' ? .72 : 1), ech); if (a.vers) a.vers.forEach((v, i) => { v.rotation.y = i + (ph === 'mange' ? sin(t * 9 + i) * .6 : ph === 'boude' ? 0 : sin(t * 2 + i) * .2); v.scale.z = ph === 'boude' ? 1.4 : 2.6; }); }
  function vers(a, x, z, v, dt) { const dx = x - a.position.x, dz = z - a.position.z, d = hypot(dx, dz); if (d < .05) return 0; const pas = min(d, v * dt); a.position.x += dx / d * pas; a.position.z += dz / d * pas; const c = atan2(dx, dz); a.rotation.y += atan2(sin(c - a.rotation.y), cos(c - a.rotation.y)) * min(1, dt * 8); return d; }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(); t += dt; G.etoile.rotation.y = t * 1.5;
    for (const k in G.btes) if (G.btes[k].visible) bouger(G.btes[k], dt);
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); for (const k in G.btes) G.btes[k].visible = false; } montrer(); }
    if (!e) { if (occupe) return; const la = hypot(p.x - M.ici[0], p.z - M.ici[1]) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    if (hypot(p.x - M.ici[0], p.z - M.ici[1]) > 120) { e = null; o.barre('', null); for (const k in G.btes) G.btes[k].visible = false; montrer(); return; }
    if (e.ph === 'carte') { if (!occupe) suite(); return; }
    if (e.ph === 'pari') { if (!occupe) venir(0); return; }
    if (occupe) return;
    const a = G.btes[e.k]; e.t += dt; G.etoile.visible = e.ph === 'mene' && !e.pris;
    if (e.ph === 'mange') { a.etatA = 'mange'; const q = M.lieux[CHEZ[e.k]]; vers(a, q[0], q[1] + .5, 2, dt); if (e.t > 3) { a.mange = true; content(); } return; }
    if (e.ph === 'boude') { a.etatA = 'boude'; if (e.t > 2.4) { e.ph = 'mene'; e.t = 0; } return; }
    // it follows: a little behind the child, never on top of them
    a.etatA = 'suit'; const d = hypot(p.x - a.position.x, p.z - a.position.z); if (!e.pris) { if (d < 3.2) e.pris = true; else return; }      /* it waits at the disc until one comes for it */
    if (d > SUIT) vers(a, p.x, p.z, min(6, 1.5 + (d - SUIT) * 3), dt);
    let dans = null; for (const k of LM[n]) { const q = M.lieux[k]; if (hypot(a.position.x - q[0], a.position.z - q[1]) < RL && hypot(p.x - q[0], p.z - q[1]) < RL + 2.5) dans = k; }
    if (!dans) { if (e.la) { const q = M.lieux[e.la]; if (hypot(a.position.x - q[0], a.position.z - q[1]) > RL + 1.5) e.la = null; } return; }
    if (dans === e.la) return; e.la = dans; e.t = 0; if (!e.vus.includes(dans)) { e.vus.push(dans); if (e.k === 'vers') e.essaisVers++; }
    if (dans === CHEZ[e.k]) { e.ph = 'mange'; o.son('fete'); dit(e.k + '_bon', 9000); } else { e.ph = 'boude'; e.essais++; o.son('non'); dit(e.k + '_' + dans, 9000); } }
  return {
    get actif() { return !!e; }, tient: false, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 4 : 0; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche: () => false, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait)) return null; if (!e || (e.ph === 'mene' && !e.pris)) return { x: M.ici[0], z: M.ici[1], id: M.fait }; return null; },
    etat() { if (!M || !G) return null; const n = niv(), a = e && e.k ? G.btes[e.k] : null; return { sorte: 'mener', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, i: e ? e.i : 0, betes: AM[n], bete: e ? e.k || null : null, chezElle: e && e.k ? CHEZ[e.k] : null, lieux: LM[n].map(k => [k, M.lieux[k][0], M.lieux[k][1]]), ou: a ? [a.position.x, a.position.z] : null, la: e ? e.la : null, prise: !!(e && e.pris), essais: e ? e.essais : G.essais || 0, essaisVers: e ? e.essaisVers : G.essaisVers || 0,
      contentes: Object.keys(G.btes).filter(k => G.btes[k].mange), pari: e ? e.pari : G.pari === undefined ? null : G.pari, ici: M.ici, chez: M.chez, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); for (const k in G.btes) G.btes[k].visible = false; G.quitte = true; montrer(); } }
  };
}

/* A number that floats in the world (the two kinds below): a small board one can read from far, always facing the eyes. */
function panneau(T, l = 2.6, h = 1.1) { const c = document.createElement('canvas'); c.width = 256; c.height = 108; const x = c.getContext('2d'), t = new T.CanvasTexture(c), m = new T.Sprite(new T.SpriteMaterial({ map: t, depthTest: false, transparent: true })); m.scale.set(l, h, 1); m.renderOrder = 997; let vu = null;
  m.ecrire = (txt, fond = '#20243c') => { if (txt + fond === vu) return; vu = txt + fond; x.clearRect(0, 0, 256, 108); x.fillStyle = fond; x.beginPath(); x.roundRect(4, 4, 248, 100, 22); x.fill(); x.fillStyle = '#fff'; x.font = 'bold ' + (txt.length > 9 ? 40 : 56) + 'px sans-serif'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(txt, 128, 58); t.needsUpdate = true; }; return m; }

/* « arpenter » (Paris): a river is as wide as the steps it takes to cross it. One walks a bridge from bank to bank ; a plank is laid at each step and a board counts them. The island cuts the Seine in two arms:
 * one counts both, and sees that the small arm is a short bridge. Leaving the bridge before the other bank loses the count (a measure goes from bank to bank).
 *   m: { sorte: 'arpenter', qui, nom, fait, ponts: [{ a: [x, z], b: [x, z] }] the two banks of each bridge, on its middle line, chez: [x, z], textes }
 * 5: the first bridge. 8: the first, then the second across the island. 11: a bet on how many times wider the big arm is, then both ; the end gives the two counts and their ratio. */
const PA = [[0], [0, 1], [0, 1]], BORD = 3.5, COTEA = 6;      // which bridges, by level ; how near a bank the count begins and ends (m) ; how far from the middle line one may stray (m)
function sorteArpenter(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 9000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, mat = c => new T.MeshLambertMaterial({ color: c }), pont = () => M.ponts[PA[niv()][e ? e.i : 0]];
  function dessiner() { const st = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; st[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const q = new T.ExtrudeGeometry(st, { depth: .14, bevelEnabled: false }); q.translate(0, 0, -.07); G.etoile = new T.Mesh(q, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); g.add(G.etoile);
    G.geoP = new T.BoxGeometry(2.2, .06, .7); G.matP = new T.MeshLambertMaterial({ color: '#fff' }); G.planches = new T.InstancedMesh(G.geoP, G.matP, 64); G.planches.count = 0; G.planches.frustumCulled = false; g.add(G.planches); G.posees = 0; G.pale = new T.Color('#e9e2d0'); G.bois = new T.Color('#c9812c'); G.compte = panneau(T); G.compte.visible = false; g.add(G.compte); G.faits = M.ponts.map(() => { const p = panneau(T, 2.2, .95); p.visible = false; g.add(p); return p; });
    G.bornes = M.ponts.map(P => [P.a, P.b].map(q => { const S = o.S(), b = new T.Mesh(new T.CylinderGeometry(.16, .2, 1.1, 10), mat('#d7263d')); b.position.set(q[0], S.haut(q[0], q[1]) + .55, q[1]); b.visible = false; g.add(b); return b; })); }
  const vider = () => { G.planches.count = 0; G.posees = 0; G.compte.visible = false; };
  // the whole way is laid out pale from the post one leaves ; a plank turns to wood when one has walked it
  function tracer() { const S = o.S(), m = new T.Matrix4(), q = new T.Quaternion().setFromAxisAngle(new T.Vector3(0, 1, 0), atan2(e.u[0], e.u[1])), un = new T.Vector3(1, 1, 1), nb = min(64, floor(round(e.L) / 2)); for (let k = 0; k < nb; k++) { const x = e.A[0] + e.u[0] * (k * 2 + 1), z = e.A[1] + e.u[1] * (k * 2 + 1); m.compose(new T.Vector3(x, S.haut(x, z) + .2, z), q, un); G.planches.setMatrixAt(k, m); G.planches.setColorAt(k, G.pale); } G.planches.count = nb; G.planches.instanceMatrix.needsUpdate = true; G.planches.instanceColor.needsUpdate = true; G.posees = 0; }
  function montrer() { if (!G) return; const su = o.su(M.fait), S = o.S(), n = niv(); let q = null; if (!su) { if (!e) q = M.chez ? M.ponts[PA[n][0]].a : null; else if (e.ph === 'va') { const P = pont(), p = o.pos; q = hypot(p.x - P.a[0], p.z - P.a[1]) < hypot(p.x - P.b[0], p.z - P.b[1]) ? P.a : P.b; } }
    G.etoile.visible = !!q; if (q) G.etoile.position.set(q[0], S.haut(q[0], q[1]) + 2.8, q[1]); G.bornes.forEach((B, k) => B.forEach(b => { b.visible = !su && !!e && PA[n][e.i] === k; })); }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function aller(i) { e.i = i; e.ph = 'va'; vider(); barre(); montrer(); dit(i ? 'va2' : niv() === 0 ? 'va0' : 'va', 12000); }
  function commencer() { const n = niv(), X = M.textes; e = { i: 0, ph: 'va', pari: null, essais: 0, mes: [] }; G.faits.forEach(p => { p.visible = false; }); o.son('juste');
    if (n === 2) { e.ph = 'pari'; o.arret(); barre(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); aller(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else aller(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); aller(e.i + 1); }
  function mesure(L) { const n = niv(), X = M.textes, N = round(L), k = PA[n][e.i], P = M.ponts[k], S = o.S(), f = G.faits[k]; e.mes.push(N); vider(); f.ecrire(String(N), '#2f8f5b'); f.position.set((P.a[0] + P.b[0]) / 2, S.haut(e.B[0], e.B[1]) + 4.2, (P.a[1] + P.b[1]) / 2); f.visible = true; o.son('fete');
    if (e.i + 1 < PA[n].length) { e.ph = 'carte'; montrer(); o.carte({ nom: M.nom, portrait: M.qui, texte: X.compte1 + ' ' + N + '. ' + X.merci1, suite: [[X.oui1, suite]] }); return; }
    const [a, b] = e.mes, fois = b ? (a / b).toFixed(1).replace('.', ',') : '', p = e.pari, texte = n === 0 ? X.compte1 + ' ' + N + '. ' + X.fin0 : n === 1 ? X.compte2 + ' ' + N + '. ' + X.fin1 + ' ' + X.chezToi : X.compte2 + ' ' + N + '. ' + X.mesure + ' ' + fois + '. ' + (p === 1 ? X.pariJuste : X.pariFaux);
    G.mes = e.mes.slice(); G.pari = p; G.essais = e.essais; e = null; o.barre('', null); o.gagner(M.fait); montrer();
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(), S = o.S(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); vider(); } montrer(); }
    if (occupe) return;
    if (!e) { const P = M.ponts[PA[n][0]], la = min(hypot(p.x - P.a[0], p.z - P.a[1]), hypot(p.x - P.b[0], p.z - P.b[1])) < BORD; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); if (!e) return; }
    if (e.ph === 'pari') return aller(0);
    if (e.ph === 'carte') return suite();
    const P = pont(); if (hypot(p.x - P.a[0], p.z - P.a[1]) > 900) { e = null; o.barre('', null); vider(); montrer(); return; }
    if (e.ph === 'va') { for (const [A, B] of [[P.a, P.b], [P.b, P.a]]) if (hypot(p.x - A[0], p.z - A[1]) < BORD) { const L = hypot(B[0] - A[0], B[1] - A[1]); e.ph = 'compte'; e.A = A; e.B = B; e.L = L; e.u = [(B[0] - A[0]) / L, (B[1] - A[1]) / L]; e.n = 0; e.s = 0; vider(); tracer(); montrer(); dit(n === 0 ? 'compte0' : 'compte', 9000); } if (e.ph === 'va') montrer(); return; }
    // counting: how far along the bridge, from the bank one left
    const dx = p.x - e.A[0], dz = p.z - e.A[1], s = dx * e.u[0] + dz * e.u[1], cote = abs(dx * e.u[1] - dz * e.u[0]); e.s = s;
    if (cote > COTEA || s < -BORD - 2) { e.ph = 'va'; e.essais++; vider(); montrer(); o.son('non'); dit('quitte', 9000); return; }
    const nb = max(0, min(round(e.L), floor(s))); if (nb > e.n) o.son('pas'); e.n = max(e.n, nb);
    for (; G.posees < min(G.planches.count, floor(e.n / 2)); G.posees++) { G.planches.setColorAt(G.posees, G.bois); G.planches.instanceColor.needsUpdate = true; }
    const ax = e.A[0] + e.u[0] * (max(0, s) + 5), az = e.A[1] + e.u[1] * (max(0, s) + 5); G.compte.visible = true; G.compte.ecrire(String(e.n)); G.compte.position.set(ax, S.haut(p.x, p.z) + 2.9, az);
    if (s >= e.L - 1) mesure(e.L); }
  return {
    get actif() { return !!e; }, tient: false, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e && e.ph === 'compte' ? 5 : 0; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche: () => false, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || !G.etoile.visible) return null; return { x: G.etoile.position.x, z: G.etoile.position.z, id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(), P = M.ponts[PA[n][e ? e.i : 0]]; return { sorte: 'arpenter', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, i: e ? e.i : 0, ponts: PA[n].length, a: P.a, b: P.b, long: hypot(P.b[0] - P.a[0], P.b[1] - P.a[1]), n: e && e.ph === 'compte' ? e.n : 0, s: e && e.ph === 'compte' ? e.s : 0, planches: G.posees, tracees: G.planches.count, mes: e ? e.mes : G.mes || [], essais: e ? e.essais : G.essais || 0,
      pari: e ? e.pari : G.pari === undefined ? null : G.pari, chez: M.chez, auto: 99 }; },
    fin() { if (e) { e = null; o.barre('', null); vider(); G.quitte = true; montrer(); } }
  };
}

/* « rampe » (Luxembourg, the city on its rock): to go up without stairs, one needs length. A pushchair must go up a terrace. A ramp hangs from the top of the wall to one's feet: walking away makes it longer, and gentler.
 * Coming back pushes the pushchair up it. Too steep (more than 1 up for 10 along), it rolls back down, and a word gives the two numbers. The rule 1 for 10 is the game's own (sources.md).
 *   m: { sorte: 'rampe', qui, nom, fait, ici: [x, z] the foot of the wall, vers: [ux, uz] the way the lane runs from it (flat, walkable, 40 m), chez: [x, z], textes }
 * 5: a wall of 1,5 m ; the ramp turns green when it is long enough. 8: 2 m, then 3 m ; a board gives height and length. 11: a bet first (the wall is twice as high: how long ?), then 3 m ; the end gives the slope one built. */
const HR = [[1.5], [2, 3], [3]], PENTE = .1, LMAX = 38, DEMIR = .9, RETOUR = 2, ACOTE = -1.5;      // the walls, by level (m) ; the steepest slope a pushchair takes ; the longest ramp (m) ; half its width ; how far back towards the wall before the ramp is fixed and one pushes (m)
function sorteRampe(o) {
  const T = o.THREE; let M = null, g = null, G = null, e = null, D = null, t = 0;
  const niv = () => min(2, o.niveau()), dit = (k, ms = 9000) => { const x = M.textes[k]; if (x) o.dire(x, ms); }, mat = c => new T.MeshLambertMaterial({ color: c }), boite = (l, h, p, c) => { const m = new T.Mesh(new T.BoxGeometry(l, h, p), mat(c)); m.castShadow = true; return m; };
  const H = () => HR[niv()][e ? e.i : 0], ou = (d, c = 0) => [M.ici[0] + M.vers[0] * d - M.vers[1] * c, M.ici[1] + M.vers[1] * d + M.vers[0] * c];
  function dessiner() { const S = o.S(); G.y = S.haut(M.ici[0], M.ici[1]); G.cap = atan2(M.vers[0], M.vers[1]);
    G.mur = new T.Group(); G.mur.rotation.y = G.cap; { const q = ou(0, ACOTE); G.mur.position.set(q[0], G.y, q[1]); } g.add(G.mur); G.lacet = atan2(-M.vers[0] + M.vers[1] * .17, M.vers[1] + M.vers[0] * .17);      /* the ramp runs beside the lane one walks, and the eyes stay on the wall: one backs away with the stick pulled down */ G.bloc = boite(7, 1, 4, '#b9a98c'); G.bloc.position.set(0, .5, -2); G.dalle = boite(7.3, .16, 4.3, '#8d7f68'); G.porte = boite(1.3, 2.1, .2, '#7a1f1f'); G.arbre = new T.Mesh(new T.SphereGeometry(.8, 10, 8), mat('#3f8f3a')); G.tronc = boite(.2, 1, .2, '#6b4a2a'); G.mur.add(G.bloc, G.dalle, G.porte, G.arbre, G.tronc);
    for (let k = -3; k <= 3; k++) { const p = boite(.12, .06, .5, '#fff'); const q = ou(0, 0); p.position.set(k * .9, .03, .4); G.mur.add(p); }
    // the ramp: a plank and two rails, stretched from the top of the wall to the foot
    G.rampe = new T.Group(); G.rampe.rotation.order = 'YXZ'; g.add(G.rampe); G.matR = mat('#c98a3c'); const pl = new T.Mesh(new T.BoxGeometry(DEMIR * 2, .1, 1), G.matR); pl.position.z = .5; pl.castShadow = true; G.rampe.add(pl); for (const x of [-DEMIR, DEMIR]) { const r = boite(.08, .5, 1, '#6b4a2a'); r.position.set(x, .25, .5); G.rampe.add(r); } G.rampe.visible = false;
    // the pushchair: a tub, a hood, a handle, four wheels
    G.pous = new T.Group(); G.pous.rotation.order = 'YXZ'; const bac = boite(.6, .36, .9, '#3f78cf'); bac.position.y = .62; const capote = new T.Mesh(new T.SphereGeometry(.34, 12, 8, 0, PI * 2, 0, PI / 2), mat('#e2543b')); capote.position.set(0, .8, -.2); capote.scale.set(.95, 1, 1); const bebe = new T.Mesh(new T.SphereGeometry(.14, 10, 8), mat('#f1c9a5')); bebe.position.set(0, .86, .22); const manche = boite(.5, .05, .05, '#20243c'); manche.position.set(0, 1.05, .62); G.pous.add(bac, capote, bebe, manche);
    for (const [x, z] of [[-.32, -.32], [.32, -.32], [-.32, .32], [.32, .32]]) { const r = new T.Mesh(new T.CylinderGeometry(.16, .16, .07, 12), mat('#20243c')); r.rotation.z = PI / 2; r.position.set(x, .16, z); G.pous.add(r); } for (const x of [-.26, .26]) { const j = boite(.04, .5, .04, '#20243c'); j.position.set(x, .83, .55); j.rotation.x = -.5; G.pous.add(j); } G.pous.visible = false; g.add(G.pous);
    G.board = panneau(T, 3.4, 1.3); G.board.visible = false; g.add(G.board);
    const d = new T.Mesh(new T.CylinderGeometry(.9, .9, .05, 24), mat('#ffc93c')), q = ou(3); d.position.set(q[0], G.y + .04, q[1]); g.add(d); G.disque = d; G.dq = q;
    const st = new T.Shape(); for (let i = 0; i < 10; i++) { const r2 = i % 2 ? .24 : .58, a = i * PI / 5; st[i ? 'lineTo' : 'moveTo'](sin(a) * r2, cos(a) * r2); } const ge = new T.ExtrudeGeometry(st, { depth: .14, bevelEnabled: false }); ge.translate(0, 0, -.07); G.etoile = new T.Mesh(ge, new T.MeshLambertMaterial({ color: '#ffc93c', emissive: '#7a5600' })); G.etoile.position.set(q[0], G.y + 2.6, q[1]); g.add(G.etoile); }
  function mur() { const h = HR[niv()][e ? e.i : 0]; G.bloc.scale.y = h; G.bloc.position.y = h / 2; G.dalle.position.set(0, h + .08, -2); G.porte.position.set(1.6, h + 1.2, -3.6); G.tronc.position.set(-2.2, h + .6, -2.6); G.arbre.position.set(-2.2, h + 1.7, -2.6); }
  function montrer() { if (!G) return; const su = o.su(M.fait); G.disque.visible = G.etoile.visible = !su && !e; mur(); }
  // the ramp from the top of the wall to a foot L metres away ; the pushchair s metres up it
  function poser(L, s) { const h = H(), l = hypot(L, h), a = atan2(h, L), q = ou(L, ACOTE); G.rampe.visible = L > .5; G.rampe.position.set(q[0], G.y + .02, q[1]); G.rampe.rotation.set(-a, G.cap + PI, 0); G.rampe.scale.set(1, 1, l); const k = L > 0 ? max(0, min(1, s / L)) : 0, pq = ou(L * (1 - k), ACOTE); G.pous.visible = true; G.pous.position.set(pq[0], G.y + h * k + (L > .5 ? .08 : 0), pq[1]); G.pous.rotation.set(L > .5 && k > 0 && k < 1 ? -a : 0, G.cap + PI, 0); }
  const barre = () => o.barre(e ? M.textes.barre : '', null);
  function partir(i) { e.i = i; e.ph = 'recule'; e.far = 0; e.L = 0; e.s = 0; e.t = 0; mur(); poser(0, 0); G.matR.color.set('#c98a3c'); barre(); montrer(); dit(niv() === 0 ? 'recule0' : i ? 'recule2' : 'recule', 12000); }
  function commencer() { const n = niv(), X = M.textes; e = { i: 0, ph: 'recule', pari: null, essais: 0, far: 0, L: 0, s: 0 }; o.son('juste');
    if (n === 2) { e.ph = 'pari'; o.arret(); barre(); montrer(); const choix = k => () => { if (!e) return; e.pari = k; o.fermer(); partir(0); }; o.carte({ nom: M.nom, portrait: M.qui, texte: X.pari, suite: [[X.p0, choix(0)], [X.p1, choix(1)], [X.p2, choix(2)]] }); } else partir(0); }
  function suite() { if (!e || e.ph !== 'carte') return; o.fermer(); partir(e.i + 1); }
  function enHaut() { const n = niv(), X = M.textes, h = H(), L = round(e.L); G.board.visible = false;
    if (e.i + 1 < HR[n].length) { e.ph = 'carte'; o.son('fete'); o.carte({ nom: M.nom, portrait: M.qui, texte: X.merci1, suite: [[X.oui1, suite]] }); return; }
    const p = e.pari, pour = (e.L / h).toFixed(1).replace('.', ','), texte = n === 0 ? X.fin0 : n === 1 ? X.fin1 + ' ' + X.chezToi : X.mesure + ' ' + L + '. ' + X.pour + ' ' + pour + '. ' + (p === 1 ? X.pariJuste : X.pariFaux); G.mesure = [h, e.L]; G.pari = p; G.essais = e.essais; e = null; o.tete.set(o.tete.get(), -.16); o.son('fete'); o.barre('', null); o.gagner(M.fait); G.rampe.visible = true; montrer();
    if (n === 2) o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', () => o.carte({ nom: M.nom, portrait: M.qui, texte: X.sens + ' ' + X.chezToi, suite: [['Continuer', o.fermer]] })]] }); else o.carte({ nom: M.nom, portrait: M.qui, texte, suite: [['Continuer', o.fermer]] }); }
  function temps(dt, occupe) { if (!M || !G) return; const p = o.pos, n = niv(); t += dt; G.etoile.rotation.y = t * 1.5;
    if (G.niv !== n) { G.niv = n; if (e) { e = null; o.barre('', null); G.rampe.visible = G.pous.visible = G.board.visible = false; } montrer(); }
    if (occupe) return;
    if (!e) { const la = hypot(p.x - G.dq[0], p.z - G.dq[1]) < .9; if (!la) G.quitte = false; else if (!o.su(M.fait) && !G.quitte) commencer(); return; }
    if (e.ph === 'pari') return partir(0);
    if (e.ph === 'carte') return suite();
    const dx = p.x - M.ici[0], dz = p.z - M.ici[1], d = max(0, min(LMAX, dx * M.vers[0] + dz * M.vers[1])), cote = abs(dx * M.vers[1] - dz * M.vers[0]), h = H();
    if (hypot(dx, dz) > 90) { e = null; o.barre('', null); G.rampe.visible = G.pous.visible = G.board.visible = false; montrer(); return; }
    const ecrit = L => { if (n === 0) { G.board.visible = false; return; } const q = ou(.1, ACOTE - 2.6), k = max(.3, min(1.5, hypot(p.x - q[0], p.z - q[1]) / 11)); G.board.scale.set(3.4 * k, 1.3 * k, 1); G.board.visible = L > 1; G.board.ecrire('↑ ' + String(h).replace('.', ',') + '   → ' + round(L)); G.board.position.set(q[0], G.y + max(1, h * .6), q[1]); };
    o.tete.set(G.lacet, -.1); { const c = dx * M.vers[1] - dz * M.vers[0], k = min(1, dt * 5) * c; p.x -= M.vers[1] * k; p.z += M.vers[0] * k; }      /* the lane is a rail: the feet are brought back onto it, so that pulling the stick down only backs away */
    if (e.ph === 'recule') { if (cote < 5) e.far = max(e.far, d); e.L = e.far; poser(e.L, 0); ecrit(e.L); { const doux = h / max(.1, e.L) <= PENTE; if (n < 2) G.matR.color.set(doux ? '#2f8f5b' : '#c98a3c'); if (doux !== !!e.doux) { e.doux = doux; if (doux && n < 2) { o.son('juste'); dit('douce', 12000); } } }      /* the word follows the ramp: as soon as it is long enough, it says so (not at 11: there one reads the numbers) */
      if (e.far >= 3 && d < e.far - RETOUR) { e.ph = 'pousse'; e.s = 0; o.son('pas'); } return; }
    if (e.ph === 'pousse') { if (d > e.L + .5) { e.ph = 'recule'; e.far = d; e.doux = h / e.L <= PENTE; return; } e.s = min(e.L, max(0, e.L - RETOUR - d) * e.L / max(1, e.L - RETOUR - 2.5)); poser(e.L, e.s);      /* the top is reached 2,5 m before the wall */ ecrit(e.L); const raide = h / e.L > PENTE + 1e-6;
      if (raide && e.s > min(e.L * .45, 5)) { e.ph = 'glisse'; e.t = 0; e.essais++; o.son('non'); G.matR.color.set('#d7263d'); o.dire(M.textes.raide + ' ' + String(h).replace('.', ',') + '. ' + M.textes.raide2 + ' ' + round(e.L) + '. ' + M.textes[n === 0 ? 'raide0' : 'raide3'], 10000); return; }
      if (!raide && e.s >= e.L - .6) { poser(e.L, e.L); enHaut(); } return; }
    if (e.ph === 'glisse') { e.t += dt; e.s = max(0, e.s - dt * (2 + e.t * 6)); poser(e.L, e.s); if (e.t > 2.2) { e.ph = 'recule'; e.far = d; e.L = d; e.doux = false; G.matR.color.set('#c98a3c'); dit('encore', 12000); } } }
  return {
    get actif() { return !!e; }, tient: false, allure: 0, fige: false, get seul() { return !!e; }, get vide() { return e ? 8 : 0; },
    ouvrir(m, metres) { if (g) g.removeFromParent(); M = m ? { ...m, textes: { ...m.textes } } : null; e = null; D = null; G = null; g = null; if (!M) return null; const l = hypot(M.vers[0], M.vers[1]); M.vers = [M.vers[0] / l, M.vers[1] / l]; g = new T.Group(); o.scene().add(g); G = {}; dessiner(); montrer(); return D = { nom: M.qui, x: M.chez[0], z: M.chez[1], sorte: 'faire' }; },
    qui(d) { D = d; }, manche: () => false, bouton: () => null,
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.textes[o.su(M.fait) ? 'deja' : 'demande'], suite: [['Continuer', o.fermer]] }); },
    temps, mission() { if (!M || !G || o.su(M.fait) || e) return null; return { x: G.dq[0], z: G.dq[1], id: M.fait }; },
    etat() { if (!M || !G) return null; const n = niv(), h = HR[n][e ? e.i : 0]; return { sorte: 'rampe', ph: e ? e.ph : o.su(M.fait) ? 'fini' : 'attente', niveau: n, i: e ? e.i : 0, murs: HR[n], h, L: e ? e.L : 0, s: e ? e.s : 0, limite: PENTE, faut: h / PENTE, max: LMAX, essais: e ? e.essais : G.essais || 0, pari: e ? e.pari : G.pari === undefined ? null : G.pari, mesure: e ? null : G.mesure || null,
      ici: M.ici, vers: M.vers, disque: G.dq, chez: M.chez, vert: n < 2 && !!e && h / max(.1, e.L) <= PENTE, auto: 99 }; },
    fin() { if (e) { o.tete.set(o.tete.get(), -.16); e = null; o.barre('', null); G.rampe.visible = G.pous.visible = G.board.visible = false; G.quitte = true; montrer(); } }
  };
}

export const sortes2 = (o, aide) => ({ arche: sorteArche(o, aide), viser: sorteViser(o), mur: sorteMur(o), secouer: sorteSecouer(o), cap: sorteCap(o), empiler: sorteEmpiler(o), charger: sorteCharger(o), mener: sorteMener(o), arpenter: sorteArpenter(o), rampe: sorteRampe(o) });
