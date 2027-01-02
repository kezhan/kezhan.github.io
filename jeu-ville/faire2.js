/* More missions one DOES (GR74, second part): the kinds of the other cities. Same contract as the kinds of faire.js (see its header): a city gives data only, in villes/ID.js (« faire »).
 *   export sortes2(o, aide) → { arche, … } ; aide: { deuxCartes } from faire.js
 *
 * ---- « arche » (Rome): an arch of wedge stones on its wooden frame. One carries the stone one has chosen to the arch, takes the wood away with the one button when one thinks it will hold, then walks under it.
 *   m: { sorte: 'arche', qui, nom, fait, ou: [lat, lon] the middle of the arch, vers: [lat, lon] what one sees through it (one comes from the other side), textes }
 * The arch holds only when every place is filled by a wedge: until then the wood carries the stones. Take the wood away too soon, and every stone slides and tumbles (nobody stands under: the button shows only from in front) ;
 * they hop back on the wood, nothing is lost. A block with straight sides, set in the last place, drops straight through, and the rest follows.
 * At 5: the top stone is missing, it lies beside the arch. At 8: twice, and the second time two stones lie there, a wedge and a block. At 11: a bet first (the top stone is in, one stone of the side is missing: how many fall ?),
 * the wood is taken away to see, the fallen stones are counted, then one closes the arch. */
const { sin, cos, abs, min, max, hypot, atan2, PI, round } = Math;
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
    get seul() { return !!e && (e.ph !== 'libre' || !!porte() || devant()); }, get vide() { return e ? 7 : 0; },      /* at the arch: its one button or none, and the passers-by walk elsewhere */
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

export const sortes2 = (o, aide) => ({ arche: sorteArche(o, aide) });
