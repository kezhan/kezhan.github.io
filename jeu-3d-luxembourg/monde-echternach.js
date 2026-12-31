/* Echternach en 3D : on y marche (echternach3d.js), avec ce qui bouge ou qui est imaginé (objets-echternach.js). ouvrir(…) rend la promenade, les objets des secrets et leurs vues. */
import { THREE, V, promenade } from '../joueurs/promenade3d.js?v=11';
import { SOLEIL } from './campus3d.js?v=2';
import { repere } from './objets-kinneksbond.js?v=2';
import { ville } from './echternach3d.js?v=2';
import { devantures } from './etals-echternach.js?v=1';
import { salle, LIEU, COMPTOIR } from './salles-echternach.js?v=1';
import { fete, FETE } from './fete-echternach.js?v=1';
import * as O from './objets-echternach.js?v=1';
export { V };
const { max, min, hypot, sin, cos, abs, atan2, tan, PI } = Math, S = window.Secrets, PIECE = V(-40, 251, -30);      // l'atelier imaginé attend dans le ciel, là où personne ne regarde
export const LIEUX = { denzelt: [-115, 71], or: [-16, -46], eglise: [-81, -14], saute: [-46, -58], saisons: [-98, -168], pavillon: [128, -232], riviere: [150, -267] };
export async function ouvrir(cv, joueur, calme, dire) {
  let C = null, bouge = null, scene = null; const signes = {}, W = {}, reperes = {}, M = { cache: null, trouves: {} };
  const P = await promenade(cv, joueur, calme, dire, async o => {
    scene = o.scene; C = await ville({ calme, scene }); const { sol, carte, toit } = C; for (const k in LIEUX) signes[k] = V(LIEUX[k][0], sol(...LIEUX[k]), LIEUX[k][1]); const libre = (x, z) => carte.sorte(x, z) > 0, depart = V(-124, 0, 84); W.etals = devantures(sol); depart.y = sol(depart.x, depart.z);
    const souris = () => O.souris(C.geo('m_souris'), C.mVive); W.cache = souris(); W.rang = [0, 1, 2, 3].map(souris); W.canard = O.canard(); W.canard.g.position.set(152, C.eau, -283); W.canard.g.rotation.y = 1.2; W.piece = O.atelier(C.geo('m_souris'), C.mVive); W.piece.g.position.copy(PIECE); W.piece.g.visible = false;
    for (const k in LIEUX) { const r = reperes[k] = repere(); r.s.position.copy(signes[k]); r.s.position.y += 2.7; r.y = r.s.position.y; }
    W.dehors = new THREE.Group(); W.dehors.add(...C.objets, W.etals.g); W.salle = salle(souris); W.fete = fete(sol); const objets = [W.dehors, W.salle.g, W.fete.g, W.cache, ...W.rang, W.canard.g, W.piece.g, ...Object.values(reperes).map(r => r.s)];
    return { foule: { lieu: 'echternach', n: 60, pigeons: 16, chiens: 4, chats: 2, places: W.etals.liste.map(o => [o.porte.x + o.f.nx * 3, o.porte.z + o.f.nz * 3, 2.2]), interdit: (x, z) => W.etals.liste.some(o => hypot(o.porte.x - x, o.porte.z - z) < 1.1) }, signes, depart, objets, brume: [130, 620], lumieres: false, lumiere: SOLEIL, jour: [2.4, 1.5], lacet: -1.12, tangage: .06, premiere: { oeil: V(-150, 95, 190), regard: V(-40, 0, -30) }, ombre: { cadre: {}, distance: 300, centre: V(0, 0, 0) }, sol,
      recul: k => ({ denzelt: V(5, 0, 5), or: V(-5, 0, -2), eglise: V(-5, 0, -4), saute: V(3, 0, 5), saisons: V(2, 0, 6), pavillon: V(-5, 0, 2), riviere: V(-2, 0, 6) })[k],
      chemin: (a, b) => { return C.route(a[0], a[1], b[0], b[1]); }, borner: q => { if (q.y > 200 || libre(q.x, q.z)) return; const p = carte.proche(q.x, q.z); if (p) { q.x = p[0]; q.z = p[1]; } },
      obstacles: (q, dx, dz, p) => { W.etals.tenir(q); const e = ou ? hypot(q.x - ou[1], q.z - ou[2]) : 9; if (e < 1.1) { const u = e ? (q.x - ou[1]) / e : 1, v = e ? (q.z - ou[2]) / e : 0; if (libre(ou[1] + u * 1.1, ou[2] + v * 1.1)) { q.x = ou[1] + u * 1.1; q.z = ou[2] + v * 1.1; } } /* on ne marche pas sur la souris */ if (libre(q.x, q.z)) return; const x = q.x - dx * p, z = q.z - dz * p; if (libre(q.x, z)) q.z = z; else if (libre(x, q.z)) q.x = x; else { q.x = x; q.z = z; } },
      // rien ne se met entre l'œil et le héros : contre un mur, la caméra se rapproche et monte un peu
      tenirCamera: (o, p) => { const a = p.x, b = p.y + 1.3, c = p.z, n = 16; for (let i = 1; i <= n; i++) { const k = i / n, x = a + (o.x - a) * k, y = b + (o.y - b) * k, z = c + (o.z - c) * k; if (toit(x, z) > y - .2) { const j = max(.12, (i - 1.6) / n), d = hypot(o.x - a, o.z - c) * j; o.set(a + (o.x - a) * j, b + (o.y - b) * j + .25 + max(0, 2.6 - d) * .75, c + (o.z - c) * j); return min(1, max(0, 3.3 - d) / 1.7); } } },
      anime: (t, dt) => { if (!W.pret) { C.anime(t, dt, depart, 60); return; } const p = P.ou(), dehors = !P.etat().plan; C.anime(t, dt, p, W.piece.g.visible ? 0 : max(0, P.oeil() - 12)); if (bouge) bouge(dt); if (!calme) W.canard.anime(t); W.piece.anime(t, calme); W.etals.anime(calme ? 0 : t, p); W.salle.anime(t, dt, calme); W.fete.anime(t, dt, calme); if (M.passe) M.passe(p, t, dt); for (const k in reperes) { const r = reperes[k]; r.s.visible = dehors; r.s.position.y = r.y + (calme ? 0 : .12 * sin(t * 2 + r.y * 9)); } cacher(p, t); } };
  }); W.pret = true;
  P.heros.objet.traverse(o => { o.frustumCulled = false; }); P.heros.objet.rotation.order = 'YXZ';
  const animer = (s, f, fini) => { let k = 0; bouge = dt => { k = min(1, k + (s ? dt / s : 1)); f(k, k * s); if (k === 1) { bouge = null; if (fini) fini(); } }; };
  // la souris se cache : la prochaine cachette non trouvée la plus proche ; il faut s'approcher
  let ou = null; function cacher(p, t) {
    if (p.y > 200) return; let d = 1e9, q = null; for (const c of S.CACHES) { if (M.trouves[c[0]] && (!ou || ou[0] !== c[0])) continue; const e = hypot(c[1] - p.x, c[2] - p.z); if (e < d) { d = e; q = c; } }
    if (q && (!ou || ou[0] !== q[0]) && !(ou && M.trouves[ou[0]] && hypot(ou[1] - p.x, ou[2] - p.z) < 9)) ou = q; W.cache.visible = !!ou; if (!ou) return;
    const e = hypot(ou[1] - p.x, ou[2] - p.z), vu = M.trouves[ou[0]]; W.cache.rotation.y = atan2(p.x - ou[1], p.z - ou[2]); W.cache.position.set(ou[1], C.sol(ou[1], ou[2]) + (vu && !calme ? abs(sin(t * 6)) * .25 : 0), ou[2]); if (!vu && e < 2.6 && M.cache && !P.etat().plan && M.cache(ou)) M.trouves[ou[0]] = 1;
  }
  let retour = null; const entrer = () => { if (!retour) retour = P.ou(); }, dedans = v => { W.piece.g.visible = v; if (v) P.placer(PIECE.x, PIECE.z - 20, 0, PIECE.y); };
  // la danse : cinq de front, le héros au milieu, vers la caméra ; u : le pas (0, 1, 2…), k : où l'on en est dans le saut ; tombe : tout le monde s'emmêle
  const DANSE = V(-46, 0, -62), VERS = .5, dirx = sin(VERS), dirz = cos(VERS);
  function danser(u, k, pied, tombe = 0) {
    const av = (u + k) * .42, cote = pied * .22 * sin(k * PI), h = abs(sin(k * PI)) * .34 * (1 - tombe); for (let i = 0; i < 5; i++) { const l = (i - 2) * .95 + cote, x = DANSE.x + dirx * av + dirz * l, z = DANSE.z + dirz * av - dirx * l, y = C.sol(x, z) + h; if (i === 2) { P.placer(x, z, VERS, y); P.heros.objet.rotation.z = pied * .12 * sin(k * PI) + tombe * .5; } else { const o = W.rang[i > 2 ? i - 1 : i]; o.position.set(x, y, z); o.rotation.set(0, VERS, pied * .16 * sin(k * PI) + tombe * [1.2, -.9, .8, -1.3][i > 2 ? i - 1 : i], 'YXZ'); } }
  }
  const poserRang = v => { W.rang.forEach((o, i) => { o.visible = v; o.scale.setScalar(1.15); }); };
  // sans danse, les quatre amies attendent en rang près du signe
  function attendre() { W.rang.forEach((o, i) => { const x = signes.saute.x + (i - 1.5) * .95 - 1, z = signes.saute.z - 2.2; o.visible = true; o.scale.setScalar(1.15); o.position.set(x, C.sol(x, z), z); o.rotation.set(0, .5, 0); }); }
  const D0 = W.canard.g.position.clone(); function nager(k, vers) { W.canard.g.position.x = D0.x + vers * 5 * sin(k * PI); W.canard.g.position.z = D0.z - vers * 3 * sin(k * PI); W.canard.g.rotation.y = 1.2 + vers * 1.4 * sin(k * PI); }
  function repos() { bouge = null; W.fete.ranger(); nager(0, 0); attendre(); P.heros.objet.visible = true; P.heros.objet.rotation.z = 0; if (W.piece.g.visible) dedans(false); if (retour) { P.placer(retour.x, retour.z); retour = null; } }
  // une boutique : on entre, la ville disparaît (le ciel reste), le héros aide, derrière le comptoir ; le doigt tourne un peu autour du comptoir
  function boutique(b, touche) { W.salle.ouvrir(b); W.dehors.visible = false; P.foule.couper(true); /* les passants restent dehors */ P.heros.objet.visible = true; P.placer(LIEU.x - 1.12, LIEU.z - .86, .3, LIEU.y + .22); const etroit = innerWidth < innerHeight; let tour = .1, haut = etroit ? .17 : .3; return { salle: W.salle, voir(v, glisse) { const plan = { c: V(LIEU.x + v[0] + .14, LIEU.y + COMPTOIR + v[1], LIEU.z), d: V(tour, haut, 1), l: max(etroit ? 1.24 : 1.36, v[2]), h: v[3], f: 42, touche: r => { touche(W.salle.touche(r)); return null; }, glisse: (dx, dy) => { if (glisse && glisse(dx)) return; tour = max(-.42, min(.42, tour - dx * 1.2)); haut = max(.12, min(.62, haut + dy)); plan.d.set(tour, haut, 1); } }; P.plan(plan); } }; }
  function sortir(b) { W.salle.fermer(); W.dehors.visible = true; P.foule.couper(false); const f = W.etals.liste.find(o => o.b === b); const x = f.porte.x + f.f.nx * .7, z = f.porte.z + f.f.nz * .7; P.poser({ p: V(x, C.sol(x, z), z), lacet: atan2(-140 - x, z - 88), tangage: .06 }); }      // on ressort face à la place
  function devant(b, loin = 2.1) { const f = W.etals.liste.find(o => o.b === b), x = f.porte.x + f.f.nx * loin, z = f.porte.z + f.f.nz * loin; P.poser({ p: V(x, C.sol(x, z), z), lacet: atan2(-f.f.nx, f.f.nz), tangage: .08 }); }
  // la fête : la table, les amies autour, le héros à table
  function feter(ids) { W.fete.mettre(ids); W.rang.forEach((o, i) => { const a = [-1.15, -.4, .4, 1.15][i], x = FETE[0] + a, z = FETE[1] - 1.05; o.visible = true; o.scale.setScalar(1); o.position.set(x, C.sol(x, z), z); o.rotation.set(0, -a * .2, 0); }); const x = FETE[0] - 1.72, z = FETE[1] - .1; P.placer(x, z, 1.2); P.heros.objet.visible = true; P.plan({ c: V(FETE[0], C.sol(...FETE) + 1.15, FETE[1]), d: V(.12, .42, 1), l: innerWidth < innerHeight ? 1.95 : 2.2, h: 1.15, f: 44 }); }
  // toucher une devanture de loin : le rayon du doigt, si aucun signe ni aucun toit n'est devant
  const viseur = new THREE.Raycaster(), Q = V(); let pose = null; cv.addEventListener('pointerdown', e => { pose = pose ? null : [e.clientX, e.clientY, e.pointerId]; }); cv.addEventListener('pointercancel', () => { pose = null; });
  cv.addEventListener('pointerup', e => { const a = pose; pose = null; const cam = C.regard(); if (!a || !cam || !M.vitrine || a[2] !== e.pointerId || hypot(e.clientX - a[0], e.clientY - a[1]) > 8) return; viseur.setFromCamera({ x: e.clientX / innerWidth * 2 - 1, y: 1 - e.clientY / innerHeight * 2 }, cam); const r = viseur.ray; for (const k in signes) if (r.distanceSqToPoint(Q.copy(signes[k]).setY(signes[k].y + .8)) < 1.1) return; M.vitrine(r); });
  const cachee = (r, d) => { for (let i = 1; i < d - 1.5; i += .8) { r.at(i, Q); if (C.toit(Q.x, Q.z) > Q.y) return true; } return false; };
  repos(); const face = (x, y, z, d, l, h, f) => ({ c: V(x, y, z), d: V(...d), l, h, f: f || 44 });
  return Object.assign({}, P, M, { quandCache: f => { M.cache = f; }, quandPasse: (f, v) => { M.passe = f; M.vitrine = v; }, trouves: M.trouves, C, animer, stop: () => { bouge = null; }, repos, dedans, entrer, danser, poserRang, nager, marquer: (k, v) => reperes[k].trouve(v), signes, etals: W.etals, salle: W.salle, fete: W.fete, boutique, sortir, cachee, devant, feter, vues: {
    denzelt: face(-121, 6.4, 64, [.8, 0, .6], 6.6, 5.4, 68), croix: face(-141, 3, 73, [.5, .1, .85], 4, 3.6), piece: { c: PIECE.clone().add(V(0, 1.25, -.1)), d: V(.18, .42, 1), l: 1.7, h: 1.25, f: 50 }, livre: { c: PIECE.clone().add(V(0, 1.1, .05)), d: V(.05, .66, 1), l: .95, h: .62, f: 40 }, eglise: face(-58, 14, -3, [-.8, .06, -.6], 14, 18, 66), danse: face(-44.4, 1.6, -59.8, [.55, .13, 1], 2.7, 1.5, 46), saisons: face(-103, 4.4, -176, [.32, .1, 1], 11, 5.6, 50), riviere: face(152, C.eau + 1, -283, [-.16, .24, 1], 5, 3, 46), large: face(152, C.eau + 1, -290, [.75, 1.25, .8], 24, 14, 46),
    oiseau: h => ({ vue: ({ W: w, H, libre }) => { const f = 46, t = tan(f * PI / 360), k = max(12 / (t * libre.h / H), 12 / (t * w / H * libre.w / w)), u = h * h * (3 - 2 * h), c = V(140, 8, -247), haut = c.clone().addScaledVector(V(-.02, 1, .16).normalize(), k); return { oeil: V(126, C.sol(126, -228) + 1.7, -226).lerp(haut, u), vise: V(140, 7, -247), f: 62 + (f - 62) * u }; } }) } });
}
