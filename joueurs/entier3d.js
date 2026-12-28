/* Le personnage du joueur en entier, avec un vrai corps : des bras et des jambes qui plient, des mains à doigts, une salopette de sa couleur, et les habits qu'il a gagnés.
 *   import { entier } from './entier3d.js';   const p = await entier(joueur);  scene.add(p.objet);
 * Il s'emploie comme creer() de perso3d.js : jouer(geste), allure(vitesse), mine, regarder, appuyer, vetir, temps(dt). Le corps vient de corps3d.js, la tête de perso3d.js ; ici, seulement les gestes : où vont le bassin, les pieds et les mains, instant par instant. */
import { corps, THREE } from './corps3d.js';
export { THREE };
const JAMBES = 0.72, TETE = 0.74, DEBOUT = 0.095 + 0.84 * JAMBES * 0.996, { sin, cos, abs, min, max, PI } = Math;
const lisse = x => { x = min(1, max(0, x)); return x * x * (3 - 2 * x); }, vers = (a, b, k) => a.map((v, i) => v + ((b[i] === undefined ? v : b[i]) - v) * k);
const REPOS = { mG: [0.345, -0.055, 0.09, 0.5], mD: [-0.345, -0.055, 0.09, 0.5], cG: [0.5, 0, -1], cD: [-0.5, 0, -1] };

// la marche et la course : un pied posé recule exactement à la vitesse du sol (il ne glisse pas), l'autre passe devant. v : vitesse, en hauteurs du corps (il mesure à peu près 2) ; c : où il en est dans son double pas, de 0 à 1.
export const foulee = v => { const r = lisse((v - 1.5) / 1.6), pose = 0.6 - 0.26 * r, long = min(0.56, 0.2 + v * 0.17); return { r, pose, long, cadence: v * pose / long }; };
function courir(P, c, v) {
  const { r, pose, long } = foulee(v), pas = (x, s) => { x = ((x % 1) + 1) % 1; if (x < pose) { const u = x / pose, t = lisse((u - 0.6) / 0.4); return [s * (0.085 - r * 0.02), t * 0.05, long * (0.5 - u), s * 0.1, 0.22 * (1 - lisse(u * 6)) - t * 0.55]; } const u = (x - pose) / (1 - pose), e = lisse(u); return [s * (0.085 - r * 0.02), 0.05 * (1 - u) + sin(PI * Math.pow(u, 0.75)) * (0.09 + r * 0.17), long * (e - 0.5), s * 0.1, -0.55 - 0.45 * r * sin(PI * min(1, u * 1.6)) + 0.77 * lisse(u * 1.5 - 0.5)]; };
  P.pG = pas(c, 1); P.pD = pas(c + 0.5, -1); const b = cos((c - pose / 2) * 2 * PI), h = cos((c - pose / 2) * 4 * PI);      // b : 1 quand la jambe gauche passe sous lui
  const s = P.pG[2] / long * 2; P.b = [b * 0.022 * (1 - r * 0.4), DEBOUT - 0.04 - r * 0.035 + h * (0.014 - r * 0.045), 0]; P.p = 0.05 + r * 0.17; P.v = -s * (0.13 + r * 0.08); P.t = -P.p * 0.6;
  const main = (s, a) => [s * (0.33 - r * 0.05), -0.04 + r * (0.2 + a * 0.1) + abs(a) * 0.03, 0.08 + r * 0.08 + a * (0.17 + r * 0.1), 0.5]; P.mG = main(1, -s); P.mD = main(-1, s); P.cG = [0.35, -0.2 * r, -1]; P.cD = [-0.35, -0.2 * r, -1]; P.o = 0.86 - 0.5 * r;
}
export const ELAN = 0.17;      // le temps de se tasser avant un grand bond
// la pose d'un geste : g son nom, k où il en est (secondes), t l'horloge, sage : pas de balancement
export function poseDe(g, k, t, sage, pas = 0, v0 = 1.6) {
  const v = sage ? 0 : 1, h = sin(t * 1.15) * v, P = { b: [h * 0.014, DEBOUT, 0], a: 0, v: h * 0.03, p: 0, t: 0, pG: [0.125, 0, 0.01, 0.32, 0], pD: [-0.125, 0, 0.01, -0.32, 0], mG: REPOS.mG.slice(), mD: REPOS.mD.slice(), cG: REPOS.cG, cD: REPOS.cD, gG: null, gD: null, o: 0.86 };
  P.mG[2] += sin(t * 1.75) * 0.012 * v; P.mD[2] -= sin(t * 1.75) * 0.012 * v;
  if (g === 'marche') courir(P, pas, v0);
  else if (g === 'vol') {      // le grand bond : il se tasse, pousse, s'ouvre en l'air, puis ramène ses pieds sous lui pour se poser
    const e = k < ELAN ? sin(k / ELAN * PI / 2) : 1 - lisse((k - ELAN) / 0.13), u = max(0, k - ELAN) / 0.85, o = lisse(u / 0.24) * (1 - lisse((u - 0.55) / 0.35)), f = lisse((u - 0.55) / 0.35);
    P.b[1] += -0.16 * e; P.p = 0.3 * e + 0.12 * o + 0.02 * f; P.t = -0.2 * o; P.v = -0.18 * o;
    P.pG = vers(vers(P.pG, [0.1, 0.2, 0.3, 0.12, 0.25], o), [0.13, 0.03, 0.1, 0.2, 0.3], f); P.pD = vers(vers(P.pD, [-0.1, 0.17, -0.33, -0.12, -1.0], o), [-0.13, 0.03, 0.05, -0.2, 0.3], f);
    P.mG = vers(vers(vers(P.mG, [0.34, 0.05, -0.26], e), [0.5, 0.56, -0.02], o), [0.5, 0.36, 0.14], f); P.mD = vers(vers(vers(P.mD, [-0.34, 0.05, -0.26], e), [-0.36, 0.72, 0.26], o), [-0.5, 0.36, 0.14], f); P.cG = vers(P.cG, [1, -0.4, -0.2], max(o, f)); P.cD = vers(P.cD, [-1, -0.4, -0.2], max(o, f)); P.o = 0.86 + 0.14 * o;
  } else if (g === 'salue') {      // la main monte à côté de la tête, et fait bonjour ; l'autre suit un peu
    const m = lisse(min(k * 4.5, (1.7 - k) * 4)), a = sin(k * 12); P.mD = vers(P.mD, [-0.53 - a * 0.075, 0.76 - abs(a) * 0.015, 0.16, 0.5], m); P.cD = vers(P.cD, [-0.5, -1, 0], m); P.o = 0.86 + 0.14 * m; P.b[0] += 0.03 * m; P.v -= 0.1 * m; P.mG = vers(P.mG, [0.35, 0.03, 0.02, 0.5], m);
  } else if (g === 'saute') {      // il plie, il monte bras levés, il amortit
    const u = k / 0.95, pre = u < 0.24 ? sin(u / 0.24 * PI) : 0, air = u < 0.24 ? 0 : u < 0.78 ? sin((u - 0.24) / 0.54 * PI) : 0, fin = u < 0.78 ? 0 : sin((u - 0.78) / 0.22 * PI);
    P.b[1] += air * 0.5 - pre * 0.17 - fin * 0.13; P.p = pre * 0.22 + fin * 0.14; const bras = lisse(air * 1.8); P.mG = vers(vers(P.mG, [0.36, 0.0, -0.2], pre), [0.5, 0.74, 0.1], bras); P.mD = vers(vers(P.mD, [-0.36, 0.0, -0.2], pre), [-0.5, 0.74, 0.1], bras); P.cG = vers(P.cG, [1, -0.2, 0], bras); P.cD = vers(P.cD, [-1, -0.2, 0], bras); P.o = 0.86 + bras * 0.14;
    P.pG = [0.125 + air * 0.09, air * 0.55, -air * 0.08, 0.32, -air * 0.55]; P.pD = [-0.125 - air * 0.09, air * 0.55, -air * 0.08, -0.32, -air * 0.55];
  } else if (g === 'danse') {      // d'un pied sur l'autre, les bras qui ondulent
    const m = lisse(min(k * 3, (2.6 - k) * 3)), a = sin(k * 7), r = abs(cos(k * 7)); P.b = [P.b[0] + a * 0.1 * m, P.b[1] - (0.05 + r * 0.04) * m, 0]; P.v = a * 0.35 * m; P.t = 0; P.mG = vers(P.mG, [0.45, 0.42 + a * 0.24, 0.16], m); P.mD = vers(P.mD, [-0.45, 0.42 - a * 0.24, 0.16], m); P.cG = vers(P.cG, [0.8, -0.8, 0], m); P.cD = vers(P.cD, [-0.8, -0.8, 0], m); P.pG = [0.15, max(0, -a) * 0.1 * m, 0.02, 0.32, -max(0, -a) * 0.4 * m]; P.pD = [-0.15, max(0, a) * 0.1 * m, 0.02, -0.32, -max(0, a) * 0.4 * m];
  } else if (g === 'triste') {      // tout descend : la tête, les épaules, les mains
    const m = lisse(min(k * 3, (1.5 - k) * 4)); P.b[1] -= 0.035 * m; P.p = 0.17 * m; P.t = 0.42 * m; P.v += sin(k * 5) * 0.05 * m; P.mG = vers(P.mG, [0.17, -0.02, 0.25, 0.4], m); P.mD = vers(P.mD, [-0.17, -0.02, 0.25, 0.4], m); P.pG[3] = 0.32 - 0.4 * m; P.pD[3] = -0.32 + 0.4 * m;
  } else if (g === 'sursaute') {      // un petit bond, les mains qui s'ouvrent
    const u = k / 0.7, a = sin(min(1, u * 1.6) * PI), m = lisse(u * 5) * (1 - lisse(u * 2.2 - 1.2)); P.b[1] += a * 0.13; P.b[2] -= m * 0.03; P.p = -0.08 * m; P.t = -0.1 * m; P.mG = vers(P.mG, [0.47, 0.42, 0.2, 0.5], m); P.mD = vers(P.mD, [-0.47, 0.42, 0.2, 0.5], m); P.cG = vers(P.cG, [0.6, -1, -0.2], m); P.cD = vers(P.cD, [-0.6, -1, -0.2], m); P.o = 0.86 + 0.14 * m; P.pG[1] = P.pD[1] = a * 0.12; P.pG[4] = P.pD[4] = -a * 0.3;
  } else if (g === 'pense') {      // une main au menton, l'autre bras tient le coude
    const m = lisse(k * 2.6); P.b[0] -= 0.035 * m; P.v += 0.12 * m; P.t = 0.04 * m; P.mD = vers(P.mD, [-0.1, 0.5 + sin(t * 1.3) * 0.006 * v, 0.33, 0.62], m); P.cD = vers(P.cD, [-0.5, -1, 0.1], m); P.mG = vers(P.mG, [-0.06, 0.2, 0.27, 0.4], m); P.cG = vers(P.cG, [0.8, -0.7, 0], m); P.o = 0.86 - 0.5 * m; P.pG = vers(P.pG, [0.16, 0, 0.09, 0.5, 0], m);
  }
  return P;
}

export async function entier(j, options = {}) {
  const c = await corps(j, { tenue: 'ville', tete: TETE, jambes: JAMBES, calme: options.calme, maille: options.maille }), f = c.visage; let t = options.t === undefined ? Math.random() * 9 : options.t, tg = 0, dernier = 'attend', P = null, depart = null, pas = 0, vitesse = 1.6;
  if (options.ombres === false) c.objet.traverse(x => { x.castShadow = x.receiveShadow = false; });
  function temps(dt) {
    dt = min(dt, 0.05); t += dt; const g = f.geste(); if (g !== dernier) { dernier = g; tg = 0; depart = P; if (g === 'marche') pas = 0; } else tg += dt; if (g === 'marche') pas += dt * foulee(vitesse).cadence; const N = poseDe(g, tg, t, options.calme, pas, vitesse);
    // d'un geste à l'autre, le corps part de la pose où il était
    if (depart && dt > 0) { const k = lisse(tg / 0.16); if (k >= 1) depart = null; else ['b', 'pG', 'pD', 'mG', 'mD', 'cG', 'cD'].forEach(n => { N[n] = vers(depart[n], N[n], k); }); }
    P = N; c.poser(P, dt);
  }
  function jouer(g, apres) { if (g === 'marche' && f.geste() === 'marche') return; f.jouer(g, apres); dernier = ''; tg = 0; }
  temps(0); return { objet: c.objet, jeter: c.jeter, vetir: c.vetir, habits: c.habits, jouer, allure: v => { vitesse = v; }, temps, mine: f.mine, regarder: f.regarder, geste: f.geste, humeur: f.humeur, appuyer: f.appuyer };
}
