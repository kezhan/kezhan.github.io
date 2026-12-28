/* Le mouvement entre deux poses : on prend son élan, on part, on arrive, on amortit. Sans dessin : lu par le dojo, le studio de danse et verifier.js.
 * meler(A, B, k) : la pose exacte entre A et B. force(A, B, d) : faut-il un élan avant d'aller de A à B en d secondes ? charger(P, A, B, e) : la pose P, ramassée avant le départ (e de 0 à 1) ; les pieds ne bougent jamais.
 * partir(A, B, k, d, e) : le trajet ; le bassin tourne d'abord, les mains suivent, et l'élan se vide. enDanse(l, i, k, s) : un pas de danse, où l'élan se prend pendant la fin du temps d'avant (s : secondes par temps). */
const doux = k => { k = Math.min(1, Math.max(0, k)); return k * k * (3 - 2 * k); }, vif = k => 1 - Math.pow(1 - Math.min(1, Math.max(0, k)), 3), entre = (a, b, x) => Math.min(b, Math.max(a, x)), mel = (a, b, k) => a.map((x, i) => x + (b[i] - x) * k);
export const PRISE = 0.17;      // la durée de l'élan, en secondes
export function meler(A, B, k, kv = k, km = k) {
  const m = (a, b, q = k) => a + (b - a) * q, N = (a, b, d) => a || b ? mel(a || d, b || d, k) : null, r = { b: mel(A.b, B.b, k), a: m(A.a, B.a), v: m(A.v, B.v, kv), p: m(A.p, B.p, kv), t: m(A.t, B.t), o: k < 0.5 ? A.o : B.o, gG: N(A.gG, B.gG, [0, 0.05, 1]), gD: N(A.gD, B.gD, [0, 0.05, 1]) };
  ['pG', 'pD'].forEach(n => { r[n] = mel(A[n], B[n], k); }); ['mG', 'mD', 'cG', 'cD'].forEach(n => { r[n] = mel(A[n], B[n], km); }); return r;
}
const saute = (A, B) => B.b[1] - A.b[1] > 0.15 && B.pG[1] + B.pD[1] > 0.1, tombe = (A, B) => A.b[1] - B.b[1] > 0.3 && A.pG[1] > 0.1 && A.pD[1] > 0.1;
export function force(A, B, d) { if (saute(A, B)) return 1; const bouge = Math.max(...['mG', 'mD'].map(n => Math.hypot(B[n][0] - A[n][0], B[n][1] - A[n][1], B[n][2] - A[n][2]))); return d < 0.36 && bouge > 0.12 ? 1 : ['pG', 'pD'].some(n => A[n][1] < 0.05 && B[n][1] > 0.3) ? 0.7 : 0; }
export function charger(P, A, B, e) {
  if (!e) return P; const r = Object.assign({}, P), s = saute(A, B), D = n => [0, 1, 2].map(i => B[n][i] - A[n][i]), db = D('b');
  // le corps se tasse et recule un peu ; le bassin s'enroule du côté qui va frapper
  const l = Math.hypot(db[0], db[2]) || 1, recul = Math.min(0.03, l * 0.12); r.b = [P.b[0] - db[0] / l * recul * e, P.b[1] - (s ? 0.055 : 0.022) * e, P.b[2] - db[2] / l * recul * e];
  const arme = entre(-1, 1, (D('mG')[2] - D('mD')[2]) / 0.5); r.v = P.v + (s ? 0 : entre(-0.24, 0.24, (A.v - B.v) * 0.3 + arme * 0.17)) * e; if (s) r.p = P.p + 0.07 * e;
  // la main qui part recule d'abord ; celle qui revient s'étire à peine
  ['mG', 'mD'].forEach(n => { const d = D(n), g = Math.hypot(...d), q = g < 0.03 ? 0 : -Math.min(0.11, g * 0.3) * (d[2] < -0.05 ? 0.25 : 1) / g * e; r[n] = [0, 1, 2].map(i => P[n][i] + d[i] * q).concat(P[n].slice(3)); }); return r;
}
export function partir(A, B, k, d, e = 0) {
  if (k >= 1) return B; const f = d < 0.36 ? vif : doux, x = d < 0.36 ? 0.16 : 0.08, P = meler(A, B, f(k), f(k * (1 + x * 2)), f((k - x) / (1 - x))); return e ? charger(P, A, B, e * (1 - doux(k / 0.4))) : P;
}
export function enDanse(l, i, k, s) {
  const A = l[i][1], B = l[i + 1][1], d = (l[i + 1][0] - l[i][0]) * s, haut = saute(A, B) && B.pG[1] > 0.2, bas = tombe(A, B), Z = l[i - 1] && l[i - 1][1], C = l[i + 2] && l[i + 2][1];
  const u = l[i + 1][0] - l[i][0] > 1.5 ? Math.min(1, k * 1.15) : k, monte = x => Math.pow(x, 1.4) * (2.4 - 1.4 * x), q = haut ? monte(u) : bas ? 1 - monte(1 - u) : doux(u);      // en l'air : vite en bas, lentement en haut
  let P = meler(A, B, q, haut || bas ? q : doux(u * 1.16), haut || bas ? q : doux((u - 0.08) / 0.92));
  if (Z && saute(A, B)) P = charger(P, A, B, 1 - doux(k / 0.35)); if (C && saute(B, C)) { const r = Math.min(0.6, 0.24 / d); P = charger(P, B, C, doux((k - 1 + r) / r)); }
  if (Z && tombe(Z, A)) { const g = Math.sin(Math.PI * Math.min(1, k * d / 0.34)); P = Object.assign({}, P, { b: [P.b[0], P.b[1] - 0.045 * g, P.b[2]], p: P.p + 0.05 * g }); } return P;      // l'atterrissage s'enfonce, puis remonte
}
