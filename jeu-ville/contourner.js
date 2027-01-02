/* Inside a room, the way round the furniture. contourner(S, W, L, [x, z], [x, z]) → the points to walk through, from the first to the nearest place one can stand in by the second.
 * A grid of 12 cm, the shortest way on it, then the corners one does not need are taken away. */
const PAS = .125, { hypot, round, ceil, floor, max, min, abs, SQRT2 } = Math;
export function contourner(S, W, L, de, vers) {      // wide of the corners if there is room, closer if not
  const fin = l => hypot(l[l.length - 1][0] - vers[0], l[l.length - 1][1] - vers[1]), a = cherche(S, W, L, de, vers, .48); if (fin(a) < .05) return a; const b = cherche(S, W, L, de, vers, .38); return fin(b) < fin(a) - .3 ? b : a;
}
function cherche(S, W, L, de, vers, r) {
  const libre = (x, z) => S.passe(x, z, 0, x, z, r), droit = (a, b) => { const d = hypot(b[0] - a[0], b[1] - a[1]), n = ceil(d / .12); for (let i = 1; i <= n; i++) if (!libre(a[0] + (b[0] - a[0]) * i / n, a[1] + (b[1] - a[1]) * i / n)) return false; return true; };
  if (droit(de, vers)) return [de, vers];
  const nx = 2 * ceil(W / PAS) + 1, nz = ceil(L / PAS) + 1, X = i => (i % nx - (nx - 1) / 2) * PAS, Z = i => -floor(i / nx) * PAS, N = nx * nz, D = new Float32Array(N).fill(1e9), P = new Int32Array(N).fill(-1), vu = new Uint8Array(N), ok = new Int8Array(N).fill(-1), peut = i => ok[i] < 0 ? ok[i] = libre(X(i), Z(i)) ? 1 : 0 : ok[i];
  const c0 = min(nx - 1, max(0, round(de[0] / PAS) + (nx - 1) / 2)), l0 = min(nz - 1, max(0, round(-de[1] / PAS))), tas = []; 
  for (let a = -1; a < 2; a++) for (let b = -1; b < 2; b++) { const c = c0 + a, l = l0 + b, i = l * nx + c; if (c < 0 || l < 0 || c >= nx || l >= nz || !peut(i)) continue; D[i] = hypot(X(i) - de[0], Z(i) - de[1]); tas.push(i); }
  let bon = -1, ecart = hypot(vers[0] - de[0], vers[1] - de[1]) - .05;
  // the room is small: take the nearest of those that wait
  while (tas.length) { let k = 0; for (let j = 1; j < tas.length; j++) if (D[tas[j]] < D[tas[k]]) k = j; const i = tas[k]; tas[k] = tas[tas.length - 1]; tas.pop(); if (vu[i]) continue; vu[i] = 1; const e = hypot(X(i) - vers[0], Z(i) - vers[1]); if (e < ecart - .001) { ecart = e; bon = i; if (e < PAS * .75) break; }
    const c = i % nx, l = floor(i / nx); for (let a = -1; a < 2; a++) for (let b = -1; b < 2; b++) { const C = c + a, Q = l + b, n = Q * nx + C; if (!a && !b || C < 0 || Q < 0 || C >= nx || Q >= nz || vu[n] || !peut(n) || a && b && (!peut(l * nx + C) || !peut(Q * nx + c))) continue; const d = D[i] + (a && b ? SQRT2 : 1) * PAS; if (d < D[n]) { D[n] = d; P[n] = i; tas.push(n); } } }
  if (bon < 0) return [de, de.slice()];
  const l = []; for (let i = bon; i >= 0; i = P[i]) l.unshift([X(i), Z(i)]); l.unshift(de); if (droit(l[l.length - 1], vers)) l.push(vers);
  const s = [l[0]]; for (let i = 0; i < l.length - 1;) { let j = l.length - 1; while (j > i + 1 && !droit(l[i], l[j])) j--; s.push(l[j]); i = j; } return s;
}
