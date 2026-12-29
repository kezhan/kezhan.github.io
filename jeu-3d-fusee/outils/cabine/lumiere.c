/* La lumière de la cabine, calculée une fois pour toutes, sommet par sommet (cabine.py l'appelle).
 * Entrée : N sommets (position, normale : 6 float), T triangles (3 int) et leur groupe (1 = le siège du milieu), V sommets à éclairer.
 * Sortie : 4 float par sommet : lampe et recoins avec le siège du milieu, puis sans lui.   cc -O3 -march=native -fopenmp lumiere.c -lm -o lumiere */
#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>
typedef struct { float x, y, z; } V; typedef struct { float a[3], b[3]; int g, n; } B;      /* n > 0 : feuille, g = premier triangle ; sinon enfants g et g+1 */
static V *P, *N; static int *F, *G, *O, nb = 1; static B *T; static float *C;
static V sub(V a, V b) { V r = { a.x - b.x, a.y - b.y, a.z - b.z }; return r; } static float dot(V a, V b) { return a.x * b.x + a.y * b.y + a.z * b.z; }
static V cross(V a, V b) { V r = { a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x }; return r; } static V unit(V a) { float l = sqrtf(dot(a, a)) + 1e-9f; V r = { a.x / l, a.y / l, a.z / l }; return r; }
static int axe; static int cmp(const void *a, const void *b) { float d = C[3 * *(int *)a + axe] - C[3 * *(int *)b + axe]; return d < 0 ? -1 : d > 0; }
static void batir(int i, int d, int f) {
  B *b = T + i; for (int k = 0; k < 3; k++) { b->a[k] = 1e9f; b->b[k] = -1e9f; }
  for (int t = d; t < f; t++) for (int k = 0; k < 3; k++) { float *p = (float *)&P[F[3 * O[t] + k]]; for (int q = 0; q < 3; q++) { if (p[q] < b->a[q]) b->a[q] = p[q]; if (p[q] > b->b[q]) b->b[q] = p[q]; } }
  if (f - d <= 4) { b->g = d; b->n = f - d; return; }
  axe = 0; for (int k = 1; k < 3; k++) if (b->b[k] - b->a[k] > b->b[axe] - b->a[axe]) axe = k; qsort(O + d, f - d, sizeof(int), cmp);
  int g = nb; nb += 2; b->g = g; b->n = 0; int m = (d + f) / 2; batir(g, d, m); batir(g + 1, m, f);
}
/* distance du premier obstacle, au plus m ; sans : on traverse le siège du milieu */
static float tirer(V o, V d, float m, int sans) {
  float di[3] = { 1 / (fabsf(d.x) < 1e-8f ? 1e-8f : d.x), 1 / (fabsf(d.y) < 1e-8f ? 1e-8f : d.y), 1 / (fabsf(d.z) < 1e-8f ? 1e-8f : d.z) }, oo[3] = { o.x, o.y, o.z }; int pile[64], s = 0; pile[s++] = 0;
  while (s) { B *b = T + pile[--s]; float t0 = 0, t1 = m; for (int k = 0; k < 3; k++) { float a = (b->a[k] - oo[k]) * di[k], c = (b->b[k] - oo[k]) * di[k]; if (a > c) { float e = a; a = c; c = e; } if (a > t0) t0 = a; if (c < t1) t1 = c; } if (t0 > t1) continue;
    if (!b->n) { pile[s++] = b->g; pile[s++] = b->g + 1; continue; }
    for (int i = b->g; i < b->g + b->n; i++) { int t = O[i]; if (sans && G[t] == 1) continue; V a = P[F[3 * t]], e1 = sub(P[F[3 * t + 1]], a), e2 = sub(P[F[3 * t + 2]], a), h = cross(d, e2); float q = dot(e1, h); if (fabsf(q) < 1e-9f) continue; q = 1 / q; V w = sub(o, a); float u = q * dot(w, h); if (u < 0 || u > 1) continue; V k = cross(w, e1); float v = q * dot(d, k); if (v < 0 || u + v > 1) continue; float r = q * dot(e2, k); if (r > 1e-3f && r < m) m = r; } }
  return m;
}
static float hal(unsigned i, unsigned b) { float f = 1, r = 0; while (i) { f /= b; r += f * (i % b); i /= b; } return r; }
int main(int c, char **v) {
  int n[2], nl; FILE *f = fopen(v[1], "rb"); fread(n, 4, 2, f); fread(&nl, 4, 1, f); float L[8][5]; fread(L, 20, nl, f); int nv = n[0], nt = n[1]; P = malloc(12L * nv); N = malloc(12L * nv); F = malloc(12L * nt); G = malloc(4L * nt); O = malloc(4L * nt); C = malloc(12L * nt); T = malloc(sizeof(B) * 2L * nt);
  fread(P, 12, nv, f); fread(N, 12, nv, f); fread(F, 12, nt, f); fread(G, 4, nt, f); fclose(f);
  for (int t = 0; t < nt; t++) { O[t] = t; for (int k = 0; k < 3; k++) C[3 * t + k] = (((float *)&P[F[3 * t]])[k] + ((float *)&P[F[3 * t + 1]])[k] + ((float *)&P[F[3 * t + 2]])[k]) / 3; } batir(0, 0, nt);
  float *R = malloc(16L * nv); const int NA = 128, NS = 24;
  #pragma omp parallel for schedule(dynamic, 256)
  for (int i = 0; i < nv; i++) { V nn = unit(N[i]), a = fabsf(nn.x) > .7f ? (V){ 0, 1, 0 } : (V){ 1, 0, 0 }, t = unit(cross(a, nn)), u = cross(nn, t), o = { P[i].x + nn.x * .35f, P[i].y + nn.y * .35f, P[i].z + nn.z * .35f }; float tour = hal(i + 1, 7) * 6.2832f;
    for (int e = 0; e < 2; e++) { float ao = 0, li = 0;
      for (int k = 0; k < NA; k++) { float r = sqrtf(hal(k + 1, 2)), p = 6.2832f * hal(k + 1, 3) + tour, x = r * cosf(p), y = r * sinf(p), z = sqrtf(1 - r * r); V d = { t.x * x + u.x * y + nn.x * z, t.y * x + u.y * y + nn.y * z, t.z * x + u.z * y + nn.z * z }; ao += sqrtf(tirer(o, d, 60, e) / 60); }
      for (int l = 0; l < nl; l++) for (int k = 0; k < NS; k++) { float cz = 1 - 2 * hal(k + 1, 2), p = 6.2832f * hal(k + 1, 3) + tour, s = sqrtf(1 - cz * cz) * L[l][4]; V q = { L[l][0] + s * cosf(p), L[l][1] + s * sinf(p), L[l][2] + cz * L[l][4] }, d = sub(q, o); float D = sqrtf(dot(d, d)); d = unit(d); float cs = dot(d, nn); cs = (cs + .15f) / 1.15f; if (cs <= 0) continue; if (tirer(o, d, D - .1f, e) >= D - .2f) li += L[l][3] * cs / (1 + D * D / 6400) / NS; }
      R[4 * i + 2 * e] = li; R[4 * i + 2 * e + 1] = ao / NA; } }
  f = fopen(v[2], "wb"); fwrite(R, 16, nv, f); fclose(f); return 0;
}
