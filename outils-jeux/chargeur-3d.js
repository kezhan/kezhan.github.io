// Va chercher un modèle 3D compressé (modeles/*.glb.gz) et le rend tel quel, à donner à GLTFLoader.parseAsync.
// Fichier commun, copié dans chaque jeu par outils-jeux/partager-glb.js : modifier outils-jeux/chargeur-3d.js, pas la copie.
// Le navigateur décompresse lui-même quand il sait le faire ; les tablettes plus anciennes passent par « gonfle », ci-dessous.
const dodo = ms => new Promise(r => setTimeout(r, ms));

/** Pause entre deux étapes du travail de fond : longue tant que l'enfant regarde ou touche l'écran, nulle s'il attend déjà. */
let touche = 0, ecoute = false;
export async function repos() {
  if (!ecoute) { ecoute = true; for (const e of ['pointerdown', 'pointerup']) addEventListener(e, () => { touche = performance.now(); }, { capture: true, passive: true }); }
  const attend = () => document.body.getAttribute('data-ecran') === 'charge', debut = performance.now();
  do await dodo(attend() ? 0 : 40); while (!attend() && (performance.now() - debut < 160 || performance.now() - touche < 400));
}

let voixPrete = false;
/** Montre d'abord l'appui sur le bouton, puis fait le travail une fois l'image affichée. */
export function apresAppui(bouton, f, voix = false) {
  if (bouton.classList.contains('appuye')) return;          // un doigt qui tape deux fois ne compte qu'une fois
  // voix = le son est mis. Sur iPad, elle n'a le droit de parler que si elle a commencé pendant l'appui : un mot vide, une seule fois
  if (voix && !voixPrete && window.speechSynthesis) { voixPrete = true; try { const u = new SpeechSynthesisUtterance(' '); u.volume = 0; u.lang = 'fr-FR'; speechSynthesis.speak(u); } catch (e) { /* tant pis */ } }
  bouton.classList.add('appuye'); let fait = false; const va = () => { if (fait) return; fait = true; bouton.classList.remove('appuye'); f(); };
  requestAnimationFrame(() => setTimeout(va, 0)); setTimeout(va, 250);      // onglet caché : pas d'image, on y va quand même
}

/** Donne à la toile sa taille et sa finesse, sans refaire sa mémoire quand rien ne change (three.js la referait à chaque appel). */
export function ajuste(rendu, l, h, finesse = rendu.getPixelRatio()) {
  const t = { set(x, y) { this.x = x; this.y = y; return this; } };
  if (rendu.getPixelRatio() !== finesse) rendu.setPixelRatio(finesse);
  rendu.getSize(t); if (t.x !== l || t.y !== h) rendu.setSize(l, h, false);
}

let coin = null;
/** Une petite image de l × h points, prise dans un coin de la toile. On ne change pas la taille de la toile : ce serait
    refaire toute sa mémoire à chaque image, et le doigt attendrait. Au jeu de redessiner sa scène ensuite. */
export function petiteImage(rendu, l, h, dessine, type = 'image/jpeg', qualite = .86) {
  const t = rendu.domElement, pr = rendu.getPixelRatio(), taille = { set(x, y) { this.x = x; this.y = y; return this; } }; rendu.getSize(taille);
  if (t.width < l || t.height < h) {                        // toile trop petite : on l'agrandit le temps de l'image
    rendu.setPixelRatio(1); rendu.setSize(l, h, false); dessine(); const u = t.toDataURL(type, qualite);
    rendu.setPixelRatio(pr); rendu.setSize(taille.x, taille.y, false); return u;
  }
  if (!coin) coin = document.createElement('canvas').getContext('2d', { willReadFrequently: true });
  coin.canvas.width = l; coin.canvas.height = h;
  rendu.setViewport(0, 0, l / pr, h / pr); rendu.setScissor(0, 0, l / pr, h / pr); rendu.setScissorTest(true);
  dessine();
  // on ne relit que ce coin : copier la toile entière prendrait dix fois plus de temps
  const gl = rendu.getContext(), px = new Uint8Array(l * h * 4), im = coin.createImageData(l, h); gl.readPixels(0, 0, l, h, gl.RGBA, gl.UNSIGNED_BYTE, px);
  for (let j = 0; j < h; j++) im.data.set(px.subarray((h - 1 - j) * l * 4, (h - j) * l * 4), j * l * 4);
  for (let k = 3; k < px.length; k += 4) { const a = im.data[k]; if (a && a < 255) for (let q = 1; q < 4; q++) im.data[k - q] = Math.min(255, im.data[k - q] * 255 / a); }
  coin.putImageData(im, 0, 0);
  rendu.setScissorTest(false); rendu.setViewport(0, 0, taille.x, taille.y); return coin.canvas.toDataURL(type, qualite);
}

/** Rend les octets du modèle. avance(k) suit l'arrivée, de 0 à 1. Trois essais, puis l'erreur remonte au jeu. */
export async function cherche(url, avance) {
  for (let essai = 0; ; essai++) {
    try { return await essaie(url, avance); }
    catch (e) { if (essai >= 2) throw e; await dodo(essai ? 2500 : 800); }
  }
}
async function essaie(url, avance) {
  const stop = new AbortController(); let garde = 0;
  const veille = () => { clearTimeout(garde); garde = setTimeout(() => stop.abort(), 20000); };      // vingt secondes sans rien recevoir : on redemande
  try {
    veille(); const r = await fetch(url, { signal: stop.signal }); if (!r.ok) throw new Error(url + ' : ' + r.status);
    const total = +r.headers.get('Content-Length') || 0, morceaux = []; let recu = 0;
    if (r.body && r.body.getReader) { const l = r.body.getReader(); for (;;) { const { done, value } = await l.read(); if (done) break; veille(); morceaux.push(value); recu += value.length; if (avance && total) avance(Math.min(1, recu / total)); } }
    else { const b = new Uint8Array(await r.arrayBuffer()); morceaux.push(b); recu = b.length; }
    clearTimeout(garde);
    const b = new Uint8Array(recu); let p = 0; for (const m of morceaux) { b.set(m, p); p += m.length; }
    const x = await ouvre(b); if (avance) avance(1); return x;
  } finally { clearTimeout(garde); }
}
async function ouvre(b) {
  if (b[0] === 0x1f && b[1] === 0x8b) {                    // sinon, le serveur l'a déjà décompressé en route
    if (window.DecompressionStream) b = new Uint8Array(await new Response(new Blob([b]).stream().pipeThrough(new DecompressionStream('gzip'))).arrayBuffer());
    else b = gonfle(b);
  }
  if (b[0] !== 0x67 || b[1] !== 0x6c || b[2] !== 0x54 || b[3] !== 0x46) throw new Error('modèle illisible');
  return b.byteOffset || b.byteLength !== b.buffer.byteLength ? b.slice().buffer : b.buffer;
}

/** Décompresse un fichier gzip simple (RFC 1951 et 1952), sans l'aide du navigateur. */
export function gonfle(b) {
  let p = 10, n = 0, nb = 0, q = 0; const drap = b[3];
  if (drap & 4) p += 2 + b[p] + b[p + 1] * 256;
  if (drap & 8) while (b[p++]);
  if (drap & 16) while (b[p++]);
  if (drap & 2) p += 2;
  const f = b.length - 4, out = new Uint8Array((b[f] | b[f + 1] << 8 | b[f + 2] << 16 | b[f + 3] << 24) >>> 0);
  const bits = k => { while (nb < k) { n |= b[p++] << nb; nb += 8; } const v = n & (1 << k) - 1; n >>>= k; nb -= k; return v; };
  const table = l => {                                      // un code de Huffman : combien de codes par longueur, et leurs symboles dans l'ordre
    const c = new Uint16Array(16), s = new Uint16Array(l.length), d = new Uint16Array(16); for (const x of l) c[x]++; c[0] = 0;
    for (let i = 1; i < 16; i++) d[i] = d[i - 1] + c[i - 1]; l.forEach((x, i) => { if (x) s[d[x]++] = i; }); return { c, s };
  };
  const lis = t => { let code = 0, premier = 0, i = 0; for (let k = 1; k < 16; k++) { code |= bits(1); const c = t.c[k]; if (code - c < premier) return t.s[i + code - premier]; i += c; premier = premier + c << 1; code <<= 1; } throw new Error('modèle abîmé'); };
  const L0 = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258], LX = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0];
  const D0 = [1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577];
  for (let dernier = 0; !dernier;) {
    dernier = bits(1); const genre = bits(2);
    if (genre === 0) { n = nb = 0; const l = b[p] | b[p + 1] << 8; p += 4; out.set(b.subarray(p, p + l), q); q += l; p += l; continue; }
    if (genre === 3) throw new Error('modèle abîmé');
    let tl, td;
    if (genre === 1) { tl = table(Array.from({ length: 288 }, (_, i) => i < 144 ? 8 : i < 256 ? 9 : i < 280 ? 7 : 8)); td = table(new Array(30).fill(5)); }
    else {
      const nl = bits(5) + 257, nd = bits(5) + 1, nc = bits(4) + 4, l = new Array(19).fill(0), o = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15]; for (let i = 0; i < nc; i++) l[o[i]] = bits(3);
      const tc = table(l), v = []; while (v.length < nl + nd) { const s = lis(tc); if (s < 16) v.push(s); else { const x = s === 16 ? v[v.length - 1] : 0; for (let k = s === 16 ? 3 + bits(2) : s === 17 ? 3 + bits(3) : 11 + bits(7); k; k--) v.push(x); } }
      tl = table(v.slice(0, nl)); td = table(v.slice(nl));
    }
    for (;;) {
      let s = lis(tl); if (s < 256) { out[q++] = s; continue; } if (s === 256) break;
      s -= 257; let l = L0[s] + bits(LX[s]); const d = lis(td), e = D0[d] + bits(d < 4 ? 0 : (d >> 1) - 1); for (; l; l--, q++) out[q] = out[q - e];
    }
  }
  return out;
}
