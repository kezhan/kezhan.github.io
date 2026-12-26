// Les secrets de la pyramide — les hiéroglyphes, dessinés ici à la main dans une case de 100 x 100 (aucune police).
// p : silhouette pleine ; t : traits ; c : creux (redessinés dans la couleur du fond). Les signes regardent à gauche :
// on lit alors de la gauche vers la droite, en allant à la rencontre de leurs visages.
export const SIGNES = {
  vautour: { p: 'M18 27c3-8 12-11 19-7 6 3 7 9 6 14 13 4 27 14 36 27l12 17-14-3c-3 1-6 1-9 0l-22-5c-12-3-20-12-22-24-1-6 1-11 4-15-3 0-6 0-9 5-2-3-2-6-1-9z', t: 'M44 70v18M33 90h16M56 74v14M46 90h16M50 44c9 4 18 12 25 22' , c: 'M29 26a2 2 0 1 0 .1 0' },
  jambe: { p: 'M42 10h17l-2 34c-1 14 0 24 2 32l1 4H22c-3 0-5-2-5-5 0-4 4-6 10-7 8-2 13-6 14-14 1-13 1-28 1-44z' },
  corbeille: { p: 'M10 40h74c0 24-16 38-37 38S10 64 10 40z', t: 'M84 42c10 0 12 12 2 14' },
  main: { p: 'M96 40c-16-5-30-8-44-8-12 0-22 4-30 9-6 3-13 6-15 10 3 5 12 3 18 1l-1 3 34 4c14 1 26 0 38-3z', t: 'M24 55c-5 4-8 8-9 12 10 2 24 0 36-8' },
  roseau: { p: 'M44 90V56C32 50 30 26 52 8c12 16 12 40-2 48v34z', c: 'M50 22l-6 12M53 30l-7 13M55 40l-6 9' },
  vipere: { p: 'M6 47c1-8 8-12 17-10 7 2 9 8 14 13 6 6 12 4 18-1 6-6 14-6 20 0 5 5 11 6 19 3-4 9-14 12-22 7-6-4-9-5-14 0-10 9-22 9-32-1-4-4-6-7-11-6-4 0-8-1-9-5z', t: 'M15 38l-3-13M22 37l4-13' },
  support: { p: 'M30 14h40l-5 24 11 48H24l11-48z', c: 'M42 50h16l5 26H37z' },
  cour: { t: 'M88 82H14V20h72v36H38', e: 9 },
  cobra: { p: 'M30 12c10-5 20 0 21 11 1 10-6 19-7 29-1 9 6 14 16 15 14 2 26 2 32 12-14 9-36 10-50 5C26 78 21 64 25 48c2-9 3-15 1-20-4 0-8-2-9-6 3-5 7-8 13-10z', c: 'M32 21a2 2 0 1 0 .1 0' },
  lion: { p: 'M8 40c0-11 8-19 19-18 8 1 13 6 16 13 12 3 24 1 34 4 10 3 15 11 15 21v18H50v-6h12c-2-5-5-7-10-8-8 0-14 3-17 8l-1 6H8v-6l14-2c2-6 1-11-3-14-7-3-11-9-11-16z', t: 'M84 44c8-2 10-9 7-15', c: 'M18 34a2 2 0 1 0 .1 0M32 30c4 6 4 14 0 20' },
  chouette: { p: 'M20 14l8 5c7-3 15-3 22 0l8-5c3 9 2 17-2 23 14 9 24 24 28 44l-10-3c-10 4-24 4-34-1-13-6-19-18-17-31 1-4 2-7 4-9-5-6-8-14-7-23z', t: 'M42 78v10M34 90h14M56 80v8M48 90h14', c: 'M31 27a4 4 0 1 0 .1 0M46 27a4 4 0 1 0 .1 0M39 34v7M52 48c9 7 15 15 19 26' },
  eau: { t: 'M5 56l9-13 9 13 9-13 9 13 9-13 9 13 9-13 9 13 9-13 9 13', e: 7 },
  lasso: { t: 'M50 90V48M50 48C28 44 26 14 50 12c24 2 22 32 0 36zM50 66c-9 0-16 5-20 14M50 66c9 0 16 5 20 14', e: 7 },
  tabouret: { p: 'M24 26h52v50H24z', c: 'M34 36h32v30H34z' },
  colline: { p: 'M10 76V62c20-2 40-16 46-38 16 2 30 14 34 36v16z' },
  bouche: { p: 'M4 50c14-17 30-23 46-23s32 6 46 23C82 67 66 73 50 73S18 67 4 50z', c: 'M16 50c22-9 46-9 68 0-22 9-46 9-68 0z' },
  etoffe: { t: 'M34 90V24c0-9 5-13 13-13s13 5 13 13v42', e: 9 },
  pain: { p: 'M20 70c0-24 13-38 30-38s30 14 30 38z' },
  poussin: { p: 'M22 30c1-10 10-15 19-12 8 2 11 10 9 18 14-1 27 5 35 18l-9 2c-2 12-12 19-25 19-16 0-26-9-26-23 0-6 2-10 5-14l-10 2c-1-4 0-7 2-10z', t: 'M46 74v14M38 90h14M58 72v16M50 90h14M50 50c7 1 13 4 17 9', c: 'M33 27a2 2 0 1 0 .1 0' },
  roseaux: { p: 'M24 90V56C12 50 11 26 32 8c12 16 12 40-2 48v34zM64 90V56C52 50 51 26 72 8c12 16 12 40-2 48v34z', c: 'M30 22l-6 12M33 30l-7 13M70 22l-6 12M73 30l-7 13' },
  verrou: { p: 'M4 44h92v12H4z', t: 'M36 32v36M64 32v36' , e: 8 },
  bassin: { p: 'M6 34h88v32H6z', c: 'M14 42h72v16H14z' },
  oeuf: { p: 'M50 28c12 0 19 14 19 26S61 74 50 74s-19-8-19-20 7-26 19-26z' },
  cote: { p: 'M8 42h70l14 16H8z' },
  // les nombres
  baton: { p: 'M44 12h12v76H44z' },
  anse: { t: 'M22 90V46a28 28 0 0 1 56 0v44', e: 11 },
  corde: { t: 'M52 54c-1-6-9-5-9 1 0 9 13 11 18 3 7-12-4-25-18-23-17 2-25 20-17 35 8 14 27 18 41 9l20-13', e: 8 },
  lotus: { p: 'M50 8c8 9 11 19 9 29 5-9 13-15 23-17 0 16-8 29-24 33v24h14c-3 7-11 11-22 11s-19-4-22-11h14V53C26 49 18 36 18 20c10 2 18 8 23 17-2-10 1-20 9-29z' },
  doigt: { p: 'M36 92V40C36 20 47 9 66 8c7 0 9 9 3 13-9 5-12 12-12 23v48z', c: 'M38 58c5 3 12 3 17 0M38 66c5 3 12 3 17 0' },
  tetard: { p: 'M40 14c17-1 29 11 28 27-1 15-13 26-28 26S13 56 13 41s11-26 27-27z', t: 'M58 58c10 8 6 18 14 24 5 4 11 2 15-3M30 64l-9 11 4 10M48 66l3 13-6 8', c: 'M30 32a4 4 0 1 0 .1 0z', e: 7 },
  // des signes-images, pour les suites et la décoration
  soleil: { t: 'M50 18a32 32 0 1 0 .1 0', p: 'M50 40a10 10 0 1 0 .1 0', e: 7 },
  ankh: { t: 'M50 90V48M24 52h52M50 48C32 36 34 10 50 10s18 26 0 38z', e: 10 },
  oeil: { t: 'M6 44c22-24 54-26 84-4M12 48c20-15 46-15 62 0-20 14-44 14-62 0M46 58l-6 30M58 58c4 12 12 20 26 22 6-1 8-8 2-10', p: 'M44 36a12 12 0 1 0 .1 0', e: 6 },
  scarabee: { p: 'M50 14c8 0 13 5 13 11 10 4 15 14 15 28S68 88 50 88 22 67 22 53s5-24 15-28c0-6 5-11 13-11z', t: 'M24 40L10 30V18M22 56H6M26 72L12 82v10M76 40l14-10V18M78 56h16M74 72l14 10v10', c: 'M30 40c12 5 28 5 40 0M50 44v42' },
  pyramide: { p: 'M50 14L92 84H8z', c: 'M50 14L62 84' },
  escalier: { p: 'M42 14h16v13h9v13h9v13h9v13h8v14H7V66h8V53h9V40h9V27h9z' },
  baseCarre: { p: 'M20 20h60v60H20z' }, baseRond: { p: 'M50 16a34 34 0 1 0 .1 0z' }
};
export const NOMS = { vautour: 'le vautour', jambe: 'la jambe', corbeille: 'la corbeille', main: 'la main', roseau: 'le roseau', vipere: 'la vipère', support: 'le support de jarre', cour: 'le plan d’une cour', cobra: 'le cobra', lion: 'le lion', chouette: 'la chouette', eau: 'l’eau', lasso: 'la corde nouée', tabouret: 'le siège carré', colline: 'la colline', bouche: 'la bouche', etoffe: 'l’étoffe pliée', pain: 'le pain', poussin: 'le poussin', roseaux: 'les deux roseaux', verrou: 'le verrou', bassin: 'le bassin', cote: 'le signe M' };
// Pour chaque lettre, le signe-son le plus proche. Les Égyptiens notaient surtout les consonnes : pour nos voyelles, on adapte.
export const LETTRE = { A: ['vautour'], B: ['jambe'], C: ['corbeille'], D: ['main'], E: ['roseau'], F: ['vipere'], G: ['support'], H: ['cour'], I: ['roseau'], J: ['cobra'], K: ['corbeille'], L: ['lion'], M: ['chouette'], N: ['eau'], O: ['lasso'], P: ['tabouret'], Q: ['colline'], R: ['bouche'], S: ['etoffe'], T: ['pain'], U: ['poussin'], V: ['vipere'], W: ['poussin'], X: ['corbeille', 'etoffe'], Y: ['roseaux'], Z: ['verrou'] };

export function svgSigne(nom, couleur = 'currentColor', fond = 'var(--fondsigne, #fff8ea)', cls = '') {
  const s = SIGNES[nom], e = s.e || 5;
  return `<svg class="signe ${cls}" viewBox="0 0 100 100" aria-hidden="true">${s.p ? `<path d="${s.p}" fill="${couleur}"/>` : ''}${s.t ? `<path d="${s.t}" fill="none" stroke="${couleur}" stroke-width="${e}" stroke-linecap="round" stroke-linejoin="round"/>` : ''}${s.c ? `<path d="${s.c}" fill="${/z/i.test(s.c) ? fond : 'none'}" stroke="${fond}" stroke-width="4" stroke-linecap="round"/>` : ''}</svg>`;
}
export function peintSigne(x, nom, u, v, t, couleur, fond) {
  const s = SIGNES[nom]; if (!s) return;
  x.save(); x.translate(u, v); x.scale(t / 100, t / 100); x.lineCap = x.lineJoin = 'round';
  if (s.p) { x.fillStyle = couleur; x.fill(new Path2D(s.p)); }
  if (s.t) { x.strokeStyle = couleur; x.lineWidth = s.e || 5; x.stroke(new Path2D(s.t)); }
  if (s.c) { x.strokeStyle = x.fillStyle = fond; x.lineWidth = 4; const c = new Path2D(s.c); if (/z/i.test(s.c)) x.fill(c); x.stroke(c); }
  x.restore();
}
// un nombre écrit à l'égyptienne : les plus grands d'abord
export function enSignes(n) { const l = []; for (const [v, s] of [[100000, 'tetard'], [10000, 'doigt'], [1000, 'lotus'], [100, 'corde'], [10, 'anse'], [1, 'baton']]) for (let k = Math.floor(n / v) % 10; k > 0; k--) l.push(s); return l; }
