/* The stories of the passers-by: somebody in the street needs a hand, and the help is a small story of three to five steps, in real places (histoires.js).
 * Nothing is closed, nothing is timed, nothing is lost: a story can be left and taken up again, and a wrong answer is simply tried again. The people remember who helped them.
 *   const F = missions(THREE, o) ; F.ville(id) once the city is there ; F.temps(dt) in the street ; F.proche() → { t, f } or null ; F.touche(pres) → { x, z, f } ; F.mini(pt) ; F.liste() for the phone ; F.fin()
 * o: { M, pos, S(), scene(), place(x, z, r0, r1, r), enfant, carte, bouton, fermer, garder, dire, Son, $, gagner, niveau, piece(n), guider(p), finGuide(), bus(p), enAuto(), perso(), enFace(f), lacet(), regarder(x, z), photo(), portes(), libre(), tel } */
import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';
import { GENS, HISTOIRES, FETES, ROSE } from './histoires.js?v=3'; import { duJour } from './surprises.js?v=1';
const { sin, cos, abs, min, max, hypot, atan2, PI, round, floor } = Math;

// small drawings for the answers of those who cannot read yet (the word is said aloud, the drawing is touched)
const P = (d, c = 'none', w = 2.4) => `<path d="${d}" fill="${c}" stroke="#1d2340" stroke-width="${w}" stroke-linejoin="round" stroke-linecap="round"/>`, O = (x, y, r, c) => `<circle cx="${x}" cy="${y}" r="${r}" fill="${c}" stroke="#1d2340" stroke-width="2.4"/>`;
const chat = (c, p) => P('M12 40c-3-14 2-22 12-22s15 8 12 22z', c) + O(24, 17, 9, c) + P('M16 11l-1-8 7 4zM32 11l1-8-7 4z', c) + P('M14 36v5M21 38v4M28 38v4M34 36v5', 'none', 5).replace(/#1d2340/, p) + O(21, 16, 1.2, '#1d2340') + O(27, 16, 1.2, '#1d2340') + P('M36 36c6 0 8-6 5-11');
const pieces = n => Array.from({ length: n }, (x, i) => O(n === 1 ? 24 : 10 + i * (28 / (n - 1)), n > 2 && i % 2 ? 30 : 20, 7.5, '#f0b429')).join('');
const IMAGES = {
  note: O(17, 34, 6, '#1d2340') + P('M23 34V10l14-3v7l-14 3', '#f6c85f'), vite: P('M8 12l12 12-12 12M24 12l12 12-12 12'), lent: P('M12 28h24M12 28c0-9 6-14 12-14s12 5 12 14', '#8fc04a') + O(40, 24, 3, '#8fc04a') + P('M16 28v6M32 28v6'),
  fleche: P('M8 28l16-18 16 18h-9v12H17V28z', '#ff7a3c'), pigeon: P('M8 30c2-12 12-16 20-12l8-6-2 10c2 8-4 16-14 16z', '#9aa7b8') + O(33, 15, 1.2, '#1d2340') + P('M18 38v5M25 38v5'),
  p1: pieces(1), p2: pieces(2), p3: pieces(3), p4: pieces(4), neuf: P('M24 5l5 13 14 1-11 9 4 14-12-8-12 8 4-14-11-9 14-1z', '#ffd23f'), casse: P('M8 40V14l10-6 8 8 6-6 8 6v24z', '#c9b8a0') + P('M24 16l-4 8 6 4-5 10'),
  chatnoir: chat('#2c2830', '#fffaf0'), chatroux: chat('#e08a3c', '#e08a3c'), eglise: P('M8 42V16h8V8h4v8h8V8h4v8h8v26z', '#e6d8b8') + O(24, 24, 5, '#7fb4e6') + P('M20 42v-9a4 4 0 0 1 8 0v9', '#8a5a3a'),
  bateau: P('M4 30h40l-6 10H10z', '#e2543b') + P('M24 30V8l14 18H24', '#fffdf6'), ouvert: P('M10 42V8h20v34z', '#fff3c0') + P('M30 8l10 5v24l-10 5z', '#c98f45'), pomme: P('M24 14c-10-6-18 2-16 14s10 16 16 12c6 4 14 0 16-12s-6-20-16-14z', '#e2543b') + P('M24 14c0-4 2-7 5-9'),
  chaussure: P('M6 36V22h10l6 8 18 3c3 1 3 5 0 5H8z', '#3f78cf') + P('M6 38h36'), corde: P('M8 12c10 0 8 12 16 12s6-12 16-12M8 36c10 0 8-12 16-12s6 12 16 12', 'none', 4) + O(24, 24, 5, '#c98f45'),
  zebre: P('M6 40l6-30h24l6 30z', '#5a6070') + P('M14 34h20M16 26h16M18 18h12', 'none', 5).replace(/#1d2340/, '#fff'), auto: P('M5 34v-9l5-2 5-10h18l8 10 4 2v9z', '#e2543b') + O(15, 35, 5, '#1d2340') + O(34, 35, 5, '#1d2340'),
  coeur: P('M24 41C8 30 5 21 9 14s13-6 15 2c2-8 11-9 15-2s1 16-15 27z', '#e2543b'), palais: P('M5 42V20h38v22z', '#e8d5a8') + P('M3 20L24 7l21 13z', '#c98f45') + P('M12 42V28h5v14M22 42V28h5v14M32 42V28h5v14', '#fffdf6'),
  roue: O(24, 24, 17, '#2b2f3c') + O(24, 24, 11, '#fffdf6') + P('M24 13v22M13 24h22'), selle: P('M8 18c8-4 24-4 32 2-4 6-12 6-16 6s-12 0-16-8z', '#5a4636') + P('M24 26v14'),
  rustine: O(24, 24, 15, '#e2543b') + O(24, 24, 6, '#fffdf6'), pompe: P('M20 14h8v24h-8z', '#3f78cf') + P('M14 10h20M24 10v4M16 40h16')
};
const points = n => Array.from({ length: n }, (_, i) => { const c = n <= 3 ? n : n <= 6 ? 3 : 4, l = Math.ceil(n / c), x = 24 + (i % c - (Math.min(c, n - Math.floor(i / c) * c) - 1) / 2) * (c > 3 ? 10 : 13), y = 24 + (Math.floor(i / c) - (l - 1) / 2) * (c > 3 ? 10 : 13); return O(x, y, c > 3 ? 3.6 : 4.6, '#e2543b'); }).join('');
const image = k => { const s = document.createElement('span'), n = /^n(\d)$/.exec(k); s.className = 'im'; s.innerHTML = `<svg viewBox="0 0 48 48" aria-hidden="true">${n ? points(+n[1]) : IMAGES[k] || ''}</svg>`; return s; };

export function missions(THREE, o) {
  const { M, $, pos } = o, C0 = new THREE.Color(), mat = new THREE.MeshLambertMaterial({ vertexColors: true });
  // ---------- things of the stories: a few shapes, one colour each, one mesh
  const G = (g, c, x = 0, y = 0, z = 0) => { g = g.index ? g.toNonIndexed() : g; g.deleteAttribute('uv'); g.translate(x, y, z); C0.set(c); const n = g.attributes.position.count, k = new Float32Array(n * 3); for (let i = 0; i < n; i++) k.set([C0.r, C0.g, C0.b], i * 3); g.setAttribute('color', new THREE.BufferAttribute(k, 3)); return g; };
  const B = (w, h, d, c, x, y, z) => G(new THREE.BoxGeometry(w, h, d), c, x, y, z), Sp = (r, c, x, y, z, e = [1, 1, 1]) => G(new THREE.SphereGeometry(r, 14, 10).scale(...e), c, x, y, z), Cy = (r, h, c, x, y, z, rx = 0, rz = 0) => G(new THREE.CylinderGeometry(r, r, h, 12).rotateX(rx).rotateZ(rz), c, x, y, z);
  const caisse = (x, y, z, f = '#e2543b') => [B(.46, .05, .32, '#b8894e', x, y + .025, z), B(.46, .2, .03, '#c99a5c', x, y + .12, z - .15), B(.46, .2, .03, '#c99a5c', x, y + .12, z + .15), B(.03, .2, .32, '#c99a5c', x - .22, y + .12, z), B(.03, .2, .32, '#c99a5c', x + .22, y + .12, z), ...[-.13, 0, .13].flatMap(a => [-.07, .07].map(b => Sp(.07, f, x + a, y + .2, z + b)))];
  const FORMES = {
    colis: () => [B(.34, .24, .26, '#c99a5c', 0, .12, 0), B(.35, .05, .27, '#e2543b', 0, .12, 0), B(.05, .25, .27, '#e2543b', 0, .12, 0)],
    caisse: () => caisse(0, 0, 0), caisses: () => [...caisse(0, 0, 0), ...caisse(.04, .25, 0, '#8fc04a'), ...caisse(-.03, .5, .02, '#f0b429')],
    pompe: () => [Cy(.035, .5, '#3f78cf', 0, .27, 0), Cy(.012, .22, '#c6ced5', 0, .6, 0), Cy(.018, .24, '#1d2340', 0, .72, 0, 0, PI / 2), B(.2, .03, .08, '#1d2340', 0, .015, 0), Cy(.05, .02, '#e2543b', .16, .2, 0, PI / 2)],
    chat: (c, p) => [Sp(.13, c, 0, .2, 0, [.8, .8, 1.5]), Sp(.1, c, 0, .32, .2), G(new THREE.ConeGeometry(.035, .08, 8), c, -.055, .43, .2), G(new THREE.ConeGeometry(.035, .08, 8), c, .055, .43, .2), ...[[-.06, .13], [.06, .13], [-.06, -.13], [.06, -.13]].flatMap(([x, z]) => [Cy(.028, .1, c, x, .1, z), Sp(.034, p, x, .035, z)]), Cy(.022, .26, c, 0, .32, -.24, -.7), Sp(.016, '#ffd23f', -.04, .34, .285), Sp(.016, '#ffd23f', .04, .34, .285), Sp(.014, '#e98bab', 0, .305, .295)],
    etal: () => [B(2.2, .08, .9, '#c99a5c', 0, .86, 0), ...[[-1, -.38], [1, -.38], [-1, .38], [1, .38]].map(([x, z]) => B(.07, 2.3, .07, '#8a6a3c', x, 1.15, z)), ...[-3, -2, -1, 0, 1, 2, 3].map(i => B(.33, .05, 1.25, i % 2 ? '#fffdf6' : '#e2543b', i * .33, 2.32, 0)), ...caisse(-.7, .9, 0, '#8fc04a'), ...caisse(.75, .9, 0, '#f0b429')],
    velo: () => [...[-.5, .5].map(z => G(new THREE.TorusGeometry(.31, .03, 8, 24).rotateY(PI / 2), '#1d222e', 0, .34, z)), Cy(.02, .62, '#e2543b', 0, .56, 0, PI / 2), Cy(.02, .5, '#e2543b', 0, .5, -.25, .9), Cy(.02, .55, '#e2543b', 0, .55, .3, -.5), B(.16, .05, .24, '#1d2340', 0, .82, -.3), Cy(.015, .44, '#c6ced5', 0, .88, .42, 0, PI / 2)],
    gouter: () => [B(1.6, .06, .9, '#fffdf6', 0, .74, 0), B(1.5, .68, .8, '#c9497a', 0, .37, 0), Cy(.24, .16, '#8a5a3a', 0, .85, 0), Cy(.25, .04, '#fff3da', 0, .95, 0), ...[-.5, .5].flatMap(x => [Cy(.05, .14, '#f0b429', x, .84, .2), Cy(.05, .14, '#3f78cf', x, .84, -.2)]), Sp(.04, '#e2543b', 0, 1, 0)],
    boite: () => [B(1.8, .7, .5, '#1f6b46', 0, 1.15, 0), B(1.8, .05, .56, '#17543a', 0, 1.53, .1), B(1.6, .5, .4, '#d9c79a', 0, 1.18, .08), ...[-.6, -.3, 0, .3, .6].map((x, i) => B(.2, .34, .06, ['#e2543b', '#3f78cf', '#f0b429', '#7a5cc4', '#fffdf6'][i], x, 1.16, .3)), B(1.9, .8, .4, '#b9b2a4', 0, .4, 0)],
    ballon: (c = '#e2543b') => [Sp(.2, c, 0, .62, 0, [1, 1.15, 1]), G(new THREE.ConeGeometry(.04, .06, 8), c, 0, .38, 0), Cy(.006, .36, '#f4f2ea', 0, .18, 0)],
    bonnet: (c = '#e2543b') => [G(new THREE.SphereGeometry(.17, 14, 8, 0, 2 * PI, 0, PI / 2), c, 0, .03, 0), Cy(.18, .06, '#fffdf6', 0, .03, 0), Sp(.055, '#fffdf6', 0, .22, 0)],
    cerfvolant: (c = '#e2543b') => [G(new THREE.OctahedronGeometry(.3).scale(.8, 1.15, .06), c, 0, .42, 0), ...[0, 1, 2].map(i => B(.09, .04, .02, i % 2 ? '#f0b429' : '#fffdf6', .06 * (i % 2 ? 1 : -1), .04 + i * .03, .1 + i * .14))],
    ballons: (r = 2, b = 2, j = 1) => [...Array(r).fill('#e2543b'), ...Array(b).fill('#3f78cf'), ...Array(j).fill('#f0b429')].flatMap((c, i, l) => { const a = i * 2.4, d = .16 + .07 * (i % 3), x = sin(a) * d * (1 + i * .18), z = cos(a) * d * .5, y = 1.75 + (i % 3) * .24 + i * .05; return [Sp(.17, c, x, y, z, [1, 1.15, 1]), G(new THREE.CylinderGeometry(.005, .005, y - 1, 4).rotateZ(-Math.atan2(x, y - 1)), '#f4f2ea', x / 2, (y + 1) / 2, z / 2)]; }).concat([Cy(.03, 1, '#8a6a3c', 0, .5, 0), Cy(.16, .05, '#2b2f3c', 0, .025, 0)]),
    valise: () => [B(.46, .6, .22, '#c9497a', 0, .38, 0), B(.48, .05, .24, '#8a2f55', 0, .38, 0), Cy(.012, .3, '#c6ced5', -.1, .82, 0), Cy(.012, .3, '#c6ced5', .1, .82, 0), Cy(.014, .22, '#1d2340', 0, .97, 0, 0, PI / 2), ...[-.16, .16].map(x => Cy(.045, .05, '#1d2340', x, .045, .06, 0, PI / 2))],
    banc: () => [B(1.5, .06, .42, '#8a6a3c', 0, .45, 0), B(1.5, .4, .05, '#8a6a3c', 0, .75, -.2), ...[-.65, .65].map(x => B(.06, .45, .4, '#2b2f3c', x, .22, 0))]
  };
  const forme = (k, ...a) => { const m = new THREE.Mesh(mergeGeometries(FORMES[k](...a)), mat); m.userData.garde = false; return m; };
  // the sign above somebody who has a story to give (gold) or who remembers (a heart)
  const signes = {}, signe = k => { if (signes[k]) return signes[k]; const c = document.createElement('canvas'); c.width = c.height = 96; const g = c.getContext('2d'); g.fillStyle = k === 1 ? '#fff' : k ? '#7a5cc4' : '#f6c85f'; g.strokeStyle = '#1d2340'; g.lineWidth = 6; g.beginPath(); g.roundRect(8, 6, 80, 64, 22); g.fill(); g.stroke(); g.beginPath(); g.moveTo(34, 68); g.lineTo(48, 90); g.lineTo(60, 68); g.closePath(); g.fill(); g.stroke(); g.fillStyle = k === 1 ? '#e2543b' : k ? '#ffd84d' : '#1d2340'; g.font = '800 50px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(k === 1 ? '♥' : k ? '★' : '…', 48, k ? 41 : 30); const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; return (signes[k] = new THREE.SpriteMaterial({ map: t, depthWrite: false, transparent: true })); };

  let id = '', gens = {}, choses = [], suit = null, portee = null, actif = null, fete = null, sur = false, salue = {};
  let attend = 0;      // seconds of play before everybody meets for the snack
  let decale = 0, surprise = null; const J = () => o.jour() + decale, carnet = () => M.trouvailles || (M.trouvailles = []);      // the day of the surprise ; the robots may jump to the next one
  const S = () => o.S(), H = () => M.histoires || (M.histoires = {}), fait = k => HISTOIRES[k].jour ? (carnet().some(c => c.j === J() && c.v === id) ? 1 : 0) : H()[k] || 0, faites = v => Object.keys(HISTOIRES).filter(k => HISTOIRES[k].v === v && !HISTOIRES[k].jour && H()[k]).length;
  const pose = q => o.place(q[0], q[1], 0, 5, .8) || o.place(q[0], q[1], 3, 22, .8) || [q[0], q[1]], loin = q => hypot(q.x - pos.x, q.z - pos.z);
  function mettre(k, q, h) { let g = gens[k]; if (!g) g = gens[k] = { k, p: null, a: 0 }; const [x, z] = q; Object.assign(g, { x, z, y: S().haut(x, z), h: h || g.h }); if (g.p) g.p.objet.position.set(g.x, g.y, g.z); return g; }
  function chose(k, x, z, plus, ...a) { const m = forme(k, ...a); m.position.set(x, S().haut(x, z), z); o.scene().add(m); const c = Object.assign({ k, x, z, y: m.position.y, m }, plus); choses.push(c); return c; }
  const oter = f => { choses = choses.filter(c => { if (!f(c)) return true; c.m.removeFromParent(); c.m.geometry.dispose(); return false; }); };
  function porter(k) { if (portee) { portee.removeFromParent(); portee.geometry.dispose(); portee = null; } if (k) { portee = forme(k); portee.userData.k = k; } }

  // ---------- the line at the top: where the story goes now
  const barre = document.createElement('button'); barre.type = 'button'; barre.id = 'fil'; barre.hidden = true; barre.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 3l3 6-3 12-3-12z" fill="#e2543b" stroke="#1d2340" stroke-width="1.6" stroke-linejoin="round"/></svg><b></b><span></span><i></i>'; barre.setAttribute('aria-label', 'Mon histoire'); document.body.appendChild(barre);
  const [fleche, bNom, bLoin, bSens] = barre.children; barre.onclick = () => { if (actif && o.libre()) point(); };
  function montrer() { const c = actif && actif.cible; if (actif && actif.geste && actif.E.t === 'arpenter' && o.libre()) { const n = String(round(hypot(pos.x - actif.geste.de[0], pos.z - actif.geste.de[1]))); barre.hidden = false; const t = o.tr ? o.tr(actif.E.nom) : actif.E.nom; if (bNom.textContent !== t) bNom.textContent = t; if (bLoin.textContent !== n) bLoin.textContent = n; bSens.textContent = ''; fleche.style.transform = ''; return; }
    barre.hidden = !c || !o.libre(); if (!c || barre.hidden) return; const d = loin(c), a = atan2(c.x - pos.x, -(c.z - pos.z)), s = ROSE[(round(a / (PI / 4)) + 8) % 8]; if (bNom.textContent !== c.nom) bNom.textContent = c.nom; const t = d < 12 ? '' : round(d / 5) * 5 + ' m'; if (bLoin.textContent !== t) bLoin.textContent = t; const u = d < 12 || o.niveau() < 1 ? '' : s; if (bSens.textContent !== u) bSens.textContent = u; fleche.style.transform = `rotate(${a - o.lacet()}rad)`; }
  function point() { const h = actif.h, c = actif.cible; o.carte({ nom: h.titre, texte: c ? 'Ton histoire continue par là. Prends ton temps : rien ne presse.' : 'Ton histoire continue.', suite: [['Montre-moi le chemin', () => { o.fermer(); if (c) o.guider(c); }], ...(c && loin(c) > 150 ? [['Y aller en bus', () => { o.fermer(); o.bus({ x: c.x, z: c.z, nx: 0, nz: 0, g: 1 }); }, true]] : []), ['Arrêter cette histoire', () => { o.fermer(); arreter(); o.dire('L’histoire t’attend. Tu la reprendras quand tu voudras.', 5000); }, true], ['Continuer', o.fermer, true]] }); note($('texte'), 'Étape {n} sur {m}'.replace('{n}', actif.e + 1).replace('{m}', h.etapes.length)); }
  const note = (ou, t, cl = 'note') => { const p = document.createElement('p'); p.className = cl; p.textContent = t; ou.after(p); return p; };

  // ---------- the cards: a question, things to put in order, counting aloud
  const parle = E => gens[E.qui || actif.h.qui], qui = E => GENS[E.qui || actif.h.qui].nom;
  function carteDe(E, texte, suite) { const g = parle(E); if (g) { o.enFace(() => g); if (g.p) g.p.geste(); } o.carte({ nom: qui(E), texte, suite }); if (E.ecrit) { const p = note($('texte'), E.ecrit, 'note ardoise'); p.lang = 'lb'; p.setAttribute('translate', 'no'); } }
  function juste(E, fin) { o.Son.bruit('juste'); $('suite').textContent = ''; const air = document.querySelector('#carte .air'); if (air) air.remove(); $('choix').hidden = false; const g = parle(E); if (g && g.p) g.p.fete(); $('choix').textContent = ''; $('texte').textContent = E.r; if (M.age < 9) o.Son.dire(E.r); o.bouton($('suite'), 'Continuer', fin || suivant); const b = $('suite').lastChild; if (b.focus) b.focus({ preventScroll: true }); }
  function question(E) {
    carteDe(E, E.q); if (E.dit) setTimeout(() => o.Son.dire(E.dit[0], E.dit[1]), 50); if (E.air) ecouter(E);
    E.c.map((t, i) => [t, i]).sort((a, b) => ((a[1] * 7 + actif.e * 3 + H()[actif.id] | 0) % 5) - ((b[1] * 7 + actif.e * 3 + H()[actif.id] | 0) % 5)).forEach(([t, i]) => { const b = o.bouton($('choix'), t, () => { if (i !== E.ok) { b.disabled = true; b.classList.add('faux'); o.Son.bruit('non'); return; } juste(E); }); if (E.im) b.prepend(image(E.im[i])); }); if (E.im) $('choix').classList.add('images');
  }
  // a tune: it is heard and seen (a dot for each note, higher or lower), so that it can be answered with the sound off ; the answers come once it has been played
  let audio = null; const HZ = [261.6, 293.7, 329.6, 392, 440, 523.3, 587.3, 659.3, 784];
  function ecouter(E) {
    const ch = $('choix'), pas = .46 / E.tempo, d = document.createElement('div'); d.className = 'air'; E.air.forEach(n => { const i = document.createElement('i'); i.style.setProperty('--h', 4 + n * 8.5 + '%'); d.append(i); }); $('texte').after(d); ch.hidden = true; let fois = 0;
    const jouer = () => { b.disabled = true; try { if (!o.Son.muet) { audio = audio || new (window.AudioContext || window.webkitAudioContext)(); if (audio.state === 'suspended') audio.resume(); E.air.forEach((n, i) => { const t = audio.currentTime + .08 + i * pas, os = audio.createOscillator(), g = audio.createGain(); os.type = 'triangle'; os.frequency.value = HZ[Math.max(0, Math.min(8, n))]; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(.22, t + .03); g.gain.exponentialRampToValueAtTime(.001, t + pas * .95); os.connect(g); g.connect(audio.destination); os.start(t); os.stop(t + pas); }); } } catch (e) { /* no sound: the dots still show the tune */ }
      [...d.children].forEach((i, k) => { i.classList.remove('joue'); setTimeout(() => { if (i.isConnected) i.classList.add('joue'); }, 80 + k * pas * 1000); }); setTimeout(() => { if (!b.isConnected) return; b.disabled = false; ch.hidden = false; fois++; }, 200 + E.air.length * pas * 1000); };
    const b = o.bouton($('suite'), 'Écouter l’air', jouer); b.prepend(image('note')); setTimeout(() => { if (b.isConnected && !fois) jouer(); }, M.age < 9 ? 4200 : 700);
  }
  function ordre(E) {
    carteDe(E, E.q); let n = 0; const l = E.c.map((t, i) => [t, i]); [l[0], l[l.length - 1]] = [l[l.length - 1], l[0]]; if (l.length > 3) [l[1], l[2]] = [l[2], l[1]];
    l.forEach(([t, i]) => { const b = o.bouton($('choix'), t, () => { if (i !== n) { o.Son.bruit('non'); b.classList.add('faux'); setTimeout(() => b.classList.remove('faux'), 500); return; } n++; b.disabled = true; b.classList.add('juste'); const k = document.createElement('em'); k.textContent = n; b.append(k); o.Son.bruit('pas'); if (n === E.c.length) setTimeout(() => juste(E), 400); }); if (E.im) b.prepend(image(E.im[i])); }); if (E.im) $('choix').classList.add('images'); $('choix').classList.add('ordre');
  }
  function compter(E) {
    carteDe(E, E.q); let n = 0; const b = o.bouton($('choix'), E.mot, () => { n++; k.textContent = n; o.Son.bruit('saut'); if (M.age < 9) o.Son.dire(String(n)); if (n >= E.n) { b.disabled = true; setTimeout(() => juste(E), 500); } }), k = document.createElement('em'); k.textContent = '0'; b.prepend(image('pompe')); b.append(k); $('choix').classList.add('images', 'ordre');
  }

  // ---------- a question answered by doing (GR74): « tourner », turn oneself towards a direction (vers: N, E, S or O, or 'ombre': the way one's own shadow points, at noon if midi is set: the sun is then due south, soleil.js, so the shadow shows the north ; it is the shadow itself that judges) ; « arpenter », walk m metres (± tol) from the one who asks, the way of sens, counted as steps in the line at the top.
  // One button says « here » ; a wrong « here » costs nothing and is told why (non: what one is facing ; court, long, envers: where one stands).
  const CAPS = { N: 0, E: PI / 2, S: PI, O: -PI / 2 }, ecart = (a, b) => atan2(sin(a - b), cos(a - b));
  function geste(E) { const g = parle(E), de = [g.x, g.z]; carteDe(E, E.q, [[E.va, () => { o.fermer(); if (!actif) return; actif.geste = { de, faux: 0 }; if (E.midi && o.heure) o.heure(12); if (E.porte) porter(E.porte); }]]); }
  const rc = new THREE.Raycaster(), P0 = new THREE.Vector3();      // in the sun or in the shade: one ray from the child towards the light, against everything that casts a shadow (as in faire.js, « ombre »)
  function auSoleil(x, z) { const d = o.soleil(), p = o.perso(), L = []; o.scene().traverse(m => { if (!m.isMesh || !m.castShadow || m.isSkinnedMesh) return; for (let q = m; q; q = q.parent) if ((p && q === p.objet) || !q.visible) return; L.push(m); }); P0.set(x, o.S().haut(x, z) + 1.2, z); rc.set(P0, d); rc.far = 400; return rc.intersectObjects(L, false).length === 0; }
  // The child's own shadow, while the shadow gesture runs: people here have a round patch under their feet, not a cast shadow, so this one is drawn on the ground, by geometry: away from the light, as long as the child's height / tan(height of the light). Only in the sun: in a house's shade there is none.
  let trait = null, tTrait = 0, soleilIci = false;
  function monOmbre(dt) { const oui = !!(actif && actif.geste && actif.E.vers === 'ombre'); if (!oui) { if (trait) trait.visible = false; return; }
    if (!trait) { trait = new THREE.Mesh(new THREE.CircleGeometry(1, 28).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#10131c', transparent: true, opacity: .42, depthWrite: false })); trait.renderOrder = 3; } if (trait.parent !== o.scene()) o.scene().add(trait);
    if ((tTrait -= dt) <= 0) { tTrait = .25; soleilIci = auSoleil(pos.x, pos.z); } const l = o.soleil(), p = o.perso(), n = hypot(l.x, l.z) || 1, L = min(9, ((p && p.haut) || 1.3) * n / max(.05, l.y)); trait.visible = soleilIci;
    trait.scale.set(.3, 1, L / 2); trait.position.set(pos.x - l.x / n * L / 2, o.S().haut(pos.x, pos.z, pos.y) + .07, pos.z - l.z / n * L / 2); trait.rotation.y = atan2(-l.x, -l.z); }
  function ici() { const E = actif.E, G = actif.geste; let bon, mot;
    if (E.t === 'tourner') { const a = o.lacet(), k = Object.keys(CAPS).reduce((m, c) => abs(ecart(a, CAPS[c])) < abs(ecart(a, CAPS[m])) ? c : m, 'N'); if (E.vers === 'ombre') { const l = o.soleil(), e = ecart(a, atan2(-l.x, l.z)), s = auSoleil(pos.x, pos.z); bon = s && abs(e) < .5; mot = E.non[!s ? 'A' : abs(e) > 2.2 ? 'S' : e > 0 ? 'E' : 'O']; }      /* in the shade of a house one has no shadow of one's own: « A », go into the sun first */ else { bon = abs(ecart(a, CAPS[E.vers])) < .5; mot = E.non[k]; } }
    else { const dx = pos.x - G.de[0], dz = pos.z - G.de[1], d = hypot(dx, dz), sens = dx * E.sens[0] + dz * E.sens[1] > d * .8; bon = sens && abs(d - E.m) <= E.tol; mot = E.compte + ' ' + round(d) + '. ' + (!sens && d > 30 ? E.envers : d < E.m ? E.court : E.long); }
    if (!bon) { G.faux++; o.Son.bruit('non'); return o.dire(mot, 9000); }
    actif.geste = null; o.Son.bruit('juste'); const g = parle(E); if (g && g.p && loin(g) < 12) g.p.fete(); o.carte({ nom: GENS[E.par || E.qui || actif.h.qui].nom, texte: E.r, suite: [['Continuer', suivant]] }); }

  // ---------- one step after the other
  const lieuDe = E => { const g = gens[actif.h.qui]; if (E.retour) return [g.x, g.z]; return pose(E.relatif ? [g.x + E.ou[0], g.z + E.ou[1]] : E.ou); };
  function etape() {
    const h = actif.h, e = h.etapes[actif.e]; if (!e) return finir(); const E = actif.E = Object.assign({}, e, e['n' + min(2, o.niveau())]); M.fil = { id: actif.id, e: actif.e, j: J() }; o.garder(); actif.cible = null; actif.vu = false;
    actif.geste = null; if (E.t === 'q' || E.t === 'ordre' || E.t === 'compter' || E.t === 'tourner' || E.t === 'arpenter') {      // somebody speaks: if they are not there, one goes to them first
      const g = parle(E); if (!g || loin(g) > 7 || !o.libre()) { if (!g) { const a = h.etapes.slice(0, actif.e).reverse().find(x => x.qui === E.qui && x.ou); mettre(E.qui, pose(a ? a.ou : h.ou)); } const q = parle(E); actif.cible = { x: q.x, z: q.z, nom: qui(E), voir: true }; return; }
      return E.t === 'q' ? question(E) : E.t === 'ordre' ? ordre(E) : E.t === 'compter' ? compter(E) : geste(E);
    }
    const [x, z] = lieuDe(E); actif.cible = { x, z, nom: E.nom };
    if (E.porte) porter(E.porte); if (E.qui && !E.retour) mettre(E.qui, [x, z]); if (E.chose && !choses.some(c => c.k === E.chose)) chose(E.chose, x + .9, z + .4, { etape: 1 });
    if (E.avec === 'chat') { const c = choses.find(q => q.ok) || chose('chat', pos.x + 1, pos.z + 1, { ok: 1 }, '#26222a', '#fffaf0'); suit = { c }; } else if (E.avec) suit = { g: gens[E.avec] };
    if (E.t === 'trouver') E.choses.forEach(c => chose(c.k, x + c.d[0], z + c.d[1], { ok: c.ok, oui: c.oui, non: c.non, etape: 1, a: c.d[0] }, ...c.c));
    if (E.t === 'photo') actif.vers = E.vers;
    if (o.niveau() < 1 || M.age < 7) o.guider(actif.cible);
  }
  function suivant() { o.fermer(); const E = actif.E; if (E && E.porte && E.t === 'aller') porter(null); if (E && E.avec) suit = null; if (E && E.t === 'aller' && E.chose) oter(c => c.k === E.chose); actif.e++; etape(); }
  function arrive() {
    const E = actif.E, c = actif.cible; o.finGuide(); actif.cible = null;
    if (c.voir) return etape(); if (E.t !== 'aller') return;
    if (E.porte) o.Son.bruit('juste'); const t = E.arrive; if (t) { carteDe(E.qui ? E : {}, t, [['Continuer', suivant]]); if (E.seul) porter('caisse'); } else suivant();
  }
  function regarder(c) { if (c.ok) { o.Son.bruit('juste'); oter(q => q.etape && !q.ok); carteDe({}, c.oui, [['Continuer', suivant]]); $('qui').textContent = actif.E.trouve || 'Réglisse'; c.etape = 0; } else { c.saut = .5; o.dire(c.non, 5500); } }
  function photo() {
    const E = actif.E, v = actif.vers, a = atan2(v[0] - pos.x, -(v[1] - pos.z)), e = atan2(sin(a - o.lacet()), cos(a - o.lacet())); if (abs(e) > .55) { o.regarder(v[0], v[1], E.leve); if (o.niveau() > 0) return o.dire('La voilà ! Quand elle est bien dans l’image, appuie encore.', 5000); }
    const prendre = () => { const u = o.photo(); o.Son.bruit('portiere'); document.body.classList.add('eclair'); setTimeout(() => document.body.classList.remove('eclair'), 350); if (u) o.tel.photo(u, E.titre || 'Notre-Dame de Paris'); actif.cible = null; o.carte({ nom: 'Clic !', texte: 'La photo est dans ton téléphone. Rapporte-la vite !', image: u || undefined, suite: [['Continuer', suivant]] }); }; if (abs(e) > .55) setTimeout(prendre, 700); else prendre();
  }
  function finir() {
    const h = actif.h, k = actif.id, g = gens[h.qui], n = h.jour ? fait(k) + 1 : (H()[k] = (H()[k] || 0) + 1), bien = actif.bien > 0 && !actif.hors; if (h.jour && n === 1) { carnet().unshift({ j: J(), v: id, k: h.jour, t: h.titre, l: h.lieu }); carnet().length = min(carnet().length, 60); } o.fermer(); porter(null); suit = null; oter(c => c.etape !== undefined); delete M.fil; o.gagner(h.jour ? 'surprise-' + h.jour : 'histoire-' + k, o.niveau()); if (n === 1) o.piece(h.jour ? 2 : bien ? 4 : 3); o.garder(); actif = null; o.Son.bruit('fete'); if (g && g.p) g.p.fete(); signer();
    o.carte({ nom: GENS[h.fin || h.qui].nom, texte: h.merci + (bien ? ' Et tu as traversé sur les passages piétons : bravo !' : ''), suite: [['Continuer', o.fermer]] }); if (h.note) note($('texte'), h.note, 'note vrai');
    if (h.jour) return; if (n === 1 && h.message) o.tel.message(GENS[h.qui].nom, h.message, h.suite ? { h: h.suite } : { onglet: 'photos' }, 25);
    if (faites(h.v) === 3 && !(M.fetes || {})[h.v]) { o.tel.message(GENS[FETES[h.v].qui[0]].nom, FETES[h.v].message, { fete: h.v }, 50); attend = 50; }
  }
  function arreter() { if (!actif) return; porter(null); suit = null; oter(c => c.etape !== undefined); o.finGuide(); actif = null; delete M.fil; o.garder(); barre.hidden = true; signer(); }
  function lancer(k, e = 0) { arreter(); const h = HISTOIRES[k]; actif = { id: k, h, e, bien: 0, hors: 0 }; (M.connus || (M.connus = {}))[k] = 1; etape(); signer(); }
  const signer = () => { for (const k in gens) voir(gens[k]); };

  // ---------- talking to somebody of a story
  function parler(g) {
    const h = HISTOIRES[g.h], N = GENS[g.k].nom; o.enFace(() => g); if (g.p) g.p.geste();
    if (fete && fete.qui.includes(g.k)) return gouter();
    if (!h) return actif && actif.cible && actif.cible.voir ? arrive() : o.carte({ nom: N, texte: 'Bonjour ! Belle journée pour se promener.', suite: [['Continuer', o.fermer]] });
    (M.connus || (M.connus = {}))[g.h] = 1;
    if (actif && actif.id === g.h) { if (actif.cible && actif.cible.voir && parle(actif.E) === g) return arrive(); return point(); }
    const debut = () => { o.fermer(); lancer(g.h); };
    if (actif) return o.carte({ nom: N, texte: 'Je vois que tu aides déjà quelqu’un. Je ne bouge pas d’ici, reviens quand tu veux !', suite: [['Continuer mon histoire', o.fermer], ['Aider ici plutôt', debut, true]] });
    if (fait(g.h)) return o.carte({ nom: N, texte: h.revu, suite: [['À bientôt !', o.fermer], [h.jour ? 'Encore une fois' : 'Rejouer l’histoire', debut, true]] });
    o.carte({ nom: N, texte: h.appel, suite: [[h.oui || 'Je t’aide', debut], ['Plus tard', o.fermer, true]] });
  }
  // everybody together, when the three stories of the city are done
  function reunir() { const F = FETES[id]; if (!F || fete || faites(id) < 3 || (M.fetes || {})[id] || actif) return; const [x, z] = pose(F.ou); fete = { x, z, qui: F.qui, F }; chose('gouter', x, z, { fete: 1 }); F.qui.forEach((k, i) => { const a = i * 2.1 + .5; const g = mettre(k, [x + sin(a) * 1.7, z + cos(a) * 1.7]); g.assise = false; if (g.p) g.p.assis(false); }); oter(c => c.decor); }
  function gouter() { const F = fete.F, u = o.photo(); (M.fetes || (M.fetes = {}))[id] = 1; o.gagner('fete-' + id, o.niveau()); o.piece(5); o.garder(); o.Son.bruit('fete'); F.qui.forEach(k => gens[k].p && gens[k].p.fete()); if (u) o.tel.photo(u, 'Le goûter, ' + F.lieu); o.carte({ nom: 'Le goûter', texte: F.dit, image: u || undefined, suite: [['Continuer', o.fermer]] }); }

  function voir(g) { if (!g.p) return; const k = g.h && fait(g.h) ? 1 : g.h && HISTOIRES[g.h].jour ? 2 : 0, la = !!g.h && !(actif && actif.id === g.h); if (!g.s) { g.s = new THREE.Sprite(signe(k)); g.s.scale.set(.62, .62, 1); g.s.position.y = g.p.haut + .55; g.p.objet.add(g.s); } g.s.material = signe(k); g.s.visible = la; }
  function vivre(g, dt) {
    const d = loin(g); if (d < 110 && !g.p) { const q = GENS[g.k]; g.p = o.enfant(q.t, q.taille); g.p.objet.position.set(g.x, g.y, g.z); g.p.objet.userData.garde = false; o.scene().add(g.p.objet); if (g.assise) g.p.assis(true); voir(g); } if (!g.p) return;
    const ob = g.p.objet, mene = suit && suit.g === g; if (mene) suivre(g, dt, 1.5, g.p); ob.visible = d < 100 || !!mene; if (!ob.visible) return; if (!mene) { g.p.va(0); if (d < 9) g.a = g.a + atan2(sin(atan2(pos.x - g.x, pos.z - g.z) - g.a), cos(atan2(pos.x - g.x, pos.z - g.z) - g.a)) * min(1, dt * 5); }
    ob.position.set(g.x, g.y + (g.assise ? .12 : 0), g.z); ob.rotation.y = g.a; g.p.temps(dt); if (g.s) g.s.position.y = g.p.haut + .55 + .05 * sin(performance.now() / 400);
    // somebody one has helped says hello when one walks by
    if (g.h && H()[g.h] && d < 6.5 && !salue[g.k] && !actif && o.libre() && !o.enAuto()) { salue[g.k] = 1; g.p.geste(); o.dire(GENS[g.k].nom + ' te fait signe !', 3500); }
  }
  function suivre(q, dt, r, p) {      // walks behind the hero ; never lost: comes back beside them
    const d = hypot(pos.x - q.x, pos.z - q.z); if (o.enAuto()) { q.x = pos.x; q.z = pos.z; q.y = pos.y - 50; if (p) p.va(0); return; } if (d > 22 || q.y < pos.y - 20) { const l = o.place(pos.x, pos.z, 1.5, 3.5, .5) || [pos.x + 1.2, pos.z]; q.x = l[0]; q.z = l[1]; q.y = S().haut(q.x, q.z, pos.y); }
    if (d > r) { const v = min(7, (d - r) * 2.6 + .6), ux = (pos.x - q.x) / d, uz = (pos.z - q.z) / d, X = q.x + ux * v * dt, Z = q.z + uz * v * dt; if (S().passe(q.x, q.z, q.y, X, Z, .3, 2)) { q.x = X; q.z = Z; } else if (S().passe(q.x, q.z, q.y, X, q.z, .3, 2)) q.x = X; else if (S().passe(q.x, q.z, q.y, q.x, Z, .3, 2)) q.z = Z; else if (d > 8) { q.x = X; q.z = Z; } q.y = S().haut(q.x, q.z, q.y); q.a = atan2(ux, uz); if (p) p.va(v); } else if (p) p.va(0);
  }

  return {
    ville(v) {
      id = v; gens = {}; choses = []; attend = 0; suit = null; portee = null; actif = null; fete = null; salue = {};
      surprise = duJour(v, J()); delete HISTOIRES.jour; if (surprise) { HISTOIRES.jour = surprise.histoire; GENS.jour = surprise.personne; if (!fait('jour') && M.indice !== J()) { M.indice = J(); o.tel.message('La ville', 'Il paraît qu’il se passe quelque chose ' + surprise.lieu + '.', { onglet: 'carnet' }, 300); } } if (M.fil && M.fil.id === 'jour' && M.fil.j !== J()) delete M.fil;
      for (const k in HISTOIRES) { const h = HISTOIRES[k]; if (h.v !== v) continue;  const q = pose(h.ou), g = mettre(h.qui, q, k); g.a = atan2(pos.x - g.x, pos.z - g.z); const d = { colis: ['boite', 0, -1.1], marche: ['etal', 0, -1.3], velo: ['velo', 1, .3], photo: ['banc', 0, -.18] }[k]; if (d) chose(d[0], g.x + d[1], g.z + d[2], { decor: 1 }); (h.decor || []).forEach(([f, dx, dz, ...a]) => chose(f, g.x + dx, g.z + dz, { decor: 1 }, ...a)); if (k === 'photo') g.assise = true; }
      if (faites(v) === 3 && !(M.fetes || {})[v]) reunir();
      const f = M.fil; if (f && HISTOIRES[f.id] && HISTOIRES[f.id].v === v) { actif = { id: f.id, h: HISTOIRES[f.id], e: f.e, bien: 0, hors: 0 }; const E = actif.h.etapes[f.e] || {}; if (E.porte) porter(E.porte); etape(); }
    },
    temps(dt) {
      if (!id) return; monOmbre(dt); for (const k in gens) vivre(gens[k], dt); if (attend > 0 && (attend -= dt) <= 0) { if (actif) attend = 10; else reunir(); }
      for (const c of choses) { if (c.saut > 0) { c.saut -= dt; c.m.position.y = c.y + abs(sin(c.saut * 12)) * .18; } if (c.k === 'chat' && !(suit && suit.c === c)) c.m.rotation.y = (c.a || 0) + sin(performance.now() / 900 + c.x) * .5; }
      if (suit && suit.c) { const c = suit.c; suivre(c, dt, 1.1); c.m.position.set(c.x, c.y, c.z); c.m.rotation.y = c.a || 0; }
      const p = o.perso(); if (portee && p) { if (portee.parent !== p.objet) p.objet.add(portee); portee.position.set(0, p.haut * (portee.userData.k === 'pompe' ? .3 : .52), .3); portee.visible = !o.enAuto(); }
      if (actif) { const r = !o.enAuto() && !!S().danger(pos.x, pos.z); if (r && !sur) { if (S().zebre(pos.x, pos.z)) actif.bien++; else actif.hors++; } sur = r;
        const c = actif.cible; if (c && o.libre()) { const d = loin(c); if (!o.enAuto() && d < (c.voir ? 3 : actif.E.t === 'aller' ? 3.2 : 0)) arrive(); else if (o.enAuto() && d < 14 && !actif.dit) { actif.dit = 1; o.dire('Tu y es presque : gare-toi, et finis à pied.', 5000); } else if (actif.E.t === 'trouver' && d < 16 && !actif.vu) { actif.vu = true; o.finGuide(); o.dire(actif.E.dit, 6000); } } }
      montrer();
    },
    proche() {
      if (!id || o.enAuto()) return null; let r = null, m = 3; for (const k in gens) { const g = gens[k], d = loin(g); if (g.p && d < m && !(suit && suit.g === g)) { m = d; r = { t: 'Parler', f: () => parler(g) }; } }
      for (const c of choses) if (c.etape && (c.oui || c.non)) { const d = loin(c); if (d < 2.8 && d < m + .5) { m = d; r = { t: actif && actif.E && actif.E.regarde || 'Regarder le chat', f: () => regarder(c) }; } }
      if (actif && actif.E && actif.E.t === 'photo' && actif.cible && loin(actif.cible) < 14) r = { t: 'Prendre la photo', f: photo };
      if (actif && actif.geste) r = { t: actif.E.t === 'tourner' ? 'C’est par là !' : 'J’y suis !', f: ici };
      return r;
    },
    touche(pres) { if (!id) return null; for (const k in gens) { const g = gens[k]; if (g.p && g.p.objet.visible && loin(g) < 60 && pres(g, 1, 1)) return { x: g.x, z: g.z, r: 1.8, f: () => parler(g) }; } for (const c of choses) if (c.etape && (c.oui || c.non) && pres(c, .3, .7)) return { x: c.x, z: c.z, r: 1.4, f: () => regarder(c) }; return null; },
    mini(pt) { if (!id) return; for (const k in gens) { const g = gens[k]; if (g.h && loin(g) < 75) pt(g.x, g.z, '#c9497a', 8); } if (actif && actif.cible) pt(actif.cible.x, actif.cible.z, '#ff2f6e', 12); },
    // for the phone: the stories of this city, those one has heard of first
    liste() { return Object.keys(HISTOIRES).filter(k => HISTOIRES[k].v === id && !HISTOIRES[k].jour).map(k => { const h = HISTOIRES[k], g = gens[h.qui]; return { k, titre: h.titre, lieu: h.lieu, qui: GENS[h.qui].nom, connu: !!((M.connus || {})[k] || H()[k]), fait: H()[k] || 0, cours: !!actif && actif.id === k, etape: actif && actif.id === k ? [actif.e + 1, h.etapes.length] : null, x: g.x, z: g.z }; }); },
    fete: () => fete && { x: fete.x, z: fete.z, lieu: fete.F.lieu },
    // the surprise of the day, and the notebook that keeps those found (the phone)
    surprise: () => surprise && { sorte: surprise.sorte, lieu: surprise.lieu, titre: surprise.titre, fait: !!fait('jour'), x: gens.jour && gens.jour.x, z: gens.jour && gens.jour.z },
    carnet: () => carnet().filter(c => c.v === id || !id),
    demain(n = 1) { const v = id; arreter(); for (const k in gens) if (gens[k].p) gens[k].p.objet.removeFromParent(); oter(() => true); decale += n; this.ville(v); },
    fin() { id = ''; if (trait) trait.removeFromParent(); barre.hidden = true; porter(null); gens = {}; choses = []; suit = null; actif = null; fete = null; },
    // for the robots
    auSoleil,
    get etat() { return { id, actif: actif && { id: actif.id, e: actif.e, t: actif.E && actif.E.t, cible: actif.cible, bien: actif.bien, hors: actif.hors, geste: actif.geste ? { faux: actif.geste.faux, de: actif.geste.de, ombre: trait && trait.visible ? { x: trait.position.x, z: trait.position.z, long: trait.scale.z * 2 } : null } : null }, gens: Object.keys(gens).map(k => ({ k, x: gens[k].x, z: gens[k].z, h: gens[k].h, la: !!gens[k].p })), choses: choses.map(c => ({ k: c.k, x: c.x, z: c.z, ok: !!c.ok, etape: c.etape })), porte: portee && portee.userData.k, suit: !!suit, fete: !!fete, faites: H(), jour: J(), surprise: surprise && surprise.sorte }; },
    lancer, parler: k => parler(gens[k]), reunir, arreter, HISTOIRES, GENS
  };
}
