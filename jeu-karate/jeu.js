/* Le dojo : les gestes pas à pas, dix fois ensemble, le premier kata, les mots, l'œil du maître, le défi, l'esprit. Les poses et les textes sont dans gestes.js, le corps dans karateka.js.
 * Gardé dans « dojo-karate » : { faits: { id: 1 }, muet }. Chaque chose apprise compte une fois ; la ceinture est celle du jeu, pas la vraie. */
import { karateka, meler, force, charger, partir, PRISE, THREE } from './karateka.js?v=2';
import { nouveauRendu, studio } from '../joueurs/perso3d.js';
const G = window.Gestes, JR = window.Joueurs, $ = s => document.querySelector(s), PRESSE = /[?&]presse\b/.test(location.search), CLE = 'dojo-karate', A = G.avec;
let memo = { faits: {}, muet: false }; try { const l = JSON.parse(localStorage.getItem(CLE)); if (l && l.faits && typeof l.faits === 'object') Object.keys(l.faits).forEach(k => { if (l.faits[k]) memo.faits[k] = 1; }); memo.muet = !!(l && l.muet); } catch (e) { /* on repart à neuf */ }
const garder = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } };
const PARTIES = [[1, 4], [5, 8], [9, 12], [13, 16], [17, 20]], TOUT = G.ORDRE.concat(PARTIES.map((x, i) => 'kata' + i), ['mots', 'oeil', 'defi', 'esprit', 'histoire', 'sports']), CEINTURES = [[0, 'blanche', '#fbfbf7'], [3, 'jaune', '#f3c92b'], [6, 'orange', '#ee8427'], [9, 'verte', '#3b9a51'], [12, 'bleue', '#2f6fc4'], [15, 'marron', '#7a4a2b'], [19, 'noire', '#23212b']];
const combien = () => TOUT.filter(x => memo.faits[x]).length, ceinture = () => CEINTURES.filter(c => combien() >= c[0]).pop();
const j = JR && JR.possible && JR.actif() || { perso: 'renard', couleur: '#2f8fd0', tenue: {} };

/* ---------- la voix et les sons ---------- */
let voix = {}; function voixDe(l) { try { return speechSynthesis.getVoices().filter(v => v.lang.toLowerCase().indexOf(l) === 0)[0] || null; } catch (e) { return null; } }
function choisir() { voix = { fr: voixDe('fr'), ja: voixDe('ja') }; } choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
function taire() { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }
function parler(t, l, r) { if (memo.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { const u = new SpeechSynthesisUtterance(t); u.lang = l === 'ja' ? 'ja-JP' : 'fr-FR'; if (voix[l]) u.voice = voix[l]; u.rate = r || 0.95; speechSynthesis.speak(u); } catch (e) { /* on lit */ } }
function dire(t) { taire(); parler(t, 'fr'); }
function mot(n, suite) { if (!suite) taire(); const x = G.LECTURES[n]; if (!x) return; if (voix.ja) parler(x[0], 'ja', 0.85); else parler(x[1], 'fr', 0.9); }
// une phrase qui contient des mots japonais : chacun est dit comme il faut
const JAPONAIS = new RegExp('\\b(' + Object.keys(G.LECTURES).filter(k => k.length > 4 || k === 'Rei' || k === 'Yoi' || k === 'Yame').sort((a, b) => b.length - a.length).join('|') + ')\\b', 'gi');
function direMele(t) { taire(); const cles = {}; Object.keys(G.LECTURES).forEach(k => { cles[k.toLowerCase()] = k; }); t.split(JAPONAIS).forEach(m => { if (cles[m.toLowerCase()] && JAPONAIS.test(m)) mot(cles[m.toLowerCase()], true); else if (/[a-zà-ÿ]/i.test(m)) parler(m, 'fr'); JAPONAIS.lastIndex = 0; }); }
let ctx = null; function note(f, t, d, v) { if (memo.muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); const a = ctx.currentTime + t, o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.value = f; g.gain.setValueAtTime(0.0001, a); g.gain.exponentialRampToValueAtTime(v || 0.12, a + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, a + d); o.connect(g); g.connect(ctx.destination); o.start(a); o.stop(a + d + 0.05); } catch (e) { /* sans son */ } }
const SON = { oui: () => [587, 784, 988].forEach((f, i) => note(f, i * 0.08, 0.4)), non: () => note(300, 0, 0.2, 0.08), clac: () => { note(1900, 0, 0.05, 0.05); note(180, 0, 0.09, 0.14); }, fete: () => [523, 659, 784, 1046, 1318].forEach((f, i) => note(f, i * 0.1, 0.6)) };

/* ---------- la scène : un dojo tranquille ---------- */
const toile = $('#toile'); let R3, S3, cam, lampe, K, pose = G.GESTES.yoi.e[2][0], vueA = 0.5, vueVoulue = 0.5, haut = 1.35, recul = 6.2, hautV = 1.35, reculV = 6.2, centre = new THREE.Vector3(0, 0.86, 0), vise = centre.clone(), traces = null;
function dessiner(l, h, f) { const c = document.createElement('canvas'); c.width = l; c.height = h; f(c.getContext('2d'), l, h); const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 4; return t; }
function dojo() {
  const s = new THREE.Scene(); s.environment = studio(R3); s.environmentIntensity = 0.55; s.background = new THREE.Color('#f3e3c3');
  lampe = new THREE.DirectionalLight('#fff0d4', 2.3); lampe.castShadow = true; lampe.shadow.mapSize.set(1536, 1536); lampe.shadow.radius = 4; lampe.shadow.bias = -0.0005; lampe.shadow.normalBias = 0.012; Object.assign(lampe.shadow.camera, { left: -2.6, right: 2.6, top: 2.8, bottom: -2.2, near: 1, far: 14 }); s.add(lampe, lampe.target); const f = new THREE.DirectionalLight('#cfe0ff', 0.7); f.position.set(3, 4, -5); s.add(f);
  const natte = dessiner(512, 512, (x, l) => { x.fillStyle = '#cfc38a'; x.fillRect(0, 0, l, l); for (let i = 0; i < 2600; i++) { x.fillStyle = Math.random() < 0.5 ? 'rgba(120,112,58,.13)' : 'rgba(255,248,205,.16)'; x.fillRect(Math.random() * l, Math.random() * l, 26, 1.3); } x.fillStyle = '#5c6b45'; x.fillRect(0, 0, l, 9); x.fillRect(0, 251, l, 10); x.fillStyle = 'rgba(70,64,30,.35)'; x.fillRect(255, 9, 2, 242); x.fillRect(0, 261, 2, 251); });
  natte.wrapS = natte.wrapT = THREE.RepeatWrapping; natte.repeat.set(8, 8); const sol = new THREE.Mesh(new THREE.PlaneGeometry(22, 22), new THREE.MeshStandardMaterial({ map: natte, roughness: 0.95 })); sol.rotation.x = -Math.PI / 2; sol.receiveShadow = true; s.add(sol);
  const mur = dessiner(1024, 384, (x, l, h) => { x.fillStyle = '#fdf6e6'; x.fillRect(0, 0, l, h); const g = x.createLinearGradient(0, 0, 0, h); g.addColorStop(0, 'rgba(255,220,150,.0)'); g.addColorStop(1, 'rgba(240,196,120,.3)'); x.fillStyle = g; x.fillRect(0, 0, l, h); x.strokeStyle = '#7d5230'; x.lineWidth = 5; for (let i = 0; i <= 16; i++) { x.beginPath(); x.moveTo(i * 64, 60); x.lineTo(i * 64, 300); x.stroke(); } for (let i = 0; i < 5; i++) { x.beginPath(); x.moveTo(0, 60 + i * 60); x.lineTo(l, 60 + i * 60); x.stroke(); } x.fillStyle = '#6a4325'; x.fillRect(0, 0, l, 14); x.fillRect(0, 48, l, 16); x.fillRect(0, 298, l, 86); for (let i = 0; i <= 4; i++) x.fillRect(i * 256 - 9, 0, 18, h); });
  for (let i = 0; i < 4; i++) { const m = new THREE.Mesh(new THREE.PlaneGeometry(14, 5.25), new THREE.MeshStandardMaterial({ map: mur, roughness: 1, emissive: '#fff3dc', emissiveMap: mur, emissiveIntensity: 0.32 })); m.position.set(Math.sin(i * Math.PI / 2) * 7, 2.62, Math.cos(i * Math.PI / 2) * 7); m.rotation.y = i * Math.PI / 2 + Math.PI; s.add(m); }      // seul le mur du fond se voit
  traces = new THREE.Group(); traces.visible = false; s.add(traces); return s;
}
// le chemin du kata, peint sur les nattes : il forme la lettre I
function tracer() { const c = new THREE.MeshBasicMaterial({ color: '#c8352b', transparent: true, opacity: 0.5 }), P = G.kata().filter(x => x.n).map(x => x.e[1][0].b), X = P.map(p => p[0]), Z = P.map(p => p[2]), t = (x1, z1, x2, z2) => { const l = Math.hypot(x2 - x1, z2 - z1), m = new THREE.Mesh(new THREE.PlaneGeometry(0.05, l), c); m.rotation.set(-Math.PI / 2, 0, Math.atan2(x2 - x1, z2 - z1)); m.position.set((x1 + x2) / 2, 0.012, (z1 + z2) / 2); traces.add(m); }, x0 = Math.min(...X), x1 = Math.max(...X), z9 = (Z[8] + Z[10]) / 2, z1 = (Z[0] + Z[2]) / 2; t(x0, z1, x1, z1); t(x0, z9, x1, z9); t(0, z1, 0, z9); }
function cadre() {      // la place laissée par la feuille
  const l = innerWidth, h = innerHeight, f = $('#feuille').getBoundingClientRect(), bas = f.left < 5 && f.width > l * 0.9, L = bas ? l : f.left, H = bas ? f.top : h; R3.setPixelRatio(/presse=vite/.test(location.search) ? 0.25 : Math.min(devicePixelRatio || 1, 1.8)); R3.setSize(l, h, false); cam.aspect = l / h; const barre = bas ? 62 : 0, U = H - barre - (bas ? 50 : 0); cam.setViewOffset(l, h, (l - L) / 2, (h - H - (bas ? 12 : 0)) / 2, l, h); cadre.large = L / h; cadre.k = Math.max(h / U, (L / U < 0.95 ? 0.95 * U / L : 1) * h / U); cam.updateProjectionMatrix();
}
let avant = 0, tourne = false;
function image(t) {
  if (document.hidden) { tourne = false; return; } const dt = Math.min(0.05, (t - avant) / 1000 || 0); avant = t; avancer(dt); K.poser(pose, dt); const k = Math.min(1, dt * 5); if (toileMur && toileMur.visible) vise.set(...MILIEU); else vise.set(pose.b[0], 0.86, pose.b[2]); centre.lerp(vise, k); recul += (reculV - recul) * k; haut += (hautV - haut) * k; vueA += (vueVoulue - vueA) * k; cadrerCam(); R3.render(S3, cam); requestAnimationFrame(image);
}
function cadrerCam() { const a = vueA, d = Math.min(toileMur && toileMur.visible ? Math.max(recul * cadre.k, 3.75 / (0.425 * cadre.large)) : recul * cadre.k, 19);      // toute la peinture tient dans la place libre
  cam.position.set(centre.x + Math.sin(a) * d, haut, centre.z + Math.cos(a) * d); cam.lookAt(centre.x, centre.y, centre.z); lampe.target.position.set(centre.x, 0.6, centre.z); lampe.position.set(centre.x - 2.6, 6, centre.z + 3.4 * (Math.cos(a) < 0 ? -1 : 1)); S3.children.forEach(m => { if (m.isMesh && Math.abs(m.position.y - 2.62) < 0.01) m.visible = m.position.x * (cam.position.x) + m.position.z * cam.position.z < 7 * 2.6; }); }
function lancer() { if (!tourne && K) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }
document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); else lancer(); });

/* ---------- jouer une suite de poses ---------- */
let file = [], de = pose, tps = 0, vite = 1;      // file : [{ p, d, fin }]
let prise = 0, avantVif = false;      // l'élan : le corps se ramasse avant un geste vif, puis part (elan.js)
function avancer(dt) { if (!file.length) return; const e = file[0], pas = dt * (PRESSE ? 40 : vite), f = tps || avantVif ? 0 : force(de, e.p, e.d); if (f && prise < PRISE) { prise += pas; const c = Math.min(1, prise / PRISE); pose = charger(de, de, e.p, f * c * c * (3 - 2 * c)); return; }
  const el = avantVif ? 0 : force(de, e.p, e.d); tps += pas; const k = Math.min(1, tps / e.d); pose = partir(de, e.p, k, e.d, el); if (k >= 1) { avantVif = e.d < 0.36; prise = 0; de = pose = e.p; tps = 0; file.shift(); if (e.d < 0.36 && vite >= 1) SON.clac(); if (e.fin) e.fin(); } }
function aller(p, d, fin) { if (!file.length) { de = pose; tps = 0; } file.push({ p, d: d || 0.5, fin }); lancer(); }
let serie = 0, minuteries = []; function arreter() { serie++; minuteries.forEach(clearTimeout); minuteries = []; file = []; de = pose; tps = 0; vite = 1; taire(); $('#grand').hidden = true; } function apres(f, ms) { minuteries.push(setTimeout(f, PRESSE ? 5 : ms)); }
const lecture = t => 900 + t.length * 58;      // le temps de lire, ou d'écouter
// la pose d'où l'on part ne doit jamais faire tourner le corps d'un tour entier
function ramener(p) { const t = Math.PI * 2, n = Math.round((pose.a - p.a) / t) * t; return n ? A(p, { a: p.a + n, pG: [p.pG[0], p.pG[1], p.pG[2], p.pG[3] + n, p.pG[4]], pD: [p.pD[0], p.pD[1], p.pD[2], p.pD[3] + n, p.pD[4]] }) : p; }
function vue(v) { vueVoulue = v === 'dos' ? Math.PI : v === 'profil' ? 1.35 : 0.42; document.querySelectorAll('#vues button').forEach(b => b.setAttribute('aria-pressed', b.dataset.vue === v)); reculV = 6.2; hautV = 1.35; vue.a = v; } vue('face');
document.querySelectorAll('#vues button').forEach(b => { b.onclick = () => vue(b.dataset.vue); });
{ let x0 = null, a0 = 0; toile.addEventListener('pointerdown', e => { x0 = e.clientX; a0 = vueVoulue; }); addEventListener('pointermove', e => { if (x0 !== null) vueVoulue = a0 - (e.clientX - x0) * 0.009; }); ['pointerup', 'pointercancel'].forEach(n => addEventListener(n, () => { x0 = null; })); }

/* ---------- la feuille ---------- */
const F = $('#feuille'), esc = t => String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'), PORTE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9.500h3.500L12 5.500v13l-4.500-4H4z" fill="currentColor"/><path d="M15.500 9a4 4 0 0 1 0 6M18 6.500a7.600 7.600 0 0 1 0 11"/></svg>';
let ecran = '', retourVers = null;
function page(nom, html, vues, retour) { arreter(); decrocher(); ecran = nom; retourVers = retour || accueil; F.innerHTML = html; F.scrollTop = 0; $('#vues').hidden = !vues; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#maison span').textContent = retour === lesGestes ? 'Les gestes' : retour === leKata ? 'Le kata' : 'Le dojo'; traces.visible = /^kata/.test(nom); if (!traces.visible) { hautV = 1.35; reculV = 6.2; } F.focus({ preventScroll: true }); }
function clic(s, f) { F.querySelectorAll(s).forEach(b => { b.addEventListener('click', () => f(b)); }); }
function appris(id) { if (memo.faits[id]) return false; const av = ceinture()[1]; memo.faits[id] = 1; garder(); const c = ceinture(); K.ceinture(c[2]); if (c[1] !== av) { grand('<span class="kanji">帯</span>Ceinture ' + c[1] + ' !', 3600); SON.fete(); } return true; }
let grandN = 0; function grand(h, ms) { const g = $('#grand'), n = ++grandN; g.innerHTML = h; g.hidden = false; if (ms) setTimeout(() => { if (n === grandN) g.hidden = true; }, ms); }

function accueil() {
  const c = ceinture(), n = combien(), suivante = CEINTURES[CEINTURES.indexOf(c) + 1], neuf = G.ORDRE.filter(id => !memo.faits[id])[0], P = [['gestes', '技', 'Les gestes', 'Pas à pas, puis dix fois ensemble'], ['kata', '形', 'Le premier kata', 'Vingt temps contre personne'], ['mots', '言', 'Les mots', 'Compter et parler comme au dojo'], ['oeil', '目', 'L’œil du maître', 'Trouver ce qui ne va pas'], ['defi', '試', 'Le défi', 'Cinq questions'], ['histoire', '史', 'L’histoire du karaté', 'Une île, des bateaux et une légende'], ['sports', '世', 'Ailleurs dans le monde', 'La danse de l’aigle, la capoeira, le kabaddi…'], ['styles', '流', 'Les styles', 'Un karaté, plusieurs écoles'], ['esprit', '心', 'L’esprit du dojo', 'Cinq règles, et des idées à partager']];
  page('accueil', '<h1>Le dojo de karaté</h1><div class="ceinture"><i style="--c:' + c[2] + '"></i><span>Ta ceinture du jeu : ' + c[1] + (suivante ? '. Encore ' + (suivante[0] - n) + ' à apprendre pour la ' + suivante[1] + '.' : ' ! La vraie, c’est ton professeur qui la donne.') + '</span></div><div class="portes">' + (neuf ? '<button type="button" class="porte un" data-va="' + neuf + '"><span class="kanji">' + (neuf === 'rei' ? '礼' : '道') + '</span><span>' + (n ? 'Je continue' : 'Je commence') + '<small>' + G.GESTES[neuf].n + ', ' + G.GESTES[neuf].s + '</small></span></button>' : '') + P.map(p => '<button type="button" class="porte" data-va="' + p[0] + '"><span class="kanji">' + p[1] + '</span><span>' + p[2] + '<small>' + p[3] + '</small></span></button>').join('') + '</div><p class="fin bas">Garde de la place autour de toi. Les gestes se font dans le vide, jamais sur quelqu’un. Les écoles ont de petites différences : ton professeur a raison.</p>', false);
  clic('[data-va]', b => { const v = b.dataset.va; ({ gestes: lesGestes, kata: leKata, mots: lesMots, oeil: oeil, defi: defi, styles: styles, esprit: esprit, histoire: () => histoire(0), sports: () => histoire(0, 'sports') }[v] || (() => geste(v)))(); }); vue('face');
  if (pose !== G.GESTES.yoi.e[2][0]) aller(ramener(G.GESTES.rei.e[0][0]), 0.6); [1, 2, 3].forEach(i => aller(G.GESTES.rei.e[i][0], G.GESTES.rei.e[i][1])); aller(G.GESTES.yoi.e[2][0], 0.8);
}
function lesGestes() {
  const T = { position: 'Les positions', poing: 'Les coups de poing', blocage: 'Les blocages', pied: 'Le coup de pied' };
  page('gestes', '<h2>Les gestes</h2>' + Object.keys(T).map(f => '<p class="sens">' + T[f] + '</p><div class="portes">' + G.ORDRE.filter(id => G.GESTES[id].f === f).map(id => '<button type="button" class="porte' + (memo.faits[id] ? ' fait' : '') + '" data-g="' + id + '"><span class="kanji">' + G.GESTES[id].k[0] + '</span><span>' + G.GESTES[id].n + '<small>' + G.GESTES[id].s + '</small></span></button>').join('') + '</div>').join(''), false); clic('[data-g]', b => geste(b.dataset.g));
}
const entete = g => '<div class="nom"><h2>' + g.n + '</h2><span class="kanji" lang="ja">' + g.k + '</span><button type="button" class="rond" id="ecoute" aria-label="Écouter ' + g.n + '">' + PORTE + '</button></div><p class="sens">' + g.s[0].toUpperCase() + g.s.slice(1) + '</p>';
function geste(id) {
  const g = G.GESTES[id]; let cote = false;
  page('geste', entete(g) + '<p>' + g.but + '</p><div class="etapes">' + g.e.map((e, i) => '<button type="button" class="etape" data-e="' + i + '"><b>' + (i + 1) + '</b><span>' + e[2] + '</span></button>').join('') + '</div><div class="rang"><button type="button" class="gros" id="lent">Pas à pas</button><button type="button" class="gros" id="vrai">En vrai</button></div><button type="button" class="gros un" id="dix">Dix fois ensemble</button>' + (g.cote === false ? '' : '<button type="button" class="gros" id="cote">Changer de côté</button>'), true, lesGestes);
  const P = i => cote ? G.miroir(g.e[i][0]) : g.e[i][0], marquer = i => { F.querySelectorAll('.etape').forEach((b, k) => { if (k === i) { b.setAttribute('aria-current', 'step'); b.scrollIntoView({ block: 'nearest' }); } else b.removeAttribute('aria-current'); }); };
  function etape(i, suite) { const s = serie; marquer(i); direMele(g.e[i][2]); vite = 1; aller(ramener(P(i)), Math.max(0.9, g.e[i][1] * 2), () => { if (suite && s === serie && i + 1 < g.e.length) apres(() => { if (s === serie) etape(i + 1, true); }, lecture(g.e[i][2]) - 700); }); }
  const net = () => { arreter(); };
  clic('.etape', b => { net(); etape(+b.dataset.e); }); $('#ecoute').onclick = () => mot(g.n); $('#lent').onclick = () => { net(); etape(0, true); };
  $('#vrai').onclick = () => { net(); marquer(-1); aller(ramener(P(0)), 0.6); g.e.forEach((e, i) => { if (i) aller(P(i), e[1]); }); };
  if ($('#cote')) $('#cote').onclick = () => { net(); cote = !cote; etape(g.e.length - 1); };
  $('#dix').onclick = () => { net(); dixFois(g); }; mot(g.n); vue('face'); apres(() => etape(0, true), 1500);
}
function dixFois(g) {
  const s = serie; vue(g.f === 'position' && g.id !== 'zenkutsu' ? 'face' : 'dos'); F.innerHTML = entete(g) + '<p>Mets-toi debout, avec de la place autour de toi. Fais le geste avec moi, doucement d’abord' + (g.cote === false ? '.' : ' : un côté, puis l’autre.') + '</p><button type="button" class="gros" id="stop">Arrêter</button>'; $('#ecoute').onclick = () => mot(g.n, true); $('#stop').onclick = () => geste(g.id); dire('Mets-toi debout, avec de la place autour de toi. On y va !'); aller(ramener(g.e[0][0]), 0.8);
  const tour = i => { if (s !== serie) return; if (i === 10) return finDix(g); const m = g.cote !== false && i % 2 === 1, P = k => m ? G.miroir(g.e[k][0]) : g.e[k][0], N = G.NOMBRES[i]; grand('<span class="kanji">' + N[1] + '</span>' + N[0]); mot(N[0]); if (m || i) aller(P(0), 0.5); g.e.forEach((e, k) => { if (k) aller(P(k), e[1] * (i < 4 ? 1.7 : 1.15), k === g.e.length - 1 ? () => apres(() => tour(i + 1), 750) : null); }); }; apres(() => tour(0), 4200);
}
function finDix(g) {
  const neuf = appris(g.id), suite = G.ORDRE[G.ORDRE.indexOf(g.id) + 1]; K.sourire(); mot('Yame'); if (!neuf || $('#grand').hidden || !/Ceinture/.test($('#grand').textContent)) grand('<span class="kanji">止め</span>Yame !', 1800); SON.oui(); aller(G.GESTES.yoi.e[2][0], 0.7); [0, 1, 2, 3].forEach(i => aller(G.GESTES.rei.e[i][0], G.GESTES.rei.e[i][1])); vue('face');
  F.innerHTML = '<h2>Dix fois, bravo !</h2><p>Bois un peu d’eau et respire.</p><div class="regle"><b>En vrai</b><p>Montre ' + g.n + ' à ton professeur, ou à quelqu’un de la maison. Explique-lui un détail que tu as appris.</p></div>' + (suite ? '<button type="button" class="gros un" id="suite">La suite : ' + G.GESTES[suite].n + '</button>' : '') + '<button type="button" class="gros" id="encore">Encore une fois</button>'; if ($('#suite')) $('#suite').onclick = () => geste(suite); $('#encore').onclick = () => geste(g.id);
}

/* ---------- le kata ---------- */
const KATA = G.kata(), TOUR = { '1': 'un quart de tour à gauche', '-2': 'demi-tour, par la droite', '3': 'trois quarts de tour, par la gauche', '0': 'tout droit' }, nomT = x => (x.t === 'gedan' ? 'Gedan barai' : 'Oi zuki'), phraseT = x => nomT(x) + ', ' + TOUR[x.tour] + (x.t === 'oi' ? ', en avançant d’un pas' : '') + (x.kiai ? '. Kiai !' : '');
function vueKata() { reculV = 7.6; hautV = 3.3; vueVoulue = Math.PI; document.querySelectorAll('#vues button').forEach(b => b.setAttribute('aria-pressed', b.dataset.vue === 'dos')); }
function leKata() {
  page('kata', '<h2>Taikyoku shodan</h2><p>Un kata, c’est un combat contre personne : une suite de gestes toujours dans le même ordre. Celui-ci en a vingt, avec deux techniques seulement : <b>gedan barai</b> et <b>oi zuki</b>. Le chemin dessine la lettre I, et l’on revient d’où l’on est parti.</p><button type="button" class="gros un" id="entier">Le voir en entier</button><p class="sens">L’apprendre par morceaux</p><div class="portes">' + PARTIES.map((p, i) => '<button type="button" class="porte' + (memo.faits['kata' + i] ? ' fait' : '') + '" data-p="' + i + '"><span>Temps ' + p[0] + ' à ' + p[1] + '</span></button>').join('') + '</div><button type="button" class="gros" id="apres">Et après ? Cinq questions</button>', false);
  vueKata(); aller(ramener(KATA[0].e[4][0]), 0.8); $('#entier').onclick = () => { page('kata-entier', '<h2>Taikyoku shodan</h2><p class="sens" id="temps" aria-live="off">Rei, le salut.</p><button type="button" class="gros" id="stop">Arrêter</button>', false, leKata); $('#stop').onclick = leKata; vueKata(); jouerKata(0, 21, 1); }; clic('[data-p]', b => partie(+b.dataset.p)); $('#apres').onclick = etApres;
}
function un(x, v, fin) { vite = v; x.e.forEach((e, i) => aller(e[0], e[1], i === x.e.length - 1 ? fin : null)); }
function jouerKata(i, z, v) { const s = serie, x = KATA[i], t = $('#temps'); if (t) t.textContent = x.n ? x.n + '. ' + phraseT(x) : x.dit; un(x, v, () => { if (x.kiai) { grand('<span class="kanji">気合</span>Kiai !', 900); mot('Kiai'); } if (i < z) apres(() => { if (s === serie) jouerKata(i + 1, z, v); }, i ? 420 : 800); }); }
// un temps à la fois, à son rythme : l'enfant fait, puis demande la suite
function partie(p) {
  const [d, f] = PARTIES[p]; let i = d - 1; page('kata-partie', '<h2>Temps ' + d + ' à ' + f + '</h2><p>Mets-toi debout, tourné comme lui. Fais chaque temps avec lui.</p><div class="etapes">' + KATA.slice(d, f + 1).map(x => '<button type="button" class="etape" data-e="' + x.n + '"><b>' + x.n + '</b><span>' + phraseT(x) + '</span></button>').join('') + '</div><button type="button" class="gros un" id="suivant">Commencer</button><button type="button" class="gros" id="refaire">Revoir depuis le début</button>', false, leKata); vueKata();
  const depart = () => { const x = KATA[d - 1]; i = d - 1; aller(ramener(x.e[x.e.length - 1][0]), 1); }, faire = n => { arreter(); if (n !== i + 1) { const q = KATA[n - 1]; aller(ramener(q.e[q.e.length - 1][0]), 0.6); } i = n; const x = KATA[n]; F.querySelectorAll('.etape').forEach(b => { if (+b.dataset.e === n) { b.setAttribute('aria-current', 'step'); b.scrollIntoView({ block: 'nearest' }); } else b.removeAttribute('aria-current'); }); $('#suivant').textContent = n === f ? 'Je sais le faire' : 'Suivant'; direMele(phraseT(x)); x.e.forEach((e, k) => aller(e[0], e[1] * 1.8, k ? () => { SON.clac(); if (x.kiai) grand('<span class="kanji">気合</span>Kiai !', 1500); } : null)); };
  depart(); clic('.etape', b => faire(+b.dataset.e)); $('#refaire').onclick = () => { arreter(); depart(); apres(() => faire(d), 1200); };
  $('#suivant').onclick = () => { if (i < f) faire(i + 1); else { appris('kata' + p); SON.fete(); if (p < 4) partie(p + 1); else leKata(); } };
}

/* ---------- les questions ---------- */
const h = n => Math.floor(Math.random() * n), melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const k = h(i + 1); [l[i], l[k]] = [l[k], l[i]]; } return l; }, autres = (l, sauf, n) => melange(l.filter(x => x !== sauf)).slice(0, n);
let QU = null;
function questions(nom, L, id, retour) {
  let k = 0, justes = 0; const suivante = () => {
    if (k === L.length) { if (justes >= 3) appris(id); page(nom + '-fin', '<h2>' + (justes === L.length ? 'Sans une erreur !' : justes >= 3 ? 'Bravo !' : 'Encore un peu d’entraînement') + '</h2><p>' + justes + ' sur ' + L.length + ' du premier coup.</p><button type="button" class="gros un" id="encore">Encore cinq questions</button><button type="button" class="gros" id="fin">J’arrête là</button>', false, retour); if (justes >= 3) SON.fete(); vue('face'); [0, 1, 2, 3].forEach(i => aller(ramener(G.GESTES.rei.e[i][0]), G.GESTES.rei.e[i][1])); $('#encore').onclick = () => ({ oeil, defi, apres: etApres, mots: motsDefi, histoire: () => histoireQuestions('histoire'), sports: () => histoireQuestions('sports') }[nom])(); $('#fin').onclick = retour || accueil; return; }
    const q = QU = L[k]; let fautes = 0, fini = false; page(nom + '-q', '<div class="points">' + L.map((x, i) => '<i class="' + (i <= k ? 'la' : '') + '"></i>').join('') + '</div><p class="question">' + esc(q.q) + '</p><div class="choix">' + q.c.map((c, i) => '<button type="button" data-k="' + i + '">' + esc(c) + '</button>').join('') + '</div><p class="aide" role="status"></p><button type="button" class="gros un" id="suite" hidden>Continuer</button>', !!q.vues, retour); traces.visible = nom === 'apres'; if (q.son) mot(q.son); else direMele(q.q); if (q.scene) q.scene();
    clic('[data-k]', b => { if (fini) return; const a = F.querySelector('.aide'); if (+b.dataset.k === q.b) { fini = true; b.classList.add('oui'); if (!fautes) justes++; K.sourire(); SON.oui(); a.textContent = q.aide || 'Oui !'; a.className = 'aide bien'; if (q.apres) q.apres(); direMele(a.textContent); if (JR && JR.difficulte && JR.actif()) JR.resultat(!fautes); k++; $('#suite').hidden = false; $('#suite').onclick = suivante; $('#suite').scrollIntoView({ block: 'nearest' }); } else if (!b.classList.contains('non')) { fautes++; b.classList.add('non'); SON.non(); a.textContent = q.indice || 'Regarde encore une fois.'; direMele(a.textContent); } });
  }; suivante();
}
function poseQ(q, bon, faux, plus) { const c = melange([bon].concat(faux)); return Object.assign({ q, c, b: c.indexOf(bon) }, plus); }
const niveau = () => JR && JR.difficulte && JR.difficulte() || 7;
function montrer(g, m) { const P = i => m ? G.miroir(g.e[i][0]) : g.e[i][0]; return () => { vue('face'); const boucle = () => { const s = serie; aller(ramener(P(0)), 0.7); g.e.forEach((e, i) => { if (i) aller(P(i), e[1] * 1.5, i === g.e.length - 1 && !PRESSE ? () => apres(() => { if (s === serie) boucle(); }, 1600) : null); }); }; boucle(); }; }
function defi() {
  const n = niveau(), d = n < 6 ? 0 : n < 8 ? 1 : 2, faux = n < 6 ? 1 : n < 8 ? 2 : 3, D = G.ORDRE.map(i => G.GESTES[i]).filter(g => g.d <= d), M = G.MOTS.slice(0, n < 6 ? 5 : 14), L = [];
  melange(D).slice(0, 2).forEach(g => L.push(poseQ('Quel est ce geste ?', g.n + ', ' + g.s, autres(D, g, faux).map(x => x.n + ', ' + x.s), { scene: montrer(g, h(2)), vues: true, geste: g.id, aide: 'Oui, ' + g.n + '. ' + g.but })));
  { const g = melange(D.filter(x => x.f === 'blocage' || x.f === 'pied' || x.id === 'oi' || x.id === 'kiba' || d === 0))[0]; L.push(poseQ('Que veut dire ' + g.n + ' ?', g.s, autres(D, g, faux).map(x => x.s), { scene: montrer(g), vues: true, aide: g.n + ' : ' + g.s + '.' })); }
  { const i = h(n < 6 ? 5 : 10), N = G.NOMBRES[i]; L.push(poseQ('Quel nombre est-ce : ' + N[0] + ' ?', String(i + 1), autres(G.NOMBRES.slice(0, n < 6 ? 5 : 10), N, faux).map(x => String(G.NOMBRES.indexOf(x) + 1)), { son: N[0], aide: N[0] + ', c’est ' + (i + 1) + '.', indice: 'Compte tout bas : ichi, ni, san…' })); }
  { const m = M[h(M.length)]; L.push(poseQ('Que veut dire ' + m[0] + ' ?', m[2], autres(M, m, faux).map(x => x[2]), { aide: m[0] + ' : ' + m[2] })); } questions('defi', melange(L), 'defi', accueil);
}
function oeil() {
  const n = niveau(), base = n < 6 ? G.FAUTES.filter(f => /dos|talon|haut/.test(f.f)) : G.FAUTES, L = melange(base).slice(0, 5).map(f => { const g = G.GESTES[f.g], bon = g.e[g.e.length - 1][0], m = h(2) === 1, faux = [...new Set(G.FAUTES.map(x => x.f))].filter(x => x !== f.f && !G.FAUTES.some(y => y.g === f.g && y.f === x)), P = f.g === 'oi' ? G.poser(A(G.GESTES.gedan.e[2][0], { v: 0, ...f.x }), 0, 0.84, 0) : A(bon, f.x);
    const pas = G.FAUTES.filter(y => y.g === f.g && y !== f).map(y => y.f).slice(0, 1); return poseQ('Voici ' + g.n + '. Qu’est-ce qui ne va pas ?', f.f, pas.concat(melange(faux).filter(x => !/cheval|haut/.test(x))).slice(0, n < 6 ? 1 : 2), { vues: true, faute: f, indice: 'Tourne autour de lui, et regarde du bas vers le haut.', aide: f.c, scene: () => { vue('profil'); aller(ramener(m ? G.miroir(P) : P), 0.9); }, apres: () => aller(m ? G.miroir(bon) : bon, 1.1) }); });
  questions('oeil', L, 'oeil', accueil);
}
function etApres() {
  const n = niveau(), I = melange(KATA.filter(x => x.n > 1).map(x => x.n)).slice(0, 5).sort((a, b) => a - b), toutes = [...new Set(KATA.filter(x => x.n).map(x => nomT(x) + ', ' + TOUR[x.tour]))];
  questions('apres', I.map(i => { const x = KATA[i], b = nomT(x) + ', ' + TOUR[x.tour]; return poseQ('Il vient de faire le temps ' + (i - 1) + '. Et après ?', b, autres(toutes, b, n < 7 ? 1 : 3), { temps: i, indice: 'Pense à la lettre I sur le sol : où n’est-on pas encore allé ?', aide: 'Oui : ' + phraseT(x), scene: () => { vueKata(); const p = KATA[i - 1], q = KATA[Math.max(0, i - 2)]; aller(ramener(q.e[q.e.length - 1][0]), 0.6); p.e.slice(-2).forEach(e => aller(e[0], e[1] * 1.6)); }, apres: () => x.e.forEach(e => aller(e[0], e[1] * 1.6)) }); }), 'kata-suite', leKata);
}

/* ---------- les mots et l'esprit ---------- */
function lesMots() {
  page('mots', '<h2>Les mots du dojo</h2><p>Partout dans le monde, on les dit en japonais. Touche pour écouter' + (voix.ja ? '.' : ' (cet appareil n’a pas de voix japonaise : la prononciation est approchée).') + '</p><p class="sens">Compter jusqu’à dix</p><div class="compte">' + G.NOMBRES.map((x, i) => '<button type="button" data-m="' + x[0] + '"><b>' + (i + 1) + '</b>' + x[0] + '</button>').join('') + '</div><button type="button" class="gros un" id="jouer">Cinq questions</button><div class="mots">' + G.MOTS.map(x => '<button type="button" data-m="' + x[0] + '"><span class="kanji" lang="ja">' + x[1] + '</span><span>' + x[0] + '<small>' + x[2] + '</small></span></button>').join('') + '</div>', false); clic('[data-m]', b => mot(b.dataset.m)); $('#jouer').onclick = motsDefi;
}
function motsDefi() {
  const n = niveau(), f = n < 6 ? 1 : n < 8 ? 2 : 3, N = G.NOMBRES.slice(0, n < 6 ? 5 : 10), L = []; melange(N).slice(0, 3).forEach((x, k) => { const i = G.NOMBRES.indexOf(x) + 1; L.push(k < 2 ? poseQ('Quel nombre est-ce : ' + x[0] + ' ?', String(i), autres(N, x, f).map(y => String(G.NOMBRES.indexOf(y) + 1)), { son: x[0], aide: x[0] + ', c’est ' + i + '.', indice: 'Compte tout bas : ichi, ni, san…' }) : poseQ('Comment dit-on ' + i + ' ?', x[0], autres(N, x, f).map(y => y[0]), { aide: i + ' se dit ' + x[0] + '.', indice: 'Compte tout bas : ichi, ni, san…' })); });
  melange(G.MOTS).slice(0, 2).forEach(m => L.push(poseQ('Que veut dire ' + m[0] + ' ?', m[2], autres(G.MOTS, m, f).map(x => x[2]), { aide: m[0] + ' : ' + m[2] }))); questions('mots', L, 'mots', lesMots);
}
function esprit() { page('esprit', '<h2>L’esprit du dojo</h2><p>Dans beaucoup de dojos, on récite cinq règles à la fin du cours. Ici, pas de bonne ou de mauvaise réponse : parles-en avec quelqu’un.</p>' + G.ESPRIT.map(x => '<div class="regle"><b>' + x[0] + '</b><p>' + x[1] + '</p><p>' + x[2] + '</p></div>').join('') + '<button type="button" class="gros un" id="parle">Nous en avons parlé</button>', false); $('#parle').onclick = () => { appris('esprit'); SON.oui(); accueil(); }; aller(ramener(G.GESTES.rei.e[0][0]), 0.8); aller(G.GESTES.rei.e[1][0], 1); aller(G.GESTES.rei.e[0][0], 1.2); }

/* ---------- l'histoire : une grande peinture accrochée, un geste, une question à se poser ---------- */
const RECITS = { histoire: window.Histoire, sports: window.Sports }, MILIEU = [1.2, 1.04, -0.4]; let toileMur = null, accrochee = '', cartel = 0;
function decrocher() { cartel++; if (toileMur) toileMur.visible = false; accrochee = ''; }
async function accrocher(nom) {
  const c = ++cartel; vueVoulue = 0; reculV = 6.6; hautV = 1.2; accrochee = nom;
  if (!toileMur) {
    toileMur = new THREE.Group(); const bois = new THREE.MeshStandardMaterial({ color: '#6a4325', roughness: 0.6 }), or = new THREE.MeshStandardMaterial({ color: '#e0b04a', roughness: 0.35, metalness: 0.4 }), fond = new THREE.Mesh(new THREE.BoxGeometry(2.62, 2.03, 0.03), new THREE.MeshStandardMaterial({ color: '#b8423a', roughness: 0.9 })); toileMur.add(fond);
    [1.05, -1.05].forEach(y => { const b = new THREE.Mesh(new THREE.CylinderGeometry(0.045, 0.045, 2.8, 20), bois); b.rotation.z = Math.PI / 2; b.position.y = y; toileMur.add(b); [-1.42, 1.42].forEach(x => { const o = new THREE.Mesh(new THREE.SphereGeometry(0.065, 20, 14), or); o.position.set(x, y, 0); toileMur.add(o); }); });
    toileMur.image = new THREE.Mesh(new THREE.PlaneGeometry(2.46, 1.845), new THREE.MeshBasicMaterial({ color: '#fbf4e2', toneMapped: false })); toileMur.image.position.z = 0.02; toileMur.add(toileMur.image); toileMur.traverse(m => { if (m.isMesh) m.castShadow = true; }); toileMur.position.set(1.45, 1.22, -0.75); S3.add(toileMur);
  }
  toileMur.visible = true; const m = toileMur.image.material; if (!m.map) toileMur.image.visible = false;
  try { const { peinture } = await import('./peintures.js'), i = await peinture(nom); if (c !== cartel) return; if (m.map) m.map.dispose(); const t = new THREE.CanvasTexture(i); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 8; m.map = t; m.color.set('#fff'); m.needsUpdate = true; toileMur.image.visible = true; toileMur.montree = nom; } catch (e) { if (c === cartel) toileMur.visible = false; }      // sans peinture, le récit continue
}
const insec = t => t.replace(/« /g, '«\u00a0').replace(/ ([»:;!?])/g, '\u00a0$1');
function histoire(i, recit = 'histoire') {
  const HI = RECITS[recit], H = HI.PAGES[i], fin = i === HI.PAGES.length - 1, e = H.e || G.GESTES[H.g].e;
  page(recit, '<div class="points tous">' + HI.PAGES.map((x, k) => '<i class="' + (k <= i ? 'la' : '') + '"></i>').join('') + '</div><div class="nom serre"><h2>' + H.t + '</h2><button type="button" class="rond" id="ecoute" aria-label="Écouter">' + PORTE + '</button></div>' + (H.legende ? '<p class="sens">On le raconte, mais ce n’est pas sûr</p>' : '') + '<p class="recit">' + insec(H.x) + '</p><div class="regle"><b>Et toi ?</b><p>' + insec(H.p) + '</p></div><div class="rang bas colle">' + (i ? '<button type="button" class="gros" id="avant">Avant</button>' : '') + '<button type="button" class="gros un" id="suite">' + (fin ? 'Cinq questions' : 'La suite') + '</button></div>', false, i ? () => histoire(0, recit) : accueil);
  retourVers = accueil; accrocher(H.o); const lire = () => direMele(H.x.replace(/« te »/g, 'té').replace('Pinan', 'pinane')); lire(); $('#ecoute').onclick = lire; if (i) $('#avant').onclick = () => histoire(i - 1, recit); $('#suite').onclick = () => (fin ? histoireQuestions(recit) : histoire(i + 1, recit));
  aller(ramener(e[0][0]), 0.7); e.forEach((x, k) => { if (k) aller(x[0], H.e ? x[1] : Math.max(0.3, x[1] * 1.4)); });
}
function histoireQuestions(recit = 'histoire') {
  const HI = RECITS[recit], n = niveau(), d = n < 6 ? 0 : n < 8 ? 1 : 2, faux = n < 6 ? 1 : n < 8 ? 2 : 3, bon = HI.QUESTIONS.filter(q => q[4] <= d), choisies = d ? melange(bon.filter(q => q[4] === d)).slice(0, 3) : [], L = melange(choisies.concat(melange(bon.filter(q => !choisies.includes(q))).slice(0, 5 - choisies.length)));
  questions(recit, L.map(q => poseQ(q[0], q[1], melange(q[2]).slice(0, faux), { aide: q[3], indice: q[6], scene: () => accrocher(q[5]) })), recit, () => histoire(0, recit));
}
function styles() { const Z = G.GESTES.zenkutsu.e, fin = Z[Z.length - 1][0], debout = G.GESTES.yoi.e[G.GESTES.yoi.e.length - 1][0]; page('styles', '<h2>Les styles</h2><p>Le karaté vient d’Okinawa, une île du Japon. Des maîtres l’ont enseigné chacun à sa façon. Si ton cours fait un geste autrement qu’ici, c’est peut-être simplement son style.</p>' + G.STYLES.map((x, i) => '<div class="regle"><b>' + x[0] + '</b><p>' + x[1] + '</p>' + (x[2] ? '<button type="button" class="gros" data-s="' + i + '">Voir la hauteur</button>' : '') + '</div>').join('') + '<button type="button" class="gros" id="parle">J’ai demandé quel est mon style</button>', true); vue('profil'); clic('[data-s]', b => { arreter(); aller(meler(debout, fin, G.STYLES[+b.dataset.s][2]), 0.9); }); $('#parle').onclick = accueil; }

$('#maison').onclick = () => (retourVers || accueil)(); addEventListener('keydown', e => { if (e.key === 'Escape' && ecran !== 'accueil') retourVers(); });
const son = $('#son'), etatSon = () => { son.setAttribute('aria-pressed', memo.muet); son.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }; son.onclick = () => { memo.muet = !memo.muet; garder(); etatSon(); taire(); }; etatSon();
addEventListener('pagehide', taire);
(async () => {
  try { R3 = nouveauRendu(toile, { alpha: false }); } catch (e) { F.innerHTML = '<h1>Le dojo de karaté</h1><p>Cet appareil n’affiche pas la 3D. Essaie avec une autre tablette ou un autre navigateur.</p>'; return; }
  R3.shadowMap.enabled = true; R3.shadowMap.type = THREE.PCFSoftShadowMap; cam = new THREE.PerspectiveCamera(24, 1, 0.1, 60); S3 = dojo(); tracer(); K = await karateka(j, ceinture()[2]); S3.add(K.objet); accueil(); cadre(); addEventListener('resize', cadre); new ResizeObserver(cadre).observe(F); recul = reculV; lancer();
  window.Dojo = { styles, histoire, histoireQuestions, etat: () => ({ ecran, file: file.length, q: QU, memo }), pose: () => pose, geste, defi, oeil, etApres, partie, leKata, dixFois: id => { arreter(); dixFois(G.GESTES[id]); }, fixer: (p, a, r, ht) => { arreter(); pose = de = p; if (a != null) vueA = vueVoulue = a; if (r) { recul = reculV = r; haut = hautV = ht || 1.35; } }, scene: () => ({ S3, cam, R3, K, traces }) };
})();
