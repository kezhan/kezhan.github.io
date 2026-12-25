/* Académia : les gestes du combat. D'abord la chorégraphie de chaque famille, en deux forces : Matty se cabre et lance,
   Plumix monte et pique, Bärli piétine puis s'écrase de tout son poids, Léiwchen rugit ou bondit en zigzag, Cavalin
   saute en L, Poussik tourbillonne. Une chorégraphie est une suite de poses [ms, chemin vers l'autre (0 à 1), hauteur,
   angle, largeur, hauteur du corps, tours] ; en 3D, le squelette suit (js/jeu3d/creatures3d.js, `style`).
   Ensuite, de temps en temps, l'enfant tient le geste : il guide son compagnon d'étoile en étoile, le tend comme une
   fronde, charge l'attaque ultime en le touchant, ou saute au bon moment. Rien n'est jamais perdu : sans lui, le geste
   part tout seul. Rien de tout cela en recette (TEST) ni pour qui préfère moins de mouvement (calme()). */
const GESTES = {
  //           lance : la gerbe part ; choc : le coup porte
  matty: {style: "lance",
    vif: {lance: 230, choc: 520, p: [[0, 0, 0, 0, 1, 1], [170, -.05, .02, -13, .95, 1.07], [250, .07, .1, 10, 1.04, .97], [390, .02, 0, -9, .96, 1.05], [470, .09, .1, 11, 1.04, .97], [760, 0, 0, 0, 1, 1]]},
    fort: {lance: 560, choc: 860, p: [[0, 0, 0, 0, 1, 1], [160, 0, 0, 0, 1.12, .84], [380, .06, .62, -10, .92, 1.1], [560, .08, .66, -14, .95, 1.06], [680, .1, 0, 6, 1.2, .78], [760, .1, 0, 6, 1.2, .78], [1080, 0, 0, 0, 1, 1]]}},
  plumix: {style: "vol",
    vif: {lance: 260, choc: 520, p: [[0, 0, 0, 0, 1, 1], [240, -.06, .42, -10, .97, 1.05], [330, -.04, .46, -6, 1, 1], [520, .7, .12, 20, 1.08, .92], [580, .72, .1, 20, 1.1, .9], [820, .3, .5, -12, .97, 1.04], [1060, 0, 0, 0, 1, 1]]},
    fort: {lance: 640, choc: 900, p: [[0, 0, 0, 0, 1, 1], [260, -.1, .5, -14, .96, 1.06], [480, .1, .85, -8, 1, 1, 0], [660, .22, .8, 0, 1, 1, 1], [900, .8, .1, 26, 1.12, .88, 1], [980, .82, .08, 26, 1.14, .86, 1], [1220, .35, .6, -14, .96, 1.05, 1], [1480, 0, 0, 0, 1, 1, 1]]}},
  barli: {style: "pietine",
    vif: {lance: 260, choc: 560, sol: [250, 500], p: [[0, 0, 0, 0, 1, 1], [160, .02, .16, -9, .97, 1.07], [250, .05, 0, 5, 1.12, .87], [410, .07, .16, -9, .97, 1.07], [500, .1, 0, 6, 1.14, .85], [800, 0, 0, 0, 1, 1]]},
    fort: {lance: 760, choc: 900, sol: [860], p: [[0, 0, 0, 0, 1, 1], [220, -.06, 0, -5, 1.16, .8], [560, .45, .95, -10, .92, 1.12], [700, .62, 1, 4, .95, 1.08], [860, .68, .04, 8, 1.28, .7], [960, .68, .04, 8, 1.26, .72], [1240, .3, .4, -8, .96, 1.05], [1460, 0, 0, 0, 1, 1]]}},
  leiwchen: {style: "rugit",
    vif: {lance: 330, choc: 620, p: [[0, 0, 0, 0, 1, 1], [300, -.05, 0, -8, 1.1, 1.1], [390, .1, .03, 9, 1.04, .95], [440, .09, .03, 6, 1.05, .96], [490, .1, .03, 10, 1.04, .95], [560, .09, .03, 6, 1.05, .96], [860, 0, 0, 0, 1, 1]]},
    fort: {lance: 560, choc: 860, p: [[0, 0, 0, 0, 1, 1], [200, -.1, 0, -9, 1.14, .84], [360, .18, .28, -4, .97, 1.06], [470, .3, 0, 6, 1.08, .92], [640, .46, .5, -10, .94, 1.1], [860, .82, .16, 24, 1.12, .9], [950, .84, .14, 24, 1.14, .88], [1200, .35, .42, -8, .97, 1.05], [1420, 0, 0, 0, 1, 1]]}},
  cavalin: {style: "rue",
    vif: {lance: 300, choc: 560, p: [[0, 0, 0, 0, 1, 1], [120, 0, 0, 0, 1.12, .86], [330, 0, .62, -6, .94, 1.08], [560, .72, .3, 16, 1.06, .95], [630, .74, .28, 16, 1.1, .92], [840, .3, .3, -8, 1, 1], [1040, 0, 0, 0, 1, 1]]},
    fort: {lance: 640, choc: 960, p: [[0, 0, 0, 0, 1, 1], [120, 0, 0, 0, 1.12, .86], [300, 0, .55, -6, .94, 1.08], [470, .32, .5, 6, 1, 1], [560, .34, .1, 0, 1.1, .9], [730, .36, .8, -8, .94, 1.08], [960, .84, .3, 22, 1.1, .92], [1050, .86, .28, 22, 1.14, .9], [1290, .35, .4, -8, 1, 1], [1510, 0, 0, 0, 1, 1]]}},
  poussik: {style: "tourne",
    vif: {lance: 300, choc: 600, p: [[0, 0, 0, 0, 1, 1, 0], [180, -.04, 0, 0, 1.12, .84, -.12], [460, .1, .24, 0, .96, 1.06, .8], [640, .12, .1, 0, 1, 1, 1], [880, 0, 0, 0, 1, 1, 1]]},
    fort: {lance: 520, choc: 860, p: [[0, 0, 0, 0, 1, 1, 0], [220, -.08, 0, 0, 1.18, .78, -.2], [560, .3, .5, 0, .94, 1.08, 1.2], [860, .8, .2, 8, 1, 1, 2.6], [950, .82, .18, 8, 1.08, .92, 3], [1200, .35, .4, 0, 1, 1, 3], [1440, 0, 0, 0, 1, 1, 3]]}},
  // le dragon : il s'enroule, ondule en l'air comme un ruban, plonge
  long: {style: "tourne",
    vif: {lance: 320, choc: 640, p: [[0, 0, 0, 0, 1, 1], [180, -.05, 0, -6, 1.1, .88], [340, .04, .3, 8, .95, 1.07], [500, .14, .18, -8, 1.02, 1], [640, .16, .26, 10, .97, 1.04], [780, .08, .1, -4, 1, 1], [960, 0, 0, 0, 1, 1]]},
    fort: {lance: 620, choc: 1040, p: [[0, 0, 0, 0, 1, 1, 0], [200, -.08, 0, -8, 1.16, .82, 0], [420, .1, .5, 10, .94, 1.08, 0], [600, .28, .32, -12, 1, 1, .5], [780, .46, .62, 12, .95, 1.06, 1], [1040, .82, .16, 24, 1.1, .92, 1], [1130, .84, .14, 24, 1.13, .89, 1], [1380, .35, .45, -8, .97, 1.04, 1], [1620, 0, 0, 0, 1, 1, 1]]}},
  // l'Ombre : elle gonfle, tremble, plonge
  ombre: {style: "", vif: {lance: 0, choc: 560, p: [[0, 0, 0, 0, 1, 1], [260, -.08, .02, 7, 1.14, 1.1], [320, -.09, .02, 3, 1.16, 1.12], [380, -.08, .02, 8, 1.15, 1.1], [560, .5, .02, -14, .96, 1.02], [620, .52, 0, -14, 1.1, .9], [900, 0, 0, 0, 1, 1]]}},
  // lâché par l'enfant : il part d'où il est, droit sur l'Ombre
  lache: {lance: 60, choc: 300, p: [[0, .5, .1, -8, 1.06, .94], [80, .5, .14, -10, .92, 1.08], [300, .86, .14, 26, 1.12, .9], [400, .88, .12, 26, 1.16, .86], [660, .35, .6, -10, .96, 1.05], [900, 0, 0, 0, 1, 1]]}
};

// joue la chorégraphie ; rend quand la gerbe part, quand le coup porte, et la promesse de la fin. `elan` : la place où l'enfant l'a lâché
SceneCombat.prototype.geste = function(cible, famille, fort = false, elan = null){
  const F = GESTES[famille] || GESTES.poussik, G = elan ? GESTES.lache : fort && F.fort || F.vif, s = this[cible];
  if (TEST || calme() || !s || !s.active) return {lance: 0, choc: calme() ? 170 : 0, fin: this.anim(cible, "attaque")};
  const b = this.base[cible], autre = this.base[cible === "moi" ? "lui" : "moi"], sens = cible === "moi" ? 1 : -1, h = s.displayHeight, P = G.p, D = P[P.length - 1][0];
  const lisse = t => t * t * (3 - 2 * t), etat = {t: 0}; let k = 1, fantome = 0, sols = (G.sol || []).slice();
  this.occupe[cible] = true; if (s.souffle) s.souffle.pause();
  s.geste3d = {style: F.style, duree: D / 1000, lance: G.choc / D};
  const poser = () => {
    if (!s.active) return; const t = etat.t; while (k < P.length - 1 && t > P[k][0]) k++;
    const A = P[k - 1], B = P[k], u = lisse(Math.min(1, Math.max(0, (t - A[0]) / (B[0] - A[0])))), v = i => (A[i] || 0) + ((B[i] || 0) - (A[i] || 0)) * u;
    let x = b.x + (autre.x - b.x) * v(1), y = b.y + (autre.y - b.y) * v(1) - v(2) * h * .8;
    if (elan) { const m = lisse(Math.min(1, t / G.choc)); x = elan.x + (x - elan.x) * m; y = elan.y + (y - elan.y) * m; }
    y = Math.max(y, Math.min(b.y, h * v(5) + 6 * RATIO));      // jamais coupé par le haut de l'écran
    const tour = v(6), vite = Math.hypot(x - s.x, y - s.y) > h * .035;
    s.setPosition(x, y).setAngle(v(3) * sens); s.tour = tour; const flanc = s.en3d ? 1 : Math.cos(tour * 2 * Math.PI);
    s.setScale(s.base * v(4) * (Math.abs(flanc) < .12 ? .12 : flanc), s.base * v(5));
    if (vite && t - fantome > 45) { fantome = t; this.fantome(s); }
    if (sols.length && t >= sols[0]) { sols.shift(); this.cameras.main.shake(170, fort ? .012 : .006); effetHD(this, "fumee", x - h * .2, y, h * .4, 4.9); effetHD(this, "fumee", x + h * .2, y, h * .4, 4.9); }
  };
  const fin = this.promesse(D + 500, ok => this.tweens.add({targets: etat, t: D, duration: D, onUpdate: poser, onComplete: ok})).then(() => {
    this.occupe[cible] = false; if (!s.active) return; s.setPosition(b.x, b.y).setAngle(0).setScale(s.base); s.tour = 0; if (s.souffle) s.souffle.resume();
  });
  return {lance: G.lance, choc: G.choc, fin};
};
// une trace claire derrière qui va vite
SceneCombat.prototype.fantome = function(s){
  const m = s.im3d && s.im3d.active ? s.im3d : s, f = this.add.image(m.x, m.y, m.texture.key, m.frame.name).setOrigin(m.originX, m.originY).setScale(m.scaleX, m.scaleY).setAngle(m.angle).setDepth(4.9).setAlpha(.34).setTint(0xFFF0B8);
  this.tweens.add({targets: f, alpha: 0, duration: 230, onComplete: () => f.destroy()});
};
// le choc : la caméra se serre un instant sur l'Ombre
SceneCombat.prototype.serrer = function(force = 1){
  if (TEST || calme()) return; const c = this.cameras.main;
  this.tweens.add({targets: c, zoom: 1 + .045 * force, duration: 80, yoyo: true, hold: 60, ease: "Quad.easeOut", onComplete: () => c.setZoom(1)});
};

/* ---------- l'enfant tient le geste ---------- */
const TEINTE_FAMILLE = {matty: "#5cc4ff", plumix: "#b58cff", barli: "#5fd48a", leiwchen: "#ffc83d", cavalin: "#7fe0d0", poussik: "#8ed44f", long: "#4fd6b8"};
const gesteDit = {};      // la consigne entière les premières fois, ensuite quelques mots
let gesteSuivant = Math.random() < .5 ? "guide" : "fronde";
/* genre : "guide", "fronde", "charge" ou "saute". Rend {note: 0 (rien fait) à 3, elan: où il a été lâché} */
function tenirGeste(S, genre, c, {petit = false} = {}){
  const s0 = S(); if (TEST || calme() || !s0 || !s0.moi || !s0.moi.active || !s0.lui.active) return Promise.resolve({note: 0, elan: null});
  if (genre === "frappe") { genre = gesteSuivant; gesteSuivant = genre === "guide" ? "fronde" : "guide"; }
  const nom = nomCompagnon(c), dits = gesteDit[genre] = (gesteDit[genre] || 0) + 1, teinte = TEINTE_FAMILLE[c.famille] || "#ffc83d";
  const texte = {guide: dits < 3 ? `Guide ${nom} avec ton doigt : attrape les étoiles !` : `Guide ${nom} !`, fronde: dits < 3 ? `Tire ${nom} en arrière, vise l'Ombre et lâche !` : `Tire et lâche ${nom} !`,
    charge: `Touche ${nom} vite, vite, pour charger l'énergie !`, saute: `Touche l'écran quand le cercle devient vert !`}[genre];
  return new Promise(fin => {
    const s = s0.moi, r = RATIO, base = {...s0.base.moi}, vers = s0.base.lui, H = s.displayHeight, HL = s0.lui.displayHeight, bulle = $("bulleCombat");
    const A = {x: base.x / r, y: (base.y - H * .5) / r}, B = {x: vers.x / r, y: (vers.y - HL * .5) / r}, T = Math.max(H, HL) / r, h = H / r, hl = HL / r;
    const toile = el("canvas", "geste-combat"); toile.setAttribute("aria-label", texte); toile.tabIndex = 0; document.body.append(toile); $("combat").classList.add("tient");
    const d = Math.min(2, devicePixelRatio || 1); toile.width = innerWidth * d; toile.height = innerHeight * d; const x = toile.getContext("2d"); x.scale(d, d);
    bulle.textContent = affiche(texte); bulle.hidden = false; dire(texte);
    s0.occupe.moi = true; if (s.souffle) s.souffle.pause();
    const R = Math.max(petit ? 44 : 34, T * (petit ? .26 : .2)), limite = {guide: 7.5, fronde: 7.5, charge: 5.5, saute: petit ? 3 : 2.3}[genre];
    let t = 0, dernier = performance.now(), fini = false, doigt = null, depart = null, agi = false, p = {...A}, note = 0, elan = null, coups = 0, reste = [];
    const besoin = petit ? 6 : 9, grains = [];
    const gerbe = (px, py, n = 8, col = "#ffe27a") => { for (let i = 0; i < n; i++) { const a = Math.random() * 6.28, v = 40 + Math.random() * 150; grains.push({x: px, y: py, vx: Math.cos(a) * v, vy: Math.sin(a) * v, t: .55, col}); } };
    // le chemin des étoiles, à la manière de la famille
    const chemin = u => { const dx = B.x - A.x, dy = B.y - A.y, n = Math.hypot(dx, dy) || 1; if (c.famille === "cavalin") return u < .5 ? {x: A.x + dx * .1, y: A.y + dy * u * 2} : {x: A.x + dx * (.1 + .9 * (u - .5) * 2), y: B.y};
      const f = {matty: -Math.sin(Math.PI * u) * .3, plumix: Math.sin(2 * Math.PI * u) * .26, barli: -Math.abs(Math.sin(3 * Math.PI * u)) * .22, leiwchen: (Math.abs((u * 3 + .5) % 2 - 1) - .5) * .4}[c.famille] || Math.sin(3 * Math.PI * u) * .18; return {x: A.x + dx * u - dy / n * f * T, y: A.y + dy * u + dx / n * f * T}; };
    const etoiles = genre === "guide" ? Array.from({length: petit ? 3 : 5}, (_, i, n = petit ? 3 : 5) => ({...chemin((i + 1) / (n + 1)), pris: 0})) : [];
    const etoile = (cx, cy, q, a, col, plein = true) => { x.beginPath(); for (let i = 0; i < 10; i++) { const k = i % 2 ? q * .46 : q, z = a + i * Math.PI / 5 - Math.PI / 2; x.lineTo(cx + Math.cos(z) * k, cy + Math.sin(z) * k); } x.closePath(); if (plein) { x.fillStyle = col; x.fill(); } x.lineWidth = 3; x.lineJoin = "round"; x.strokeStyle = "#14304A"; x.stroke(); };
    const lueur = (cx, cy, q, col, al) => { const g = x.createRadialGradient(cx, cy, 0, cx, cy, q); g.addColorStop(0, col); g.addColorStop(1, "rgba(255,255,255,0)"); x.globalAlpha = al; x.fillStyle = g; x.fillRect(cx - q, cy - q, 2 * q, 2 * q); x.globalAlpha = 1; };
    const main = (cx, cy, appui) => { x.save(); x.translate(cx, cy); x.scale(appui ? .92 : 1, appui ? .92 : 1); x.fillStyle = "#fff"; x.strokeStyle = "#14304A"; x.lineWidth = 3; x.beginPath(); x.roundRect(-7, 0, 14, 34, 7); x.roundRect(-10, 22, 30, 24, 10); x.stroke(); x.fill(); x.restore(); };
    const finir = n => {
      if (fini) return; fini = true; note = n; removeEventListener("keydown", touche, true); document.removeEventListener("ecran", partir); toile.remove(); bulle.hidden = true; $("combat").classList.remove("tient");
      if (s.active) { s.pose3d = null; elan = genre === "guide" || genre === "fronde" ? n ? {x: s.x, y: s.y} : null : null; if (!elan) { s.setPosition(base.x, base.y).setAngle(0).setScale(s.base); if (s.souffle) s.souffle.resume(); } } s0.occupe.moi = false;
      fin({note: n, elan});
    };
    const partir = () => finir(0);
    const taper = () => {
      agi = true;
      if (genre === "charge") { coups++; ton([330 * Math.pow(2, coups / besoin)], .12, "triangle", .16); gerbe(A.x, A.y, 7, teinte); s.setScale(s.base * (1 + .22 * coups / besoin) * 1.06); if (coups >= besoin) setTimeout(() => finir(3), 220); }
      if (genre === "saute") { const v = t / limite; ton(v > .5 && v < .88 ? [660, 990] : [220], .12, "triangle", .16); finir(v > .5 && v < .88 ? 3 : 1); }
    };
    const ou = e => ({x: e.clientX, y: e.clientY});
    toile.addEventListener("pointerdown", e => { e.preventDefault(); if (e.isPrimary === false) return; try { toile.setPointerCapture(e.pointerId); } catch (_) { /* doigt déjà levé */ } doigt = ou(e); depart = {...doigt}; agi = true; s.pose3d = genre === "guide" ? "marche" : null; if (genre === "charge" || genre === "saute") taper(); });
    toile.addEventListener("pointermove", e => { if (doigt) doigt = ou(e); });
    const lever = () => { if (genre === "fronde" && doigt) lacher(); doigt = null; };
    toile.addEventListener("pointerup", lever); toile.addEventListener("pointercancel", () => { doigt = null; });
    const touche = e => { if (e.key !== " " && e.key !== "Enter" || e.repeat) return; e.preventDefault(); e.stopPropagation(); if (genre === "charge" || genre === "saute") taper(); else finir(2); };
    addEventListener("keydown", touche, true); document.addEventListener("ecran", partir); toile.focus({preventScroll: true});
    const MAX = Math.min(120, T * .8), portee = Math.hypot(B.x - A.x, B.y - A.y);
    const tir = () => { let dx = depart.x - doigt.x, dy = depart.y - doigt.y; const n = Math.hypot(dx, dy) || 1, q = Math.min(1, n / MAX); return {q, ux: dx / n, uy: dy / n, bx: A.x + dx / n * q * portee, by: A.y + dy / n * q * portee}; };
    const lacher = () => { const v = tir(); if (v.q < .25) { s.setPosition(base.x, base.y).setAngle(0).setScale(s.base); return; } const e = Math.hypot(v.bx - B.x, v.by - B.y) / hl; ton([392, 784], .16, "triangle", .16); finir(e < (petit ? .6 : .42) ? 3 : e < 1 ? 2 : 1); };
    const image = m => {
      if (fini) return; const dt = Math.min(.05, (m - dernier) / 1000); dernier = m; if (!s.active || S() !== s0) return finir(0); t += dt;
      if (t > limite && !(doigt && t < limite + 5)) return finir(genre === "guide" ? agi ? Math.max(1, Math.round(2 * reste.length / etoiles.length)) : 0 : genre === "charge" && coups ? 2 : genre === "saute" ? 0 : 0);
      x.clearRect(0, 0, innerWidth, innerHeight); const bat = 1 + Math.sin(t * 6) * .08;
      if (genre === "guide") {
        x.setLineDash([2, 13]); x.lineCap = "round"; x.lineWidth = 6; x.strokeStyle = "rgba(255,255,255,.85)"; x.beginPath(); for (let i = 0; i <= 40; i++) { const q = chemin(i / 40); x.lineTo(q.x, q.y); } x.stroke(); x.setLineDash([]);
        if (doigt) { const dx = doigt.x - p.x, dy = doigt.y - p.y, n = Math.hypot(dx, dy), v = Math.min(n, (620 + T * 2) * dt, n * 14 * dt); if (n > 1) { p.x += dx / n * v; p.y += dy / n * v; } s.setAngle(Math.max(-16, Math.min(16, dx * .3))); if (n > 8 && Math.random() < .5) grains.push({x: p.x, y: p.y + h * .3, vx: 0, vy: 30, t: .4, col: teinte}); }
        const pres = Math.max(0, Math.min(1, 1 - Math.hypot(p.x - B.x, p.y - B.y) / portee)); s.setPosition(p.x * r, (p.y + h * .5) * r).setScale(s.base * (1 - .16 * pres));
        for (const e of etoiles) { if (!e.pris && Math.hypot(e.x - p.x, e.y - p.y) < R) { e.pris = 1; reste.push(e); ton([523 * Math.pow(1.189, reste.length)], .14, "triangle", .16); gerbe(e.x, e.y, 10); } if (!e.pris) { lueur(e.x, e.y, 34, "#ffe27a", .7); etoile(e.x, e.y, 17 * bat, t * .8, "#FFD45C"); } }
        lueur(B.x, B.y, hl * .5 * bat, "#ffffff", .35);
        if (agi && Math.hypot(B.x - p.x, B.y - p.y) < Math.max(R, hl * .42)) return finir(reste.length === etoiles.length ? 3 : reste.length * 2 >= etoiles.length ? 2 : 1);
        if (!agi) { const u = t * .4 % 1, q = chemin(u); main(q.x, q.y, true); }
      } else if (genre === "fronde") {
        for (const [q, col] of [[.46, "rgba(255,255,255,.9)"], [.28, "#ff6b57"], [.1, "#ffd45c"]]) { x.beginPath(); x.arc(B.x, B.y, hl * q * bat, 0, 7); x.lineWidth = 5; x.strokeStyle = col; x.stroke(); }
        if (doigt) { const v = tir(); s.setPosition((A.x - v.ux * v.q * h * .42) * r, (A.y - v.uy * v.q * h * .3 + h * .5) * r).setAngle(v.ux * -10 * v.q).setScale(s.base * (1 + .1 * v.q), s.base * (1 - .12 * v.q));
          for (let i = 1; i <= 12; i++) { const u = i / 12, py = A.y + (v.by - A.y) * u - Math.sin(Math.PI * u) * T * .22; x.beginPath(); x.arc(A.x + (v.bx - A.x) * u, py, 3 + 4 * u, 0, 7); x.fillStyle = teinte; x.fill(); x.lineWidth = 2; x.strokeStyle = "#14304A"; x.stroke(); }
          etoile(v.bx, v.by, 16, t * 2, Math.hypot(v.bx - B.x, v.by - B.y) < hl * .42 ? "#7be08c" : "#fff"); }
        else { const u = Math.min(1, t * .7 % 1.5), n = portee || 1; main(A.x - (B.x - A.x) / n * u * h * .7, A.y - (B.y - A.y) / n * u * h * .5, u < 1); }
      } else if (genre === "charge") {
        const v = Math.min(1, coups / besoin); lueur(A.x, A.y, h * (.6 + .7 * v) * bat, teinte, .35 + .5 * v); x.lineCap = "round"; x.lineWidth = 14; x.strokeStyle = "rgba(20,48,74,.75)"; x.beginPath(); x.arc(A.x, A.y, h * .62, 0, 7); x.stroke(); x.lineWidth = 8; x.strokeStyle = "#FFD45C"; x.beginPath(); x.arc(A.x, A.y, h * .62, -Math.PI / 2, -Math.PI / 2 + v * 2 * Math.PI); if (v) x.stroke();
        s.setPosition(base.x + (Math.random() - .5) * 7 * v * r, base.y).setScale(s.base * (1 + .22 * v)); if (!agi) main(A.x, A.y + 6, t * 3 % 1 < .5);
      } else {
        const v = t / limite, bon = v > .5 && v < .88, q = h * (1.25 - .75 * v); lueur(A.x, A.y, h * .7, bon ? "#7be08c" : "#ffffff", .4); x.lineWidth = 10; x.strokeStyle = "#14304A"; x.beginPath(); x.arc(A.x, A.y, q, 0, 7); x.stroke(); x.lineWidth = 6; x.strokeStyle = bon ? "#4fd36a" : "#ff8a5c"; x.stroke(); if (bon) main(A.x, A.y, t * 6 % 1 < .5);
      }
      for (let i = grains.length - 1; i >= 0; i--) { const g = grains[i]; g.t -= dt; if (g.t <= 0) { grains.splice(i, 1); continue; } g.x += g.vx * dt; g.y += g.vy * dt; g.vy += 180 * dt; x.globalAlpha = Math.min(1, g.t * 3); x.fillStyle = g.col; x.beginPath(); x.arc(g.x, g.y, 4.5, 0, 7); x.fill(); } x.globalAlpha = 1;
      requestAnimationFrame(image);
    };
    requestAnimationFrame(image);
  });
}
