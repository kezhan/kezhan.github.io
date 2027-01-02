/* The thread on the globe (GR48): « where is it ? ». The child pulls a thread from the town where they are to the place they look for ; its length is the distance, its slant is the direction. Then one checks, the true thread is laid, and one goes there.
 * Loaded only when it is opened (jeu.js, ouvrirFil). fil(o) → { ouvrir(id, retour), prendre(x, y): a finger on the handle?, bouger(x, y), lacher(), toucher(x, y): a tap lays the end there, touche(key), dessus(g): drawn over the globe, quitter(), etat }
 * o: what jeu.js lends: S, D, LIEUX, MAISONS, el, puce, rang, montrer, dire, lien, aller, demander, nombre, tr, ecart, Son, SES, lire, garder.
 * The thread follows the great circle, the shortest way on a ball. The distances are computed here (radius 6 371 km), never written by hand ; an airliner flies at about 900 km/h (outils-jeux/sources.md). */
const { PI, min, max, abs, hypot, round, floor, sin, cos, asin, acos, atan2, log10 } = Math, RD = PI / 180, RT = 6371, TOUR = 40000;
export const km = (a, b) => 2 * RT * asin(Math.sqrt(sin((b.lat - a.lat) * RD / 2) ** 2 + cos(a.lat * RD) * cos(b.lat * RD) * sin((b.lon - a.lon) * RD / 2) ** 2));
/** The direction in which one leaves a for b, in degrees from the north, clockwise. */
export const cap = (a, b) => (atan2(sin((b.lon - a.lon) * RD) * cos(b.lat * RD), cos(a.lat * RD) * sin(b.lat * RD) - sin(a.lat * RD) * cos(b.lat * RD) * cos((b.lon - a.lon) * RD)) / RD + 360) % 360;
export const VERS = ['vers le nord', 'vers le nord-est', 'vers l’est', 'vers le sud-est', 'vers le sud', 'vers le sud-ouest', 'vers l’ouest', 'vers le nord-ouest'], rose = c => VERS[round(c / 45) % 8];
const v3 = p => [cos(p.lat * RD) * sin(p.lon * RD), sin(p.lat * RD), cos(p.lat * RD) * cos(p.lon * RD)], deg = v => ({ lat: asin(max(-1, min(1, v[1]))) / RD, lon: atan2(v[0], v[2]) / RD });
/** A point of the great circle from a to b, t from 0 to 1. */
export function sur(a, b, t) { const p = v3(a), q = v3(b), w = acos(max(-1, min(1, p[0] * q[0] + p[1] * q[1] + p[2] * q[2]))); if (w < 1e-6) return { lat: a.lat, lon: a.lon }; const s = sin(w), i = sin((1 - t) * w) / s, j = sin(t * w) / s; return deg(p.map((n, k) => n * i + q[k] * j)); }
// how far one may be from the place, for the four levels (part of the distance)
const MARGE = [.3, .2, .13, .09], arrondi = d => d < 100 ? round(d) : d < 1000 ? round(d / 10) * 10 : round(d / 100) * 100;

export function fil(o) {
  const { S, D, LIEUX, MAISONS, el, puce, rang, montrer, dire, lien, aller, demander, nombre, tr, ecart, Son } = o, $ = i => document.getElementById(i);
  const lieu = id => MAISONS[id] ? LIEUX.find(p => p.id === id) || { id, ...MAISONS[id] } : LIEUX.find(p => p.id === id);
  let de = null, but = null, bout = null, phase = '', essais = 0, aide = false, tenu = null, part = 0, t0 = 0, indice = '', voyage = { l: [], km: 0 }, retour = null, derniere = 0, pays = '', ecrit = null, juste = false, maison = null;
  // every sentence is finished in French, figures included: the language module translates it whole, on the page and aloud
  // how much the thread bends on a flat map, as a part of its length there
  const plie = () => { const m = sur(de, but, .5), x = lo => ecart(m.lon, lo), p = [x(de.lon), de.lat], q = [x(but.lon), but.lat], l = hypot(q[0] - p[0], q[1] - p[1]) || 1; return abs((q[0] - p[0]) * (p[1] - m.lat) - p[0] * (q[1] - p[1])) / l / l; };
  const garde = () => o.garder(o.SES, 'zoom-fil', { de: de.id, but: but.id, phase, juste, maison: maison.id, voyage }), loin = () => km(de, but), marge = () => max(loin() * MARGE[S.niveau], 28 * D.mpp() / 1000);
  // the next place: never the same spot, never twice in a journey ; near, then far, then near
  function choisir() {
    const vus = new Set([de.id, ...voyage.l]), base = LIEUX.filter(p => !vus.has(p.id) && km(de, p) > 60 && (S.niveau > 0 || !p.sorte)), l = base.length ? base : LIEUX.filter(p => km(de, p) > 60); if (!voyage.l.length && de.id === 'paris' && !vus.has('luxembourg')) return lieu('luxembourg'); if (!voyage.l.length && de.id === 'luxembourg') return lieu('paris');
    const proche = voyage.l.length % 2 === 1 && S.niveau > 0, r = l.filter(p => (km(de, p) < 2600) === proche), q = r.length ? r : l; return q[floor(Math.random() * q.length)];
  }
  // from how high one looks: a whole Europe for a neighbour, the whole ball for the rest
  const hauteur = d => d < 2600 ? max(6.02, min(6.62, log10(d * 1000 * 3.4))) : 7.21;
  function ouvrir(id, r) {
    retour = r; S.dessus = dessus; const m = o.lire(o.SES, 'zoom-fil'); if (m && m.voyage && Array.isArray(m.voyage.l) && lieu(m.de)) { voyage = { l: m.voyage.l.filter(lieu), km: +m.voyage.km || 0 }; de = lieu(m.de); } maison = lieu(m && !o.depuis && m.maison) || lieu(o.depuis) || lieu(S.de); S.chez = maison.pays; if (!de) de = maison;
    if (id && id !== true && lieu(id)) { de = maison; if (km(de, lieu(id)) < 1) de = lieu(de.id === 'paris' ? 'luxembourg' : 'paris'); return lancer(lieu(id)); }
    if (id === true && m && m.phase === 'vu' && lieu(m.but)) { but = lieu(m.but); part = 1; phase = 'vu'; juste = !!m.juste; S.tus = [de.nom, but.nom, but.pays]; bout = but; return carteVu(); }      // back from the game: the thread is still there
    lancer(choisir());
  }
  function lancer(p) { but = p; phase = 'tirer'; S.tus = [de.nom]; essais = 0; aide = S.niveau < 1; indice = ''; pays = ''; bout = null; S.touche = ''; S.sansNoms = S.niveau > 1; const d = loin(), c = hauteur(d); aller(c, [max(-55, min(60, de.lat - (c > 7 ? 14 : 0))), S.lon + ecart(S.lon, de.lon)]); consigne(true); demander(); garde(); }
  const tete = p => { const d = el('div', 'but'), im = new Image(), t = el('div'); im.alt = ''; im.src = '../' + (p.image || 'jeux/apercus/' + p.jeu + '.jpg'); const s = el('small'); if (p.lieu) s.append(el('span', '', p.lieu), ', '); s.append(el('span', '', p.pays)); t.append(el('b', '', p.nom), s); d.append(im, t); return d; };
  const mesure = () => { const d = arrondi(km(de, bout)); return nombre(d) + ' km, ' + rose(cap(de, bout)); };
  function consigne(parle) {
    const t = ['Ça brille ! Tire le fil jusque-là.', 'Tire le fil rouge jusque-là. Puis dis : c’est\u00a0là !', 'Où est-ce ? Tends le fil : sa longueur donne la distance.', 'Où est-ce ? Tends le fil sur la boule : il suit le chemin le plus court.'][S.niveau], m = el('p', 'mesure'); ecrit = m; m.hidden = !bout;
    montrer('Un fil sur la Terre', tete(but), indice ? el('p', 'non', indice) : el('p', '', t), m, rang(bout ? puce('lieux', 'C’est là !', verifier, 'or') : null, aide ? null : puce('question', 'Un indice', () => { aide = true; tourner(); consigne(); demander(); }), puce('autre', 'Un autre', () => lancer(choisir()), 'court'))); montrerMesure(); if (parle) dire(but.nom + '. ' + (but.pays === but.nom ? '' : but.pays + '. ') + (indice || t));
  }
  function montrerMesure() { if (!ecrit || !bout) return; ecrit.hidden = false; ecrit.textContent = S.niveau ? mesure() + (pays && S.niveau < 2 ? ' · ' + pays : '') : pays; ecrit.hidden = !ecrit.textContent; }
  // the clue: the ball turns until the place is in view
  function tourner() { const m = sur(de, but, .5), d = loin(); aller(vue(d), [m.lat, S.lon + ecart(S.lon, m.lon)]); }
  const vue = d => { const a = d / RT; return a > 1.5 ? 7.21 : max(5.9, min(7.21, log10(2 * RT * 1000 * sin(a / 2) * 1.9))); };
  function verifier() {
    if (!bout || phase !== 'tirer') return; const e = km(bout, but); if (e <= marge()) return tendre(true); essais++;
    Son.bruit('non'); if (window.Joueurs && Joueurs.resultat) try { Joueurs.resultat(false); } catch (x) { /* no player */ }
    if (essais > 1) return tendre(false); const r = e / loin(); indice = (r < .4 ? 'Presque ! Va encore un peu {x}.' : 'Pas encore. Va {x}.').replace('{x}', rose(cap(bout, but))); aide = S.niveau < 2 || aide; if (D.ecran(but.lat, but.lon)[2] < .2) tourner(); consigne(); dire(indice); demander();
  }
  // the true thread: it runs from the town to the place, and the view follows
  function tendre(ok) {
    juste = ok; phase = 'vu'; S.sansNoms = false; S.tus = [de.nom, but.nom, but.pays]; S.touche = ''; const d = loin(), m = sur(de, but, .5); part = 0; t0 = performance.now(); Son.bruit(ok ? 'juste' : 'tic'); if (ok && !essais && window.Joueurs && Joueurs.resultat) try { Joueurs.resultat(true); } catch (x) { /* no player */ }
    voyage.l.push(but.id); voyage.km += d; aller(vue(d), [m.lat, S.lon + ecart(S.lon, m.lon)]); carteVu(true); garde(); demander();
  }
  const avion = d => { const h = d / 900; return S.niveau < 1 ? (h < 2 ? 'En avion, c’est tout près.' : h < 6 ? 'En avion, c’est déjà loin.' : 'En avion, c’est très, très loin.') : h < .95 ? 'Un avion y va en {n} minutes environ.'.replace('{n}', round(h * 12) * 5) : (round(h) > 1 ? 'Un avion y va en {n} heures environ.' : 'Un avion y va en {n} heure environ.').replace('{n}', round(h)); };
  function carteVu(parle) {
    const d = loin(), n = nombre(arrondi(d)) + ' km', c = rose(cap(de, but)), t1 = juste ? 'C’est bien là !' : 'C’était ici.', t2 = avion(d), t3 = S.niveau ? but.phrase : but.court, tour = voyage.km >= TOUR, v = el('div', 'tour'), j = el('i');
    j.style.width = min(100, voyage.km / TOUR * 100) + '%'; v.append(j); const total = (tour ? 'Tes fils mis bout à bout : {n} km. Ils feraient le tour de la Terre !' : 'Tes fils mis bout à bout : {n} km. Le tour de la Terre : 40 000 km.').replace('{n}', nombre(arrondi(voyage.km))), q = el('div', 'plat');
    const plat = d > 4000 && plie() > .09 && S.niveau > 0 ? puce('plat', 'Sur une carte plate', e => { aplatir(q); e.currentTarget.remove(); }) : null;
    montrer(but.nom, el('p', juste ? 'oui' : 'mot', t1), el('p', 'mesure', n + ', ' + c), el('p', '', t2), lien(but.url + (but.jeu === 'jeu-ville' && /ville=/.test(but.url) ? '&venu=' + de.id : ''), but.jeu === 'jeu-ville' ? 'Se promener dans la ville' : 'On y va !', true), q, rang(puce('suite', 'Repartir d’ici', () => { de = but; lancer(choisir()); }, 'or'), plat, km(de, maison) < 1 ? null : puce('ville', 'Repartir de {x}'.replace('{x}', maison.nom), () => { de = maison; lancer(choisir()); }, 'court')), el('p', '', t3), voyage.l.length > 1 ? el('small', '', total) : null, voyage.l.length > 1 ? v : null);
    if (parle) dire([t1, n + ', ' + c + '.', t2, t3].join(' ')); else demander();
  }
  // the same thread on a flat map: it looks bent
  function aplatir(q) {
    const c = el('canvas'), t = 'Le même fil, sur une carte plate. Il a l’air courbé ! C’est la carte qui trompe : on ne peut pas aplatir une boule sans la déformer.', L = min(560, q.clientWidth || 320), k = min(2, devicePixelRatio || 1), H = round(L * .46); c.width = L * k; c.height = H * k; c.style.aspectRatio = L + '/' + H; c.setAttribute('role', 'img'); c.setAttribute('aria-label', t); q.append(c, el('p', '', t)); const g = c.getContext('2d'); g.scale(k, k);
    const m0 = sur(de, but, .5).lon, X = lo => L / 2 + ecart(m0, lo) / 360 * L, Y = la => (84 - la) / 144 * H; g.fillStyle = '#8fc4df'; g.fillRect(0, 0, L, H); g.fillStyle = '#f1e6c8';
    D.pays.forEach(p => p.brut.forEach(l => { let x = 0, y = 0, xa = 0, dx = 0; g.beginPath(); for (let i = 0; i < l.length; i += 2) { x += l[i]; y += l[i + 1]; let a = X(x / 1000); if (i && abs(a + dx - xa) > L / 2) dx += a + dx > xa ? -L : L; xa = a + dx; i ? g.lineTo(xa, Y(y / 1000)) : g.moveTo(xa, Y(y / 1000)); } g.closePath(); g.fill(); [-L, L].forEach(s => { if (dx) { g.save(); g.translate(s, 0); g.fill(); g.restore(); } }); }));
    const pts = Array.from({ length: 81 }, (z, i) => sur(de, but, i / 80)).map(p => [X(p.lon), Y(p.lat)]); [['#fff8ec', 6], ['#e2543b', 3.4]].forEach(([s, w]) => { g.strokeStyle = s; g.lineWidth = w; g.lineJoin = g.lineCap = 'round'; g.beginPath(); pts.forEach((p, i) => i && abs(p[0] - pts[i - 1][0]) < L / 2 ? g.lineTo(...p) : g.moveTo(...p)); g.stroke(); }); [pts[0], pts[80]].forEach(p => { g.beginPath(); g.arc(p[0], p[1], 5.5, 0, 7); g.fillStyle = '#f6c85f'; g.fill(); g.lineWidth = 2.4; g.strokeStyle = '#1d2340'; g.stroke(); }); dire(t);
  }

  // ---------- drawn over the ball
  function ligne(g, a, b, t, c, l, tirets) { g.save(); g.lineJoin = g.lineCap = 'round'; [[c === '#fff8ec' ? 'rgba(29,35,64,.5)' : '#5c1710', l + 2.6, []], [c, l, tirets || []]].forEach(([s, w, d]) => { g.strokeStyle = s; g.lineWidth = w; g.setLineDash(d); g.beginPath(); let av = false; for (let i = 0; i <= 96; i++) { const p = sur(a, b, t * i / 96), [x, y, z] = D.ecran(p.lat, p.lon); if (z < .01) { av = false; continue; } av ? g.lineTo(x, y) : g.moveTo(x, y); av = true; } g.stroke(); }); g.restore(); }
  function clou(g, p, c, r) { const [x, y, z] = D.ecran(p.lat, p.lon); if (z < .02) return null; g.beginPath(); g.arc(x, y, r, 0, 7); g.fillStyle = c; g.fill(); g.lineWidth = 3; g.strokeStyle = '#1d2340'; g.stroke(); return [x, y]; }
  function etiquette(g, p, t, bas) { const [x, y, z] = D.ecran(p.lat, p.lon); if (z < .05) return; g.font = '800 17px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.textBaseline = 'middle'; const w = g.measureText(t).width + 20, Z = S.zone, h = 28, cx = max(w / 2 + 4, min(innerWidth - w / 2 - 4, x)), cy = bas ? y + 30 : y - 30; if (cy < Z[1] - 30 || cy > Z[1] + Z[3] + 40) return; g.beginPath(); if (g.roundRect) g.roundRect(cx - w / 2, cy - h / 2, w, h, 14); else g.rect(cx - w / 2, cy - h / 2, w, h); g.fillStyle = '#fff8ec'; g.fill(); g.lineWidth = 2.4; g.strokeStyle = '#1d2340'; g.stroke(); g.fillStyle = '#1d2340'; g.fillText(t, cx, cy + 1); }
  // where the end of the thread hangs before one pulls it: beside the town
  const pendu = () => { const [x, y] = D.ecran(de.lat, de.lon); return [x + 26, y + 8]; }, poignee = () => { if (!bout) { const p = pendu(); return [p[0], p[1], p[0], p[1] + 44, true]; } const [x, y, z] = D.ecran(bout.lat, bout.lon); return [x, y, x, y + 44, z > .02]; };
  function dessus(g) {
    if (!de || !but) return; const t = performance.now(), calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
    if (phase === 'vu') {
      if (part < 1) { part = calme ? 1 : min(1, (t - t0) / 1900); demander(); } const e = part * part * (3 - 2 * part); voyage.l.length > 1 && voyage.l.slice(0, -1).forEach((id, i) => { const a = (i ? lieu(voyage.l[i - 1]) : maison), b = lieu(id); if (a && b && km(a, b) > 1) ligne(g, a, b, 1, '#f6c85f', 2); }); if (bout && km(bout, but) > 1) ligne(g, de, bout, 1, '#fff8ec', 2.4, [2, 9]); ligne(g, de, but, e, '#e2543b', 5); clou(g, de, '#fff8ec', 7); if (part >= 1) { clou(g, but, '#f6c85f', 9); etiquette(g, but, tr(but.lieu || but.nom)); etiquette(g, de, tr(de.lieu || de.nom), true); } return;
    }
    if (aide) { const [x, y, z] = D.ecran(but.lat, but.lon); if (z > .02) { const a = calme ? .6 : (t / 1100) % 1; [a, (a + .5) % 1].forEach(q => { g.beginPath(); g.arc(x, y, 8 + 26 * q, 0, 7); g.strokeStyle = 'rgba(255,216,80,' + (1 - q) + ')'; g.lineWidth = 5; g.stroke(); }); g.beginPath(); g.arc(x, y, 7, 0, 7); g.fillStyle = '#ffd850'; g.fill(); g.lineWidth = 2; g.strokeStyle = '#1d2340'; g.stroke(); if (!calme && !document.hidden) setTimeout(demander, 40); } }
    const [x, y, hx, hy, v] = poignee(); if (bout) ligne(g, de, bout, 1, '#e2543b', 5); else { const [a, b] = D.ecran(de.lat, de.lon); [['#5c1710', 7.6], ['#e2543b', 5]].forEach(([c, l]) => { g.strokeStyle = c; g.lineWidth = l; g.lineCap = 'round'; g.beginPath(); g.moveTo(a, b); g.quadraticCurveTo(a + 18, b + 2, x, y); g.stroke(); }); }
    clou(g, de, '#fff8ec', 8); etiquette(g, de, tr(de.lieu || de.nom)); if (!v) return;
    // the end: a point, and below it a handle, so that the finger hides nothing
    g.lineWidth = 3.4; g.strokeStyle = '#1d2340'; g.beginPath(); g.moveTo(x, y); g.lineTo(hx, hy - 18); g.stroke(); g.beginPath(); g.arc(x, y, 6, 0, 7); g.fillStyle = '#e2543b'; g.fill(); g.lineWidth = 2.6; g.stroke(); g.beginPath(); g.arc(hx, hy, tenu ? 24 : 21, 0, 7); g.fillStyle = '#f6c85f'; g.fill(); g.lineWidth = 3.4; g.stroke(); g.lineWidth = 3; g.beginPath(); [[-1, 0], [1, 0], [0, -1], [0, 1]].forEach(([a, b]) => { g.moveTo(hx + a * 5, hy + b * 5); g.lineTo(hx + a * 12, hy + b * 12); g.moveTo(hx + a * 12, hy + b * 12); g.lineTo(hx + a * 8 - b * 4, hy + b * 8 - a * 4); g.moveTo(hx + a * 12, hy + b * 12); g.lineTo(hx + a * 8 + b * 4, hy + b * 8 + a * 4); }); g.stroke();
  }

  // ---------- the finger
  function poser(x, y) {
    let s = D.sol(x, y); if (!s) { const Z = S.zone, cx = Z[0] + Z[2] / 2, cy = Z[1] + Z[3] / 2, r = hypot(x - cx, y - cy) || 1, R = D.rayon() * .97; s = D.sol(cx + (x - cx) / r * R, cy + (y - cy) / r * R); } if (!s) return; const neuf = !bout; bout = { lat: s[0], lon: s[1] };
    const t = performance.now(); if (S.niveau < 2 && t - derniere > 120) { derniere = t; const p = D.paysA(...D.ecran(bout.lat, bout.lon)); pays = p ? p.nom : ''; } if (neuf) consigne(); else montrerMesure(); demander();
  }
  // near the edge of the picture, the ball turns under the finger
  function rouler() {
    if (!tenu) return; const Z = S.zone, cx = Z[0] + Z[2] / 2, cy = Z[1] + Z[3] / 2, R = min(D.rayon(), min(Z[2], Z[3]) / 2), dx = (tenu.x - cx) / R, dy = (tenu.y - cy) / R, r = hypot(dx, dy), t = performance.now(), dt = min(.05, (t - tenu.t) / 1000); tenu.t = t;
    if (r > .72 && tenu.loin >= 6) { const v = min(1.2, (r - .72) * 4) * 70 * min(1, 10 ** S.u / 1.6e7) * dt; S.lat = max(-85, min(85, S.lat - dy / r * v)); S.lon = ecart(0, S.lon + dx / r * v / max(.3, cos(S.lat * RD))); poser(tenu.x, tenu.y); } requestAnimationFrame(rouler);
  }
  const API = {
    ouvrir, dessus, verifier,
    prendre(x, y) { if (phase !== 'tirer') return false; const [a, b, hx, hy, v] = poignee(); if (!v || min(hypot(x - hx, y - hy), hypot(x - a, y - b) + 6) > 40) return false; tenu = { x0: x, y0: y, loin: 0, pres: hypot(x - hx, y - hy) < 22, ex: a - x, ey: b - y, x: a, y: b, t: performance.now() }; Son.bruit('tic'); requestAnimationFrame(rouler); demander(); return true; },
    bouger(x, y) { if (!tenu) return; tenu.loin = max(tenu.loin, hypot(x - tenu.x0, y - tenu.y0)); if (tenu.loin < 6) return; tenu.x = x + tenu.ex; tenu.y = y + tenu.ey; poser(tenu.x, tenu.y); },
    lacher() { if (!tenu) return; const q = tenu; tenu = null; if (q.loin < 6) { if (!q.pres) API.toucher(q.x0, q.y0); return demander(); }      /* a tap beside the handle is a tap on the ball */ derniere = 0; if (bout) { poser(...D.ecran(bout.lat, bout.lon)); if (!S.niveau && km(bout, but) <= marge()) verifier(); } demander(); },
    toucher(x, y) { if (phase !== 'tirer' || !D.sol(x, y)) return; derniere = 0; poser(x, y); Son.bruit('tic'); if (!S.niveau && km(bout, but) <= marge()) verifier(); },
    touche(k) { if (phase !== 'tirer') return false; if (k === 'Enter') { verifier(); return true; } const d = { ArrowUp: [1, 0], ArrowDown: [-1, 0], ArrowLeft: [0, -1], ArrowRight: [0, 1] }[k]; if (!d) return false; const p = 14 * 180 / PI / D.rayon(), b = bout || de; derniere = 0; const la = max(-85, min(85, b.lat + d[0] * p)), lo = ecart(0, b.lon + d[1] * p / max(.2, cos(b.lat * RD))); bout = { lat: la, lon: lo }; const e = D.ecran(la, lo), Z = S.zone; if (e[2] < .35 || e[0] < Z[0] + 30 || e[0] > Z[0] + Z[2] - 30 || e[1] < Z[1] + 30 || e[1] > Z[1] + Z[3] - 60) { S.lat = la; S.lon = lo; } consigne(); demander(); return true; },
    niveau() { if (phase === 'tirer') { S.sansNoms = S.niveau > 1; aide = aide || S.niveau < 1; consigne(); } else carteVu(); demander(); },
    redire() { phase === 'tirer' ? consigne(true) : carteVu(true); },
    quitter(ailleurs) { S.dessus = S.tus = S.chez = null; S.sansNoms = false; S.touche = ''; tenu = null; phase = ''; try { o.SES.removeItem('zoom-fil'); } catch (e) { /* nothing */ } voyage = { l: [], km: 0 }; de = null; if (retour && !ailleurs) retour(); demander(); },
    get tenu() { return !!tenu; }, get etat() { return { phase, de: de && de.id, but: but && but.id, bout, essais, aide, part, juste, voyage, km: but && de ? loin() : 0, plie: but && de ? plie() : 0, poignee: phase === 'tirer' ? poignee() : null }; }
  };
  return API;
}
