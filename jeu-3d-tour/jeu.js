/* Les secrets de la tour : on se promène, on remarque une chose étrange, on fait le geste, on trouve.
 * Le lieu en 3D est dans monde.js, les calculs et les textes dans secrets.js, le déroulé commun dans joueurs/secrets3d.js. Ici : les trois gestes et le dessin de la tour coupée. */
import { ouvrir, large, LIEUX, ARBRE, THREE } from './monde.js?v=2';
import { jouer } from '../joueurs/secrets3d.js?v=1';
const S = window.Secrets, V = (x, y, z) => new THREE.Vector3(x, y, z); let M = null;
const DESSINS = { ombre: '<path d="M10 40V8" stroke="#1d2340" stroke-width="5" stroke-linecap="round"/><path d="M10 40H42" stroke="#1d2340" stroke-width="5" stroke-linecap="round" opacity=".45"/><path d="M10 8L42 40" stroke="#1d2340" stroke-width="2.500" stroke-dasharray="3 4"/>', triangle: '<path d="M24 8L42 39H6z" fill="none" stroke="#1d2340" stroke-width="5" stroke-linejoin="round"/><circle cx="24" cy="8" r="4.500"/><circle cx="42" cy="39" r="4.500"/><circle cx="6" cy="39" r="4.500"/>', noms: '<path d="M8 32l26-14 4 8-26 14zM22 32l-4 11M25 30l6 12" fill="none" stroke="#1d2340" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"/><path d="M36 8v7M32.500 11.500h7" stroke="#1d2340" stroke-width="3" stroke-linecap="round"/>' };

/* ---------- le plan : la tour coupée, ses hauteurs, et les trois choses étranges ---------- */
function planche() {
  const y = m => 340 - m, g = [], d = []; for (let m = 0; m <= 276; m += 6) { g.push([90 - large(m), y(m)]); d.unshift([90 + large(m), y(m)]); } const P = l => l.map(p => p[0].toFixed(1) + ' ' + p[1].toFixed(1)).join('L');
  return `<svg viewBox="0 0 230 352" role="img" aria-label="La tour : 330 mètres ; trois étages à 57, 115 et 276 mètres"><path d="M${P(g)}L87 ${y(300)}L89 ${y(330)}H91L93 ${y(300)}L${P(d)}L127 340A37 37 0 0 0 53 340z" fill="#a98259"/><path d="M0 341H230" stroke="#5f8a3f" stroke-width="5"/>${[[57.63, 37], [115.73, 22], [276.13, 9]].map(([m, w], i) => `<path d="M${90 - w} ${y(m)}H${90 + w}" stroke="#5f4027" stroke-width="5"/><path d="M${94 + w} ${y(m)}H160" stroke="#1d2340" stroke-width="1" stroke-dasharray="3 3"/><text x="164" y="${y(m) + 5}" font-size="15" font-weight="700" fill="#1d2340">${Math.floor(m)} m</text>`).join('')}<path d="M95 ${y(330)}H160" stroke="#1d2340" stroke-width="1" stroke-dasharray="3 3"/><text x="164" y="${y(330) + 5}" font-size="15" font-weight="800" fill="#1d2340">330 m</text></svg>`;
}

function gestesDe(E) {
  const { $, calme, VITE, demander, reussir, aider, minute, etiquette, noter, son, note, ajuster, nb } = E;
  /* ---------- 1. l'ombre ---------- */
  const cote = d => { const p = V(-d.z, 0, d.x); return p.z < 0 ? p.negate() : p; }, vers = o => V(o.x, 0, o.z);
  function deruler(o, d, l, e, haut, fini) { let k = 0, der = 0; const j = E.jeton, pas = () => { if (j !== E.jeton) return; k = Math.min(1, k + (VITE ? .34 : calme ? 1 : .014)); const L = l * k * k * (3 - 2 * k); M.mesurer(o, d, L, e); etiquette($('etiq'), (l > 50 ? Math.round(L) : nb(Math.round(L * 10) / 10)) + '\u00a0m'); E.suivre = [[$('etiq'), o.clone().addScaledVector(d, L / 2)]].concat(haut ? [haut] : []); if (k * 12 - der > 1) { der = k * 12; note(420 + k * 380, 0, .06, .02); } if (k < 1) requestAnimationFrame(pas); else fini(); }; pas(); }
  const gestes = {
    ombre(n) {
      const B = LIEUX.ombre, zoom = (sol, l) => { const d = vers(sol), L = sol.ombre * l; return { c: B.clone().addScaledVector(d, L * .42).add(V(0, l * .42, 0)), d: cote(d).multiplyScalar(1).add(V(0, .38, 0)), l: Math.max(1, L * .72), h: l * .78 }; };
      const loin = sol => { const d = vers(sol), L = sol.ombre * S.HAUT; return { c: d.clone().multiplyScalar(L * .42).add(V(0, 118, 0)), d: cote(d).add(V(0, .42, 0)), l: Math.max(110, L * .62), h: 205, f: 42 }; };
      const etiqs = (l, o) => `<div class="mesures"><div>Le bâton<b>${nb(l).replace(/,(\d)$/, ',$10')}\u00a0m</b></div><div id="mOmbre">Son ombre<b>${o}</b></div></div>`;
      if (E.niv === 0) {
        let s = M.soleil(4.6); M.long(1); M.plan(zoom(s, 1)); demander('Fais tourner le soleil. Arrête-toi quand l’ombre est juste aussi longue que le bâton.'); const juste = S.heure(1);
        $('geste').innerHTML = `<div class="regle"><svg viewBox="0 0 40 40" width="38" height="38" aria-hidden="true"><circle cx="20" cy="20" r="9" fill="#f7b52c"/><path d="M20 3v5M20 32v5M3 20h5M32 20h5M8 8l3.500 3.500M28.500 28.500L32 32M32 8l-3.500 3.500M11.500 28.500L8 32" stroke="#f7b52c" stroke-width="3" stroke-linecap="round"/></svg><input id="heure" type="range" min="0" max="5" step="0.02" value="4.6" aria-label="L’heure de la journée"></div>${etiqs(1, '')}`;
        const i = $('heure'), m = $('mOmbre'), voir = () => { m.querySelector('b').textContent = s.ombre.toFixed(2).replace('.', ',') + '\u00a0m'; M.plan(zoom(s, 1)); }; voir(); ajuster();
        i.oninput = () => { s = M.soleil(+i.value); voir(); m.className = Math.abs(s.ombre - 1) < .035 ? 'egal' : ''; }; i.onchange = () => { if (Math.abs(s.ombre - 1) > .035 || E.etape) { if (!E.etape && ++E.rates === 3) aider(s.ombre > 1 ? 'L’ombre est trop longue. Fais monter le soleil : va vers la gauche.' : 'L’ombre est trop courte. Fais descendre le soleil : va vers la droite.'); return; } E.etape = 1; i.disabled = true; $('aide').hidden = true; s = M.soleil(juste); voir(); m.className = 'egal'; son.bon(); demander('Voilà ! L’ombre est aussi longue que le bâton. Regardons celle de la tour.'); minute(() => { $('geste').innerHTML = ''; ajuster(); M.plan(loin(s)); minute(() => deruler(V(0, 0, 0), vers(s), S.HAUT, 5, [$('etiq2'), V(0, 345, 0)], () => { etiquette($('etiq2'), '? m'); demander(n.q, n); }), 1800); }, 2600); };
      } else if (E.niv === 1) {
        const s = M.soleil(S.heure(.5)); M.long(1); M.plan(zoom(s, 1)); $('geste').innerHTML = etiqs(1, '0,50\u00a0m'); const l = $('geste').firstChild; l.insertAdjacentHTML('beforeend', '<div>La tour<b>330\u00a0m</b></div><div>Son ombre<b>?</b></div>'); minute(() => { M.plan(loin(s)); etiquette($('etiq2'), '330 m'); E.suivre = [[$('etiq2'), V(0, 345, 0)]]; }, 3800);
        demander(n.q, Object.assign({}, n, { apres: () => { M.plan(loin(s)); $('question').textContent = 'Vérifions avec le ruban…'; ajuster(); deruler(V(0, 0, 0), vers(s), 165, 5, [$('etiq2'), V(0, 345, 0)], () => minute(reussir, 900)); } }));
      } else {
        const s = M.soleil(S.heure(.8)), d = vers(s); M.long(1.5); M.plan(zoom(s, 1.5)); $('geste').innerHTML = etiqs(1.5, '1,20\u00a0m'); $('geste').firstChild.insertAdjacentHTML('beforeend', '<div>Le sapin<b>?</b></div><div>Son ombre<b>9,60\u00a0m</b></div>');
        minute(() => { M.plan({ c: ARBRE.clone().addScaledVector(d, 2.6).add(V(0, 5.2, 0)), d: cote(d).add(V(0, .3, 0)), l: 8.5, h: 7.4 }); minute(() => deruler(ARBRE.clone(), d, 9.6, .22, null, () => {}), 900); }, 3600); demander(n.q, n);
      }
    },
    /* ---------- 2. les triangles ---------- */
    triangle(n) {
      const F = S.CHARPENTES[n.forme], larg = Math.max(...F.n.map(p => Math.abs(p[0]))), pas = larg > 2 ? 78 : 118, P = F.n.map(p => ({ x: p[0] * pas, y: p[1] * pas })), Z = F.n.map(p => ({ x: p[0] * pas, y: p[1] * pas })), bas = Math.max(...P.map(p => p.y)); let mien = [], pris = -1, essais = 0; M.long(1); M.soleil(2.2);
      M.plan({ c: LIEUX.triangle.clone().add(V(0, .9, 0)), d: V(.5, .22, 1), l: 1.7, h: 1.5 }); const L = larg * pas + 70;
      $('geste').innerHTML = `<svg id="cadre" viewBox="${-L} ${-bas - 50} ${L * 2} ${bas * 2 + 100}" role="group" aria-label="Le cadre à réparer"></svg><button type="button" id="pousser" class="gros">Pousser</button>`; const svg = $('cadre');
      const toutes = () => F.b.concat(mien), seg = (a, b, c, k) => `<path class="${c}" ${k !== undefined ? `data-b="${k}"` : ''} d="M${P[a].x.toFixed(1)} ${P[a].y.toFixed(1)}L${P[b].x.toFixed(1)} ${P[b].y.toFixed(1)}"/>`; let montre = null;
      const dessiner = () => { svg.innerHTML = `<path d="M${-L} ${bas + 14}H${L}" stroke="#7da05a" stroke-width="18"/>` + F.b.map(b => seg(b[0], b[1], 'b')).join('') + (montre ? seg(montre[0], montre[1], 'aide') : '') + mien.map((b, k) => seg(b[0], b[1], 'b mien', k)).join('') + P.map((p, i) => `<circle class="n ${i === pris ? 'pris' : ''}" cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="15"/><circle class="zone" data-i="${i}" cx="${p.x.toFixed(1)}" cy="${p.y.toFixed(1)}" r="44" ${occupe ? '' : `tabindex="0" role="button" aria-label="Boulon ${i + 1}"`}/>`).join(''); };
      let occupe = false; dessiner(); demander(n.q);
      const toucher = e => { if (occupe || E.etape) return; const z = e.target.closest('[data-i]'), b = e.target.closest('[data-b]'); if (z) { const i = +z.dataset.i; montre = null; if (pris < 0) pris = i; else if (pris === i) pris = -1; else { const a = pris; pris = -1; const k = mien.findIndex(m => m.includes(a) && m.includes(i)); if (k >= 0) mien.splice(k, 1); else if (!F.b.some(m => m.includes(a) && m.includes(i))) mien.push([a, i]); son.fer(); } dessiner(); } else if (b) { mien.splice(+b.dataset.b, 1); son.touche(); dessiner(); } };
      svg.onclick = toucher; svg.onkeydown = e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); const z = e.target.closest('[data-i]'); if (z) { const i = z.dataset.i; toucher(e); const f = svg.querySelector(`[data-i="${i}"]`); if (f) f.focus(); } } };
      $('pousser').onclick = () => {
        if (occupe || E.etape) return; occupe = true; pris = -1; montre = null; $('aide').hidden = true; $('pousser').disabled = true; son.craque(); const B = toutes(), long = B.map(b => Math.hypot(Z[b[0]].x - Z[b[1]].x, Z[b[0]].y - Z[b[1]].y)), tient = S.tient(F.n, B), W = P.map(p => ({ x: p.x, y: p.y })), j = E.jeton; let t = 0;
        // chaque barre garde sa longueur ; on pousse de côté, et tout ce qui peut plier plie
        const bout = () => { if (j !== E.jeton) return; for (let r = 0; r < (VITE ? 12 : 1); r++) { t++; P.forEach((p, i) => { if (F.sol.includes(i)) return; const vx = (p.x - W[i].x) * .9, vy = (p.y - W[i].y) * .9; W[i].x = p.x; W[i].y = p.y; p.x += vx + (t < 34 ? .3 : 0); p.y += vy + .16; }); for (let k = 0; k < 60; k++) B.forEach((b, q) => { const p = P[b[0]], u = P[b[1]], dx = u.x - p.x, dy = u.y - p.y, d = Math.hypot(dx, dy) || 1, f = (d - long[q]) / d, fp = F.sol.includes(b[0]) ? 0 : 1, fu = F.sol.includes(b[1]) ? 0 : 1, s = fp + fu; if (!s) return; p.x += dx * f * fp / s; p.y += dy * f * fp / s; u.x -= dx * f * fu / s; u.y -= dy * f * fu / s; }); P.forEach(p => { if (p.y > bas) p.y = bas; }); } dessiner(); if (t < 75) requestAnimationFrame(bout); else juger(tient); }; bout(); };
      const ranger = () => { P.forEach((p, i) => { p.x = Z[i].x; p.y = Z[i].y; }); occupe = false; $('pousser').disabled = false; dessiner(); };
      const juger = tient => { if (!tient) { son.non(); if (mien.length) { if (!essais) noter(false); essais++; } const t = !mien.length ? 'Il se tord ! Ajoute une barre : touche un boulon, puis un autre.' : essais > 1 ? n.aide : 'Il se tord encore. Où sont les formes qui ne sont pas des triangles ?'; minute(() => { ranger(); if (essais > 1) { const faux = F.n.map((a, i) => F.n.map((b, k) => [i, k])).flat().find(([a, b]) => a < b && !toutes().some(m => m.includes(a) && m.includes(b)) && S.rang(F.n, toutes().concat([[a, b]])) > S.rang(F.n, toutes())); if (faux) { montre = faux; dessiner(); } } aider(t); }, 700); return; }
        ranger(); if (mien.length > F.faut) { aider('Ça tient ! Mais une barre ne sert à rien. Touche-la pour l’enlever, puis pousse encore.'); return; } if (!essais) noter(true); E.etape = 1; M.heros.mine('joie', 2); if (n.puis) { son.bon(); $('pousser').hidden = true; svg.classList.add('mince'); demander('Il tient ! ' + n.puis.q, n.puis); } else { $('question').textContent = 'Il ne bouge plus !'; son.fer(); minute(reussir, 900); } };
    },
    /* ---------- 3. les noms ---------- */
    noms(n) {
      M.long(1); M.soleil(2.2); M.viser(E.niv ? 0 : -29); M.plan({ type: 'lunette' }); $('geste').innerHTML = E.niv === 2 ? '' : '<p id="nomLu">Glisse sur les noms pour les lire.</p>'; comptes = []; demander(n.q, n);
    } };
  let comptes = [];
  lireNom = function (i) { if (!E.secret || E.secret.id !== 'noms' || i < 0 || i > 17 || !$('nomLu')) return; const k = comptes.indexOf(i); if (k < 0) { comptes.push(i); note(480 + comptes.length * 24, 0, .1, .04); M.marquer(i, true); } const e = $('nomLu'); e.innerHTML = '<b></b> <span></span>'; e.firstChild.textContent = comptes.length + ' · ' + S.NOMS.champ[i]; e.lastChild.textContent = S.QUI[i]; ajuster(); }
  return gestes;
}
let lireNom = null;
jouer({ cle: 'tour-secrets-v1', S, dessins: DESSINS, planche, ouvrir, vue: { c: V(0, 150, 0), d: V(.35, .12, 1), l: 95, h: 185, f: 45 }, gestes: gestesDe, pret: m => { M = m; }, nom: i => lireNom(i),
  nettoyer: () => { M.mesurer(V(0, 0, 0), V(1, 0, 0), 0, 1); M.marquer(null); }, repos: () => { M.long(1); M.soleil(2.2); },
  mots: { plan: 'Le plan du jardin', retour: 'Retour au jardin', revoila: 'Te revoilà ! Le jardin est à toi.', sans: 'La tour ne peut pas se dessiner ici : cet appareil n’affiche pas la 3D, ou le réseau est coupé.' } });
