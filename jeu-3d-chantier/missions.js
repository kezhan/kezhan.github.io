/* Le grand chantier : les règles des dix-huit missions.
 * Une mission est une fonction qui reçoit J (voir jeu.js), installe sa scène et rend :
 *   tic(dt)   : ce qui se passe à chaque instant
 *   guide()   : {cmd : le bouton à tenir, choix, ronds, fleche, aide} : ce qu'il faut faire maintenant
 *   toucher, glisser, lacher : le doigt sur la scène ; moteur() : le bruit du moteur, de 0 à 1 */
import { mel, borne, lisse, amorti, TAU } from './monde.js';
import { missions9 } from './missions9.js';
import { missions7 } from './missions7.js';
import { ENGINS } from './donnees.js';

/* un bloc de brique, de béton ou de bois, dans la matière commune (code : voir matieres.js) */
export const BRIQUE = 124, BETON = 122, BOIS = 120, CODES = {brique: BRIQUE, beton: BETON, bois: BOIS};
export function bloc(M, l, h, p, couleur, code = 95) {
  const T = M.T, g = new T.BoxGeometry(l, h, p), n = g.attributes.position.count, c = new T.Color(couleur), C = new Uint8Array(n * 4); for (let i = 0; i < n; i++) { C[i * 4] = c.r * 255; C[i * 4 + 1] = c.g * 255; C[i * 4 + 2] = c.b * 255; C[i * 4 + 3] = code; }
  g.setAttribute('color', new T.BufferAttribute(C, 4, true)); const m = new T.Mesh(g, M.mat); m.castShadow = m.receiveShadow = true; return m;
}

/* ---- la grue des 4 ans : gauche, droite, monter, descendre. La profondeur suit toute seule. ----
 * L : [{cle : morceau de l'école, faire : l'objet à porter, haut, ecart, yEl, de : {x, z, r}, vers : {x, y, z, r}, texte, dit}] */
function grueFacile(J, L, o) {
  const M = J.M, g = J.prendre('grue'); let i = -1, q = null, x = o.x0 ?? 5, y = o.y0 ?? 8, etat = 'chercher', charge = null, fant = null, cible = null, tPose = 0;
  const ysol = q => M.sol.hauteur(q.de.x, q.de.z), z = () => { const t = q ? lisse(0, 1, (q.de.x - x) / (q.de.x - q.vers.x)) : 0; return q ? mel(q.de.z, q.vers.z, t) : 0; };
  const sol = (a, porte) => { if (!porte) return Math.abs(a) < 7.6 ? q.obst + 0.5 : 0; return Math.abs(a - q.vers.x) <= 1 ? q.vers.y : Math.abs(a) < q.bord ? q.obst : ysol(q); };
  function suivant() {
    i++; q = L[i]; if (!q) { J.figer(true); J.apres(1.4, () => { J.figer(false); J.reussir(); }); etat = 'fini'; return; } etat = 'chercher'; charge = J.ajoute(q.faire()); charge.position.set(q.de.x, ysol(q), q.de.z); charge.rotation.y = q.de.r; q.bord = q.bord || 8.2;
    fant = J.ajoute(M.fantome(q.faire())); fant.position.set(q.vers.x, q.vers.y, q.vers.z); fant.rotation.y = q.vers.r; J.consigne(q.texte, q.dit, q.image); J.pips(i, L.length); cadre();
  }
  function cadre() { const c = o.cadre; if (J.debout) M.cadrer({x: q ? mel(x, q.vers.x, 0.35) : 0, y: c.y, z: 0, l: 15, h: c.h, az: c.az, el: c.el}); else M.cadrer({x: 1.6, y: c.y, z: 0, l: 26, h: c.h, az: c.az, el: c.el}); }
  J.commandes({x: ['à gauche', 'à droite'], y: ['descendre', 'monter']}); g.y = y; suivant(); g.versXZ(x, z()); 
  return {
    get piece() { return i; }, cadre,
    moteur: () => Math.max(Math.abs(J.cmd.x), Math.abs(J.cmd.y)) * 0.8,
    tic(dt) {
      if (etat === 'fini') return; const c = J.cmd, porte = etat === 'porter', bas = porte ? y - q.haut : y; if (J.debout) cadre();
      const nx = borne(x + c.x * 3.6 * dt, -8.5, 12); let bute = false;
      if (bas >= sol(nx, porte) - 0.04) x = nx; else if (Math.abs(c.x) > 0.2) { bute = true; if (porte) J.remarque('Ça cogne ! Il faut monter plus haut avant d’avancer.'); }
      let ny = borne(y + c.y * 2.7 * dt, 1, 11.3); const s = sol(x, porte) + (porte ? q.haut : 0);
      if (ny < s) { if (c.y < -0.2 && porte && !bute && Math.abs(x) < q.bord && Math.abs(x - q.vers.x) > 1) J.remarque(x > q.vers.x ? 'Pas ici ! Va encore un peu à gauche, sur la forme bleue.' : 'Pas ici ! Va un peu à droite, sur la forme bleue.'); ny = Math.max(s, Math.min(y, s)); }
      y = ny;
      if (etat === 'chercher') {
        const h = ysol(q) + q.haut; if (Math.abs(x - q.de.x) < 0.7) { y = Math.max(y, h); if (y <= h + 0.12) { x = q.de.x; etat = 'porter'; J.sons.clac(); J.bien('Accroché ! Maintenant, monte.'); g.prendre(charge, q.haut, q.ecart, q.yEl); } }
      } else if (etat === 'porter') {
        charge.rotation.y = mel(q.de.r, q.vers.r, lisse(0.1, 0.9, (q.de.x - x) / (q.de.x - q.vers.x))); const pr = Math.abs(x - q.vers.x) <= 1; if (pr && y - q.haut < q.obst) x = mel(x, q.vers.x, amorti(3, dt));
        if (pr && y - q.haut <= q.vers.y + 0.05) { g.lacher(); J.enleve(charge); J.enleve(fant); M.ecole[q.cle].visible = true; (q.aussi || []).forEach(k => { M.ecole[k].visible = true; }); J.sons.choc(); M.cam.secousse = 0.7; for (let k = -2; k < 3; k++) M.poussiere(q.vers.x + Math.cos(q.vers.r) * k * 2, q.vers.y + 0.2, q.vers.z - Math.sin(q.vers.r) * k * 2, 4, {taille: 1.2}); J.sons.compte(i + 1); J.progres(); J.pips(i + 1, L.length); etat = 'pose'; tPose = 0.9; x = q.vers.x; }
      } else if (etat === 'pose') { y = Math.min(y + dt * 2.5, 11); if ((tPose -= dt) < 0) suivant(); }
      if (q) g.versXZ(x, z()); g.y = y;
    },
    guide() {
      if (!q || etat === 'pose' || etat === 'fini') return null;
      if (etat === 'chercher') { const d = q.de.x - x, f = {x: q.de.x, y: q.haut + 0.6, z: q.de.z, e: 1.3}; return Math.abs(d) > 0.45 ? {cmd: y < sol(x + Math.sign(d) * 0.5) - 0.04 ? 'y+' : d > 0 ? 'x+' : 'x-', fleche: f, aide: 'Va au-dessus de ce qu’il faut soulever, puis descends le crochet.'} : {cmd: 'y-', fleche: f, aide: 'Descends le crochet pour accrocher.'}; }
      const d = q.vers.x - x, bas = y - q.haut, f = {x: q.vers.x, y: q.vers.y + (q.fl || 4), z: q.vers.z, e: 1.3};
      if (Math.abs(d) > 0.5 && !(Math.abs(d) <= 1 && bas < q.obst)) return bas < q.obst + 0.12 ? {cmd: 'y+', aide: 'Monte ! Il faut passer par-dessus.', fleche: f} : {cmd: d > 0 ? 'x+' : 'x-', fleche: f, aide: 'Va au-dessus de la forme bleue.'}; return {cmd: 'y-', fleche: f, aide: 'Descends doucement sur la forme bleue.'};
    }
  };
}

/* quel objet est sous le doigt ? d'abord le modèle lui-même, sinon le plus proche à l'écran */
export function sousLeDoigt(J, px, py, L) {
  const M = J.M, T = M.T, r = new T.Raycaster(), n = new T.Vector2(px / M.l * 2 - 1, 1 - py / M.h * 2); r.setFromCamera(n, M.camera); let mieux = null, d = 1e9;
  for (const q of L) { const h = r.intersectObject(q.o, true)[0]; if (h && h.distance < d) { d = h.distance; mieux = q; } } if (mieux) return mieux; for (const q of L) if (q.zone && r.intersectObject(q.zone, true)[0]) return q; d = 44;
  for (const q of L) { const c = M.cadreEcran(q.o), e = Math.hypot(Math.max(c.x0 - px, 0, px - c.x1), Math.max(c.y0 - py, 0, py - c.y1)); if (e < d && !q.gros) { d = e; mieux = q; } } return mieux;
}

const M4 = {
  /* ================================================================ 1. reconnaître les engins */
  engins(J) {
    const M = J.M, P = {}, ordre = ['pelleteuse', 'camion', 'grue', 'betonniere', 'rouleau'], place = () => { const D = J.debout, q = D ? {pelleteuse: [-4.6, -1.5, -0.45], camion: [4.2, 3.4, Math.PI + 0.35], betonniere: [-3.2, 8.4, -0.25], rouleau: [5.2, -3.6, Math.PI + 0.5], grue: [-1, -9.5, 0]} : {pelleteuse: [-9.6, 1.2, -0.45], camion: [-4.2, 7, -0.25], betonniere: [6.4, 6.6, Math.PI + 0.3], rouleau: [8.8, -0.6, Math.PI + 0.45], grue: [-1.2, -4.5, 0]};
      for (const n of ordre) { const o = P[n]; o.placer(q[n][0], q[n][1], q[n][2]); if (n === 'grue') { o.angle = -0.42; o.r = 9; o.y = 7; o.mettreLests(4); } } if (D) M.cadrer({x: 0, y: 4.4, z: 0, l: 15.5, h: 20, az: 0, el: 24}, true); else M.cadrer({x: 0, y: 5.2, z: 1, l: 28, h: 17, az: 0, el: 15}, true); };
    for (const n of ordre) P[n] = J.prendre(n); P.pelleteuse.tour = 0; P.pelleteuse.charge = 0; P.camion.charge = 0; P.camion.angle = 0; P.camion.glisse = 0; P.betonniere.verse = 0; P.betonniere.lacet = 0; P.betonniere.tour = 0.9; place();
    const Q = ordre.map(n => ({n, t: 'Touche ' + ENGINS[n].nom + ' !', image: n})).concat([{n: 'pelleteuse', t: 'Qui creuse la terre ?'}, {n: 'grue', t: 'Qui soulève ce qui est très lourd ?'}, {n: 'rouleau', t: 'Qui aplatit le sol ?'}]);
    let k = -1, joie = null, tj = 0, pause = 0; const mat = J.ajoute(new M.T.Mesh(new M.T.BoxGeometry(3, 14, 3))); mat.visible = false; mat.position.set(P.grue.x, 7, P.grue.z); mat.updateMatrixWorld(true);      // le mât est à claire-voie : toucher entre ses barreaux compte aussi
    const liste = ordre.map(n => ({n, o: P[n].g, gros: n === 'grue', zone: n === 'grue' ? mat : null}));
    function suite() { k++; if (k >= Q.length) { J.reussir(); return; } J.consigne(Q[k].t, Q[k].t, Q[k].image || 'ouvriere'); J.pips(k, Q.length); } suite();
    return {
      cadre() { place(); mat.position.set(P.grue.x, 7, P.grue.z); }, get attendu() { return Q[k] && Q[k].n; }, 
      toucher(px, py) {
        if (pause > 0 || !Q[k]) return; const v = sousLeDoigt(J, px, py, liste); if (!v) return; const e = ENGINS[v.n], b = ENGINS[Q[k].n];
        if (v.n !== Q[k].n) { J.erreur(k < 5 ? 'Ça, c’est ' + e.nom + '. ' + b.le + ' a ' + b.signe + '.' : 'Ça, c’est ' + e.nom + ' : ' + e.role + '. Cherche encore !'); return; }
        joie = v.n; tj = 0; pause = 2.3; J.sons.compte(k + 1); J.pips(k + 1, Q.length); J.bien('Oui ! ' + e.le + ' : ' + e.role + '.'); const p = P[v.n].g.position; M.confettis(p.x, 4, p.z + 1, 24); if (v.n === 'camion') J.sons.klaxon(); else J.sons.grince();
      },
      moteur: () => pause > 0 ? 0.6 : 0.05,
      tic(dt) {
        if (joie) { tj += dt; const s = Math.sin(Math.min(1, tj / 2.2) * Math.PI), p = P[joie]; if (joie === 'pelleteuse') { p.bras(4.4 + s * 0.6, 1.8 + s * 2.2, -0.9 + Math.sin(tj * 6) * 0.5 * s); p.tour = s * 0.35; } else if (joie === 'camion') p.angle = s * 0.7; else if (joie === 'betonniere') p.tour = 0.9 + s * 5; else if (joie === 'rouleau') { p.v = Math.cos(Math.min(1, tj / 2.2) * TAU) * (tj < 2.2 ? 1.4 : 0); p.rouler(dt); } else { p.angle = -0.42 + s * 0.3; p.y = 7 + s * 2; } if (tj > 2.2) { joie = null; if (p.v) p.v = 0; } }
        if (pause > 0 && (pause -= dt) <= 0) suite();
      },
      guide() { if (pause > 0 || !Q[k]) return null; const o = P[Q[k].n], p = o.g.position, h = {pelleteuse: 4.6, camion: 3.8, betonniere: 3.9, rouleau: 3.6, grue: 9}[Q[k].n]; return {toucheObjet: Q[k].n, fleche: {x: p.x, y: h, z: p.z + (Q[k].n === 'grue' ? 1.6 : 0), e: 1.5}, aide: ENGINS[Q[k].n].le + ' a ' + ENGINS[Q[k].n].signe + '.'}; },
      point(n) { const p = P[n].g.position; return M.ecran(new M.T.Vector3(p.x, n === 'grue' ? 6 : 1.3, p.z)); }
    };
  },

  /* ================================================================ 2. creuser, charger, vider */
  creuser(J) {
    const M = J.M, S = M.sol, p = J.prendre('pelleteuse'), c = J.prendre('camion'), R = 5.3, TAS = 0.746, CAM = -0.87, N = 4; p.placer(0, -5.5, -Math.PI / 2); c.placer(-5.2, -1.6, Math.PI); c.charge = 0; c.angle = 0; c.glisse = 0; c.vue = 0;
    let tour = 0, y = 3.4, n = 0, etat = 'libre', t = 0, vide = 0; p.tour = 0; p.charge = 0; const tas = {x: 3.6, z: -1.6}, axe = () => { const a = p.cap + tour; return {x: p.x + Math.cos(a) * R, z: p.z - Math.sin(a) * R}; };
    const grossir = () => S.modifier(tas.x - 3, tas.x + 3, tas.z - 3, tas.z + 3, (a, b, h, k) => { const d = Math.hypot(a - tas.x, b - tas.z) / 2.7; S.DUR[k] = 0; return Math.max(h, 1.75 * (1 - lisse(0.05, 1, d)) * (0.88 + 0.16 * Math.sin(a * 5 + b * 3) * Math.sin(b * 6 - a * 2))); }); grossir();
    const cadre = () => M.cadrer(J.debout ? {x: -0.6, y: 1.6, z: -2.2, l: 13.5, h: 12, az: 8, el: 30} : {x: -0.7, y: 1.6, z: -2, l: 16, h: 8.6, az: 8, el: 25}); cadre(); J.prendre('ouvriere').placer(-9.6, 2.6, 0.5, 'salue');
    J.commandes({x: ['à gauche', 'à droite'], y: ['descendre', 'monter'], action: {t: 'Vider', f: vider}}); J.consigne('Prends la terre et charge le camion !', 'Prends la terre avec le godet, et charge le camion !', 'pelleteuse'); J.pips(0, N);
    const surCamion = () => Math.abs(tour - CAM) < 0.3;
    function vider() {
      if (etat !== 'libre') return; if (!p.charge) { J.remarque('Le godet est vide. Va d’abord prendre de la terre dans le tas.'); return; } etat = 'vide'; t = 0; J.sons.verse(); const q = axe();
      if (surCamion() && y > 3.5) { n++; J.apres(0.45, () => { c.charge = n / N; J.pips(n, N); J.sons.compte(n); J.progres(); if (n < N) J.bien(['', 'Un godet ! Encore !', 'Deux godets ! Encore !', 'Trois godets ! Encore un !'][n]); }); } else { J.apres(0.5, () => { S.verser(q.x, q.z, 1.3, 0.6); M.poussiere(q.x, 0.5, q.z, 10); J.erreur('Oh, la terre est tombée à côté ! Vide le godet juste au-dessus de la benne.'); }); }
      M.jeterMottes(q.x, y - 0.6, q.z, 26, {rayon: 1, fond: surCamion() ? 1.7 : undefined}); vide = 0.8;
    }
    return {
      cadre, moteur: () => 0.15 + Math.max(Math.abs(J.cmd.x), Math.abs(J.cmd.y)) * 0.7,
      tic(dt) {
        const m = J.cmd; t += dt;
        if (etat === 'libre') {
          let nt = borne(tour + m.x * 0.85 * dt, -1.35, 1.25); if (y < 3.6 && Math.abs(nt - CAM) < 0.62 && Math.abs(nt - CAM) < Math.abs(tour - CAM)) { nt = tour; if (m.x < -0.2) J.remarque('Attention, le camion ! Monte le godet plus haut.'); } tour = nt; const q = axe(), h = S.hauteur(q.x, q.z);
          let bas = Math.abs(tour - CAM) < 0.62 ? 3.6 : Math.max(h + 1.05, 1.2); const ny = borne(y + m.y * 2.4 * dt, 0.9, 4.7); y = Math.max(ny, Math.min(bas, y + 2 * dt));
          if (ny <= bas + 0.02 && m.y < -0.2 && !p.charge) { if (Math.hypot(q.x - tas.x, q.z - tas.z) < 1.35) { etat = 'creuse'; t = 0; J.sons.terre(); } else if (bas < 3) J.remarque('Ici, il n’y a pas de tas. Tourne vers le gros tas de terre.'); }
          p.bras(R, y, p.charge ? -0.9 : -0.3);
        } else if (etat === 'creuse') {     // le godet plonge, se referme, et remonte un peu
          const k = Math.min(1, t / 1.1), q = axe(), s = Math.sin(k * Math.PI); p.bras(R - k * 0.5 + 0.3 * s, y - s * 0.75, mel(0.55, -0.9, lisse(0.25, 0.9, k))); if (k > 0.45 && !p.charge) { p.charge = 1; S.creuser(tas.x + (q.x - tas.x) * 0.6, tas.z + (q.z - tas.z) * 0.6, 1.7, 0.62, 0.05); M.jeterMottes(q.x, y - 0.8, q.z, 14, {monte: 2}); M.poussiere(q.x, y - 0.8, q.z, 8); if (S.hauteur(tas.x, tas.z) < 0.5) grossir(); } if (k >= 1) { etat = 'libre'; J.bien('Le godet est plein ! Monte, et va au-dessus du camion.'); }
        } else if (etat === 'vide') { const k = Math.min(1, t / 1.0); p.bras(R, y, mel(-0.9, 1.7, Math.sin(k * Math.PI))); if (k > 0.35) p.charge = 0; if (k >= 1) { etat = 'libre'; if (n >= N) { etat = 'fin'; J.figer(true); J.sons.klaxon(); M.confettis(c.x, 4, c.z, 50); J.bien('Le camion est plein !'); J.apres(2, () => { J.figer(false); J.reussir(); }); } } }
        p.tour = tour;
      },
      guide() {
        if (etat !== 'libre') return null; const b = p.charge ? CAM : TAS, d = b - tour, f = p.charge ? {x: c.x + 0.6, y: 4, z: c.z, e: 1.2} : {x: tas.x, y: 2.6, z: tas.z, e: 1.2};
        if (p.charge) return y < 3.7 ? {cmd: 'y+', fleche: f, aide: 'Monte le godet plus haut que le camion.'} : Math.abs(d) > 0.14 ? {cmd: d > 0 ? 'x+' : 'x-', fleche: f, aide: 'Tourne au-dessus du camion.'} : {cmd: 'action', fleche: f, aide: 'Tu es au-dessus de la benne : vide le godet !'};
        return Math.abs(d) > 0.12 ? {cmd: d > 0 ? 'x+' : 'x-', fleche: f, aide: 'Tourne vers le tas de terre.'} : {cmd: 'y-', fleche: f, aide: 'Descends le godet dans la terre.'};
      }
    };
  },

  /* ================================================================ 3. gauche et droite avec le camion */
  camion(J) {
    const M = J.M, c = J.prendre('camion'), T = M.T; c.placer(12, 0, 0); c.charge = 1; c.vue = 1; c.angle = 0; c.glisse = 0; const P = [[30, 'gauche'], [50, 'droite'], [70, 'gauche']], arches = [];
    for (const [x, cote] of P) for (const s of [-1, 1]) { const bon = (cote === 'gauche') === (s < 0), a = J.pose('arche', x, 0, s * 3.7, 0, 1), m = M.mat.clone(); m.onBeforeCompile = M.mat.onBeforeCompile; m.color.set(s < 0 ? 0x4aa8ff : 0xff9a3a); a.traverse(o => { if (o.isMesh) o.material = m; }); arches.push({x, s, bon}); }
    for (const [x] of P) for (let k = 0; k < 4; k++) J.pose('cone', x - 9 + k * 3, 0, 0, 0, 1.3); 
    const tas = J.ajoute(J.E.tas()); tas.position.set(84, 0, 0); tas.visible = false; J.pose('barriere', 97, 0, -2, 0, 1.4); J.pose('barriere', 97, 0, 2, 0, 1.4); J.pose('panneau', 93, 0, -6.5, -Math.PI / 2, 1.2);
    let k = 0, voie = 0, etat = 'rouler', t = 0, verse = 0;
    const cadre = () => { if (etat === 'rouler' || etat === 'recule') M.cadrer({x: c.x + 5, y: 1.6, z: c.z * 0.55, l: 11, h: 10, az: -90, el: 20}); else M.cadrer({x: 87, y: 2.2, z: 0, l: J.debout ? 13 : 17, h: 8.5, az: -28, el: 18}); }; cadre();
    const annonce = () => { const q = P[k]; J.commandes({x: ['à gauche', 'à droite'], action: {t: 'Avancer'}}); J.consigne('Tourne à ' + q[1] + ' !', (k ? 'Et maintenant, ' : 'Avance, et ') + 'tourne à ' + q[1] + ' !', 'camion'); }; annonce(); J.pips(0, 5);
    return {
      cadre, moteur: () => etat === 'benne' ? Math.abs(J.cmd.y) * 0.8 : 0.15 + Math.abs(c.v) / 9,
      tic(dt) {
        const m = J.cmd; t += dt; cadre(); M.cam.vitesse = 4;
        if (etat === 'rouler') {
          const q = P[k]; voie = borne(voie + m.x * 7 * dt, -5.2, 5.2); let but = voie; if (q && c.x > q[0] - 11 && c.x < q[0] + 4) { const s = Math.abs(voie) > 0.4 ? Math.sign(voie) : 0; if (s) but = s * 3.7; }
          /* devant les cônes, sans avoir choisi, on s'arrête */
          const bloqueCone = q && Math.abs(c.z) < 1.9 && c.x > q[0] - 14.6 && c.x < q[0] && Math.abs(voie) < 1.2; if (bloqueCone) { if (m.action) J.remarque('Il y a des cônes ! Tourne à ' + q[1] + ' pour passer.'); }
          if (m.action && !bloqueCone) c.versPoint(c.x + 6, but, 7.5, dt, 1.6, 0.2); else { c.v = mel(c.v, 0, amorti(3, dt)); c.rouler(dt); }
          if (q && c.x > q[0] - 4.2 && Math.abs(c.z) > 1.2) { const s = c.z < 0 ? 'gauche' : 'droite'; if (s !== q[1] && c.x < q[0]) { etat = 'recule'; c.v = 0; J.sons.grince(); J.erreur('Ça, c’est la ' + s + '. La ' + q[1] + ', c’est de l’autre côté ! On recule.'); } }
          if (q && c.x > q[0] + 4) { k++; J.pips(k, 5); J.sons.compte(k); J.progres(); M.confettis(c.x + 2, 4, c.z, 26); if (P[k]) annonce(); else { J.consigne('Avance jusqu’au bout !', 'Bravo ! Avance encore, jusqu’au panneau.', 'camion'); } }
          if (!P[k] && c.x > 87) { c.v = 0; etat = 'benne'; voie = 0; J.commandes({y: ['baisser la benne', 'lever la benne']}); J.consigne('Lève la benne !', 'On est arrivé. Lève la benne pour vider la terre !', 'camion'); }
        } else if (etat === 'recule') { const q = P[k]; c.v = mel(c.v, -5, amorti(3, dt)); c.cap = mel(c.cap, 0, amorti(3, dt)); c.rouler(dt); c.z = mel(c.z, 0, amorti(1.6, dt)); if (c.x < q[0] - 16) { c.v = 0; voie = 0; c.z = 0; c.cap = 0; etat = 'rouler'; } }
        else if (etat === 'benne') {
          c.cap = mel(c.cap, 0, amorti(4, dt)); c.v = 0; c.angle = borne(c.angle + m.y * 0.5 * dt, 0, 0.95);
          if (c.angle > 0.55 && c.charge > 0) { if (c.charge === 1) { J.sons.verse(); J.aide('La terre glisse !', true); } const d = Math.min(c.charge, dt * 0.6 * (c.angle - 0.35) * 2); c.charge -= d; verse += d; c.glisse = Math.min(1, verse * 1.2); M.jeterMottes(c.x - 3.8, 1.4, c.z, 2, {rayon: 1.6, vx: -0.8, fond: 0.1}); if (Math.random() < 0.3) M.poussiere(c.x - 4.4, 0.6, c.z, 2, {taille: 1.2}); if (c.charge < 0.02) { c.charge = 0; J.progres(); J.pips(4, 5); J.sons.compte(4); J.consigne('Baisse la benne !', 'La benne est vide. Baisse la benne, maintenant !', 'camion'); } }
          tas.visible = verse > 0.02; tas.position.set(c.x - 5.3, -0.05, c.z); tas.scale.set(2 + 3 * verse, 0.2 + 1.35 * verse, 2.2 + 2.2 * verse);
          if (!c.charge && c.angle < 0.03) { c.angle = 0; etat = 'fin'; J.pips(5, 5); J.sons.klaxon(); J.figer(true); M.confettis(c.x, 4, c.z, 60); J.apres(1.6, () => { J.figer(false); J.reussir(); }); }
        }
      },
      guide() {
        if (etat === 'benne') return c.charge > 0 ? {cmd: 'y+', aide: 'Tiens la flèche qui monte : la benne se lève.'} : {cmd: 'y-', aide: 'Tiens la flèche qui descend.'}; if (etat !== 'rouler') return null; const q = P[k]; if (!q) return {cmd: 'action', aide: 'Tiens le bouton vert pour avancer.', fleche: {x: 90, y: 4, z: 0, e: 1.6}};
        const s = q[1] === 'gauche' ? -1 : 1, f = {x: q[0], y: 5, z: s * 3.7, e: 1.6}; const C = []; if (s * voie < 2.4) C.push(s < 0 ? 'x-' : 'x+'); else C.push('action'); return {cmd: C, fleche: f, aide: 'La ' + q[1] + ', c’est du côté de l’arche ' + (s < 0 ? 'bleue' : 'orange') + '.'};
      }
    };
  },

  /* ================================================================ 4. aplatir le sol */
  rouleau(J) {
    const M = J.M, S = M.sol, r = J.prendre('rouleau'), LX = 6.4, LZ = 3.9, BUT = 0.9; r.placer(-8.4, 1.5, 0); r.v = 0; let part = 0, but = null, dernierPip = 0, tSon = 0, dehors = 0, cible = null, fini = false;
    for (const [x, z] of [[-6.8, 4.4], [6.8, 4.4], [6.8, -4.4], [-6.8, -4.4]]) J.pose('cone', x, 0, z, 0, 1.2); const cases = []; for (let x = -LX + 0.2; x < LX; x += 0.5) for (let z = -LZ + 0.2; z < LZ; z += 0.5) cases.push([x, z]);
    const cadre = () => M.cadrer(J.debout ? {x: 0, y: 0, z: 0.4, l: 16, h: 15, az: 0, el: 48} : {x: 0, y: 0.4, z: 0.6, l: 19, h: 10.5, az: 0, el: 40}); cadre(); const dur = (x, z) => S.DUR[S.ind(Math.round((x - S.X0) / S.PAS), Math.round((z - S.Z0) / S.PAS))];
    J.commandes({x: ['à gauche', 'à droite'], y: ['vers toi', 'vers le fond']}); J.consigne('Aplatis tout le sol !', 'Roule partout, entre les cônes, pour bien aplatir le sol ! Tu peux aussi guider le rouleau avec ton doigt.', 'rouleau'); J.pips(0, 9);
    const viser = (x, y) => { const p = M.surSol(x, y, 0.2); if (p) but = {x: borne(p.x, -9, 9), z: borne(p.z, -6, 6.4)}; };
    return {
      cadre, toucher: viser, glisser: viser, lacher() { but = null; }, moteur: () => 0.15 + Math.abs(r.v) / 5, get part() { return part; },
      tic(dt) {
        const m = J.cmd; let gx = m.x, gz = -m.y; if (Math.hypot(gx, gz) > 0.15) { but = null; r.versPoint(borne(r.x + gx * 4, -9.2, 9.2), borne(r.z + gz * 4, -6.2, 6.6), 3.6 * Math.min(1, Math.hypot(gx, gz)), dt, 2.6, 0.4); } else if (but) r.versPoint(but.x, but.z, 3.6, dt, 2.6, 0.9); else { r.v = mel(r.v, 0, amorti(5, dt)); r.braquage = 0; r.rouler(dt); } r.x = borne(r.x, -9.4, 9.4); r.z = borne(r.z, -6.4, 6.8);
        if ((m.x || m.y || but) && (Math.abs(r.x) > 8.6 || r.z > 6 || r.z < -5.9)) { dehors += dt; if (dehors > 1.6) { dehors = -4; J.remarque('Reviens entre les cônes : c’est là que l’école sera construite.'); } } else dehors = Math.min(dehors, 0);
        if (Math.abs(r.v) > 0.3) {
          const c = Math.cos(r.cap), s = -Math.sin(r.cap); for (const [d, larg] of [[1.65, 1.28], [-1, 1.2]]) { const x = r.x + c * d, z = r.z + s * d; S.modifier(x - 1.5, x + 1.5, z - 1.5, z + 1.5, (a, b, h, k) => { const u = (a - x) * c + (b - z) * s, v = -(a - x) * s + (b - z) * c; if (Math.abs(u) > 0.36 || Math.abs(v) > larg) return h; const plat = Math.max(Math.abs(a) - 7.4, Math.abs(b) - 4.9) < 0 ? S.H0[k] + 0.01 : h; if (S.DUR[k] < 1) S.DUR[k] = Math.min(1, S.DUR[k] + 0.5); return mel(h, plat, 0.7); }); }
          tSon -= dt; if (tSon < 0) { tSon = 0.7; J.sons.roule(); } let n = 0; cible = null; let dm = 1e9; for (const [x, z] of cases) { if (dur(x, z) > 0.4) n++; else { const d = Math.hypot(x - r.x, z - r.z) + 1.2 * Math.abs(Math.atan2(Math.sin(Math.atan2(r.z - z, x - r.x) - r.cap), Math.cos(Math.atan2(r.z - z, x - r.x) - r.cap))); if (d < dm) { dm = d; cible = [x, z]; } } } part = n / cases.length;
          const p = Math.floor(Math.min(1, part / BUT) * 9 + 1e-6); if (p > dernierPip) { dernierPip = p; J.pips(p, 9); J.sons.compte(p); J.progres(); }
          if (part >= BUT && !fini) { fini = true;      // une seule fois : le rouleau roule encore sur son élan, la fenêtre de réussite s'ouvrait deux fois et le paquet de cartes disparaissait
            S.modifier(-8.4, 8.4, -5.9, 5.9, (a, b, h, k) => { const q = lisse(1.2, 0, Math.max(Math.abs(a) - 7.4, Math.abs(b) - 4.9)); S.DUR[k] = Math.max(S.DUR[k], q); return mel(h, S.H0[k], q); }); J.figer(true); M.confettis(0, 4, 0, 60); J.bien('Tout est plat et bien dur !'); J.apres(1.8, () => { J.figer(false); J.reussir(); }); }
        }
      },
      guide() { if (!cible) cible = [-5, 1.5]; const dx = cible[0] - r.x, dz = cible[1] - r.z, C = []; if (Math.abs(dx) > 0.5) C.push(dx > 0 ? 'x+' : 'x-'); if (Math.abs(dz) > 0.5) C.push(dz > 0 ? 'y-' : 'y+'); if (!C.length) C.push('x+'); return {cmd: C, ronds: [{x: cible[0], z: cible[1], r: 0.9}], aide: 'Il reste des bosses. Roule dessus !'}; }
    };
  },

  /* ================================================================ 5. verser le béton */
  beton(J) {
    const M = J.M, T = M.T, b = J.prendre('betonniere'), X = [-4.2, 0, 4.2], ZP = 5.75, HAUT = 0.42; M.ecole.coffrage.visible = true; b.placer(-9.5, ZP, 0); b.lacet = 0; b.verse = 0; b.tour = 0.9; let niv = [0, 0, 0], x = -9.5, trop = 0, trempe = 0, coule = 0;
    const F = X.map(cx => { const m = J.ajoute(new T.Mesh(new T.BoxGeometry(4.02, 1, 7.4), J.E.matBeton)); m.position.set(cx, -0.5, 0); m.receiveShadow = true; m.visible = false; return m; }), bosse = J.ajoute(new T.Mesh(new T.SphereGeometry(1, 24, 12), J.E.matBeton)); bosse.visible = false; bosse.receiveShadow = true;
    const cadre = () => M.cadrer(J.debout ? {x: mel(x, 0, 0.4) - 0.5, y: 0.8, z: 2, l: 13.5, h: 11, az: -14, el: 38} : {x: -0.6, y: 0.8, z: 1.6, l: 20, h: 9.5, az: -14, el: 33}); cadre(); J.prendre('ouvrier').placer(-3, -5.2, -1.4, 'salue'); 
    J.commandes({x: ['à gauche', 'à droite'], action: {t: 'Verser'}}); J.consigne('Remplis les 3 cases de béton !', 'Remplis les trois cases avec du béton ! Avance devant une case, puis verse.', 'betonniere'); J.pips(0, 3); const bout = new T.Vector3();
    const pleines = () => niv.filter(n => n >= HAUT - 0.005).length, ici = () => { b.bout(bout); return X.findIndex(c => Math.abs(bout.x - c) < 1.75); };
    return {
      cadre, moteur: () => 0.25 + Math.abs(J.cmd.x) * 0.5,
      tic(dt) {
        const m = J.cmd; if (J.debout) cadre(); b.lacet = mel(b.lacet, x > -8.6 ? -Math.PI / 2 : -0.6, amorti(2, dt)); const nx = borne(x + m.x * 3.4 * dt, -9.5, 9.5); b.v = (nx - x) / Math.max(dt, 1e-3); x = nx; b.x = x; b.z = ZP; b.cap = 0; b.bout(bout);
        const i = ici(), dedans = Math.abs(bout.z) < 3.75, verse = m.action && trempe <= 0; if (verse && !coule) J.sons.verse(); coule = verse ? coule + dt : 0; b.verse = verse ? 1 : 0; if (coule > 1) { coule = 0.01; J.sons.verse(); } b.fond = i >= 0 && dedans ? niv[i] : 0.02;
        if (verse && coule > 0.02) {
          if (i < 0 || !dedans) { trop += dt; if (trop > 0.7) { trop = 0; trempe = 0.8; J.erreur('Le béton tombe à côté ! Avance devant une case.'); } }
          else if (niv[i] >= HAUT - 0.001) { trop += dt; if (trop > 0.8) { trop = 0; trempe = 0.8; M.poussiere(bout.x, 0.5, bout.z, 4, {taille: 0.6}); J.erreur('Cette case est pleine ! Le béton va déborder. Va à une autre case.'); } }
          else { trop = 0; const p0 = pleines(); niv[i] = Math.min(HAUT, niv[i] + dt * 0.13); F[i].visible = true; if (pleines() > p0) { const n = pleines(); J.pips(n, 3); J.sons.compte(n); J.progres(); if (n < 3) J.bien('Case pleine ! Va à la suivante.'); else fin(); } }
          bosse.visible = i >= 0 && dedans && niv[i] < HAUT; if (bosse.visible) { bosse.position.set(bout.x, niv[i] - 0.05, bout.z); const s = 0.8 + 0.1 * Math.sin(M.temps * 9); bosse.scale.set(s, 0.16, s); }
        } else bosse.visible = false; if (trempe > 0) trempe -= dt;
        F.forEach((f, k) => { f.scale.y = Math.max(0.01, niv[k] + 0.1); f.position.y = (niv[k] - 0.1) / 2; });
        function fin() { J.figer(true); b.verse = 0; bosse.visible = false; J.apres(1, () => { J.bien('On attend… Le béton devient dur !'); }); J.apres(2.8, () => { F.forEach(f => { f.visible = false; }); M.ecole.coffrage.visible = false; M.ecole.dalle.visible = true; J.sons.compte(5); M.confettis(0, 3, 0, 60); }); J.apres(4.6, () => { J.figer(false); J.reussir(); }); }
      },
      guide() { let k = -1, d = 1e9; X.forEach((c, i) => { if (niv[i] < HAUT - 0.005) { const e = Math.abs(bout.x - c); if (e < d) { d = e; k = i; } } }); if (k < 0) return null; const e = X[k] - bout.x, f = {x: X[k], y: 1.7, z: 0, e: 1.2}; return Math.abs(e) > 0.7 ? {cmd: e > 0 ? 'x+' : 'x-', fleche: f, aide: 'Avance devant une case vide.'} : {cmd: 'action', fleche: f, aide: 'Tiens le bouton vert pour verser le béton.'}; }
    };
  },

  /* ================================================================ 6. poser les murs avec la grue */
  murs(J) {
    const M = J.M, h = Math.PI / 2, de = r => ({x: 9.9, z: 0, r}), Y = M.SOL, f = (n, r) => () => M.copie(n), c = {haut: 4.7, ecart: 3.4, yEl: 3.2, obst: 3.95}, k = Object.assign({}, c, {haut: 6.6, ecart: 1.2, yEl: 4.4}); J.prendre('ouvriere').placer(-9.4, 5, -0.6, 'salue');
    return grueFacile(J, [Object.assign({cle: 'murAr', faire: f('mur_arriere'), de: de(h), vers: {x: 0, y: Y, z: -3.35, r: Math.PI}, texte: 'Pose le mur du fond !', dit: 'Prends le mur avec la grue, et pose-le sur la forme bleue !'}, c, {obst: 0.45}), Object.assign({cle: 'murAv', faire: f('mur_avant'), de: de(h), vers: {x: 0, y: Y, z: 3.35, r: 0}, texte: 'Pose le mur de devant !'}, c, {obst: 0.45}), Object.assign({cle: 'murG', faire: f('mur_cote'), de: de(-h), vers: {x: -5.85, y: Y, z: 0, r: -h}, texte: 'Pose le mur de gauche !', fl: 6}, k), Object.assign({cle: 'murD', faire: f('mur_cote'), de: de(h), vers: {x: 5.85, y: Y, z: 0, r: h}, texte: 'Pose le mur de droite !', aussi: ['fenetres', 'perron'], bord: 7.2, fl: 6}, k)], {cadre: {y: 3.6, h: 11.5, az: 10, el: 20}, x0: 5, y0: 8});
  },

  /* ================================================================ 7. l'ordre de la construction */
  ordre(J) {
    const M = J.M, E = 0.24, C = {x: 0, z: 7.9}, noms = {dalle: 'les fondations', murs: 'les murs', charpente: 'la charpente', toit: 'le toit'}, Y0 = {dalle: 0.7, murs: 0.7, charpente: 3.9, toit: 3.9};
    const faire = n => { const L = n === 'dalle' ? [M.pose('dalle', 0, 0, 0)] : n === 'murs' ? [M.pose('mur_avant', 0, 0, 3.35), M.pose('mur_arriere', 0, 0, -3.35, Math.PI), M.pose('mur_cote', -5.85, 0, 0, -Math.PI / 2), M.pose('mur_cote', 5.85, 0, 0, Math.PI / 2)] : n === 'charpente' ? [M.pose('charpente', 0, 0, 0)] : [M.pose('toit', 0, 0, 0), M.pose('toit', 0, 0, 0, Math.PI)]; const g = new M.T.Group(), f = M.fusion(L); g.add(f); g.scale.setScalar(E); return g; };
    const POURQUOI = {murs: 'Les murs ne tiennent pas tout seuls ! Il faut d’abord les fondations, dessous.', charpente: 'La charpente se pose sur les murs. Il faut d’abord ce qui est dessous !', toit: 'Le toit tombe ! Il faut d’abord ce qui le porte, dessous.'};
    let tour = 0, ordre = [], P = [], k = 0, tient = null, dep = null, etat = 'jeu', doigt = null; const socle = J.ajoute(bloc(M, 4, 0.12, 2.9, 0xd8b98a, BOIS)); socle.position.set(C.x, 0.06, C.z); socle.position.y = 0.07;
    const tables = () => { const n = P.length; P.forEach((p, i) => { const D = J.debout, x = D ? (i % 2 ? 1.9 : -1.9) : (i - (n - 1) / 2) * 3.4, z = D ? 11.3 + Math.floor(i / 2) * 2.8 : 11.6; if (D && n === 3 && i === 2) p.t = {x: 0, z}; else p.t = {x, z}; if (!p.mis && p !== tient) p.o.position.set(p.t.x, p.y0, p.t.z); }); };
    const cadre = () => { tables(); M.cadrer(J.debout ? {x: 0, y: 0.7, z: 10.5, l: 7.8, h: 9.4, az: 0, el: 42} : {x: 0, y: 0.8, z: 9.7, l: 13, h: 6, az: 0, el: 35}); };
    function manche() {
      P.forEach(p => J.enleve(p.o)); ordre = tour ? ['dalle', 'murs', 'charpente', 'toit'] : ['dalle', 'murs', 'toit']; const melange = tour ? ['charpente', 'toit', 'dalle', 'murs'] : ['murs', 'toit', 'dalle']; k = 0; P = melange.map(n => { const o = J.ajoute(faire(n)); return {n, o, y0: n === 'dalle' ? 0.16 : n === 'toit' ? 0.14 : n === 'charpente' ? 0.06 : 0.02, vol: null}; }); cadre();
      J.consigne(tour ? 'Encore une, plus grande !' : 'Construis la petite maison !', tour ? 'Encore une maison, avec sa charpente en bois. Par quoi on commence ?' : 'Construis la petite maison ! Par quoi on commence ? Touche le bon morceau.', 'ordre'); J.pips(0, ordre.length); etat = 'jeu';
    }
    const place = p => ({x: C.x, y: 0.12 + Y0[p.n] * E, z: C.z}); manche();
    function essayer(p) {
      if (p.mis || etat !== 'jeu') return; const bon = ordre[k] === p.n, a = p.o.position.clone(), b = place(p); etat = 'vol'; J.sons.touche(); if (!bon) b.y = 0.12 + (p.n === 'murs' ? 0.02 : 0.68) + (k === 1 ? 0.14 : 0) + (k === 2 ? 0.66 : 0); p.vol = {a, b, t: 0, bon};
    }
    const trouver = (x, y) => { const v = sousLeDoigt(J, x, y, P.filter(p => !p.mis).map(p => ({o: p.o, p}))); return v && v.p; };
    return {
      cadre, get pieces() { return P; }, get attendu() { return ordre[k]; }, toucher(x, y) { if (etat !== 'jeu') return; const p = trouver(x, y); if (p) { tient = p; dep = {x, y}; doigt = M.surSol(x, y, 0.4); } },
      glisser(x, y) { if (!tient) return; const q = M.surSol(x, y, 0.4); if (q && doigt && Math.hypot(x - dep.x, y - dep.y) > 10) tient.o.position.set(tient.t.x + q.x - doigt.x, tient.y0 + 0.5, tient.t.z + q.z - doigt.z); },
      lacher(x, y, annule) { if (!tient) return; const p = tient; tient = null; const d = Math.hypot(p.o.position.x - C.x, p.o.position.z - C.z), bouge = Math.hypot(x - dep.x, y - dep.y) > 24; if (annule || (bouge && d > 2.4)) { p.o.position.set(p.t.x, p.y0, p.t.z); return; } essayer(p); },
      tic(dt) {
        for (const p of P) if (p.vol) {
          const v = p.vol; v.t += dt; const q = Math.min(1, v.t / 0.7), e = lisse(0, 1, q); if (!v.tombe) {
            p.o.position.lerpVectors(v.a, v.b, e); p.o.position.y = mel(v.a.y, v.b.y, e) + Math.sin(q * Math.PI) * 1.6; if (q >= 1) {
              M.poussiere(C.x, 0.4, C.z, 6, {taille: 0.5}); if (v.bon) { p.vol = null; p.mis = true; k++; J.sons.compte(k); J.pips(k, ordre.length); J.progres(); etat = 'jeu'; if (k >= ordre.length) { etat = 'fini'; M.confettis(C.x, 2.2, C.z, 60); J.bien(tour ? 'Fondations, murs, charpente, toit : bravo !' : 'Les fondations, les murs, et le toit : bravo !'); J.apres(3.2, () => { if (tour) J.reussir(); else { tour = 1; manche(); } }); } else J.bien(noms[p.n][0].toUpperCase() + noms[p.n].slice(1) + ', oui ! Et ensuite ?'); }
              else { v.tombe = 1; v.t = 0; J.sons.choc(); J.erreur(POURQUOI[p.n]); } }
          } else { const s = p.n === 'murs' ? 1 : -1; p.o.position.set(v.b.x + s * v.t * 1.4, Math.max(0.35, v.b.y + 0.4 * v.t - 3 * v.t * v.t), v.b.z + v.t * 0.8); p.o.rotation.z = -s * Math.min(1.2, v.t * 1.6); if (v.t > 1.1) { p.vol = null; p.o.rotation.z = 0; p.o.position.set(p.t.x, p.y0, p.t.z); etat = 'jeu'; } }
        }
      },
      guide() { if (etat !== 'jeu' || tient) return null; const p = P.find(q => q.n === ordre[k]); return p && {touchePiece: p.n, ronds: [{x: p.t.x, z: p.t.z, r: 1.7}], fleche: {x: p.t.x, y: 1.9, z: p.t.z, e: 0.6}, aide: 'On construit de bas en haut. Touche ' + noms[p.n] + '.'}; },
      point(n) { const p = P.find(q => q.n === n), c = M.cadreEcran(p.o); return {x: (c.x0 + c.x1) / 2, y: (c.y0 + c.y1) / 2}; }
    };
  },

  /* ================================================================ 8. le toit */
  toit(J) {
    const M = J.M, Y = M.SOL + 3.2, h = Math.PI / 2, de = {x: 11.6, z: 0, r: h}, base = {haut: 3.7, ecart: 2.6, yEl: 1.9}, toit = () => { const g = new M.T.Group(); g.add(M.fusion([M.pose('toit', 0, 0, 0), M.pose('toit', 0, 0, 0, Math.PI)])); return g; }; J.prendre('ouvrier').placer(-9.4, 5, -0.6, 'salue');
    return grueFacile(J, [Object.assign({cle: 'charpente', faire: () => M.copie('charpente'), de: Object.assign({}, de), vers: {x: 0, y: Y, z: 0, r: 0}, obst: 5.9, texte: 'Pose la charpente !', dit: 'Pose la charpente sur les murs. C’est elle qui va porter le toit !', image: 'grue', bord: 7}, base), Object.assign({cle: 'toit', faire: toit, de: Object.assign({}, de), vers: {x: 0, y: Y, z: 0, r: 0}, obst: 6.1, texte: 'Pose le toit !', dit: 'Et maintenant, pose le toit !', image: 'toit', bord: 7}, base), {cle: 'clocher', faire: () => M.copie('clocher'), de: {x: 11, z: 3, r: 0}, vers: {x: 0, y: Y + 2.55, z: 0, r: 0}, haut: 4.75, ecart: 0, yEl: 0, obst: 6.3, texte: 'Et le petit clocher !', dit: 'Et pour finir, pose le clocher tout en haut !', image: 'clocher', fl: 5, bord: 7}], {cadre: {y: 4.6, h: 13.5, az: 10, el: 18}, x0: 5, y0: 9.5});
  },

  /* ================================================================ 9. la cour : le bon engin pour chaque travail */
  cour(J) {
    const M = J.M, S = M.sol, e = M.ecole, L = [
      {id: 'pelleteuse', t: 'Il faut un grand trou, pour planter l’arbre.', non: {camion: 'Le camion transporte, mais il ne creuse pas.', betonniere: 'La bétonnière apporte le béton. Elle ne creuse pas.', rouleau: 'Le rouleau écrase la terre. Il ne creuse pas.', grue: 'La grue soulève. Elle ne creuse pas.'}, b: 'Creuser', c: {x: -8.6, z: 6, l: 13}},
      {id: 'camion', t: 'Il faut emporter toute cette terre, très loin.', non: {pelleteuse: 'La pelleteuse peut prendre la terre, mais elle roule trop lentement pour l’emporter loin.', betonniere: 'Dans sa toupie, il n’y a que du béton.', rouleau: 'Le rouleau écrase la terre. Il ne l’emporte pas.', grue: 'La grue ne roule pas : elle reste sur le chantier.'}, b: 'Charger', c: {x: -6.4, z: 7, l: 15}},
      {id: 'betonniere', t: 'Il faut du béton, pour faire le chemin.', non: {pelleteuse: 'La pelleteuse creuse. Qui apporte le béton ?', camion: 'Le béton tout mou coulerait de la benne ! Il lui faut une toupie qui tourne.', rouleau: 'Le rouleau écrase. Qui apporte le béton ?', grue: 'La grue soulève. Qui apporte le béton ?'}, b: 'Verser', c: {x: 0.6, z: 9, l: 14}},
      {id: 'rouleau', t: 'Le sol est plein de bosses. Il faut l’aplatir.', non: {pelleteuse: 'La pelleteuse ferait des trous ! Qui aplatit ?', camion: 'Le camion roule sur les bosses, mais elles restent. Qui aplatit ?', betonniere: 'Il n’y a pas besoin de béton ici. Qui aplatit ?', grue: 'La grue soulève. Qui aplatit ?'}, b: 'Aplatir', c: {x: 7.4, z: 7.2, l: 14}},
      {id: 'grue', t: 'Le toboggan est très lourd. Il faut le soulever.', non: {pelleteuse: 'Le toboggan est trop grand pour le godet. Qui a un crochet ?', camion: 'Le camion transporte, mais il ne soulève pas. Qui a un crochet ?', betonniere: 'La bétonnière apporte le béton. Qui a un crochet ?', rouleau: 'Oh non, le rouleau l’écraserait ! Qui a un crochet ?'}, b: 'Soulever', c: {x: 9, z: 5, l: 16}}], AR = [-11.5, 6.5], TB = [10.2, 4.4];
    e.enseigne.visible = true; let k = -1, q = null, etat = 'choix', p = 0, tob = null, tsn = 0, cyc = -1, eng = {}; for (const n of ['pelleteuse', 'camion', 'betonniere', 'rouleau', 'grue']) { eng[n] = J.prendre(n); if (n !== 'grue') eng[n].voir(false); } eng.camion.charge = 0; eng.camion.vue = 0; eng.camion.angle = 0; eng.camion.glisse = 0; eng.betonniere.verse = 0; eng.pelleteuse.charge = 0; eng.grue.versXZ(4, -9); eng.grue.y = 9;
    const bosses = () => S.modifier(3.4, 12.6, 4.4, 11, (a, b, h) => h + 0.42 * Math.max(0, Math.sin(a * 2.1) * Math.sin(b * 1.9 + 1)) * lisse(0, 1, Math.min(a - 3.4, 12.6 - a, b - 4.4, 11 - b))); bosses();
    const cadre = () => { if (!q) { M.cadrer({x: 0, y: 2, z: 4.5, l: J.debout ? 17 : 26, h: 12, az: 6, el: 22}); return; } M.cadrer({x: q.c.x, y: 1.6, z: q.c.z, l: J.debout ? 11 : q.c.l, h: 8, az: 6, el: 28}); };
    function suite() {
      k++; q = L[k]; if (!q) { fete(); return; } etat = 'choix'; p = 0; cadre(); J.commandes(null); J.consigne(q.t, q.t + ' Quel engin faut-il ?', 'ouvriere'); J.pips(k, L.length); J.choix(Object.keys(eng).map(id => ({id, image: id, nom: ENGINS[id].nom})), choisi);
      if (q.id === 'grue') { tob = J.pose('toboggan', 10.4, 0, 11.6, 0.35); } M.cam.vitesse = 2.6;
    }
    function choisi(id, b) {
      if (etat !== 'choix') return; if (id !== q.id) { b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); setTimeout(() => b.classList.remove('non'), 500); J.erreur(q.non[id]); return; }
      J.choix(null); J.progres(); etat = 'arrive'; J.sons.klaxon(); J.bien('Oui, ' + ENGINS[id].nom + ' !'); const o = eng[id]; o.voir(true); if (id === 'pelleteuse') { o.placer(-3, 6.5, Math.PI); o.tour = 0; o.bras(4.4, 2.6, -0.8); } if (id === 'camion') { o.placer(-2.6, 13, Math.PI); eng.pelleteuse.voir(true); } if (id === 'betonniere') { eng.camion.voir(false); eng.pelleteuse.voir(false); o.placer(-10, 14, 0); o.lacet = 0; } if (id === 'rouleau') { eng.betonniere.voir(false); o.placer(-2, 8, 0); }
      J.apres(id === 'grue' ? 0.8 : 2.2, () => { etat = 'travail'; o.v = 0; J.commandes({action: {t: q.b}}); J.consigne('Tiens le bouton vert !', 'Tiens le bouton vert, et travaille !', id); });
    }
    const cycle = (t, n, x) => { const o = eng.pelleteuse, u = (t * n) % 1, i = Math.floor(t * n), s = Math.sin(Math.min(1, u * 2) * Math.PI); o.tour = u < 0.5 ? 0 : -1.5 * Math.sin((u - 0.5) * TAU / 1); o.bras(4.9, 2.4 - s * 1.7, u < 0.25 ? 0.5 : u < 0.72 ? -0.9 : 1.5); o.charge = u > 0.25 && u < 0.74 ? 1 : 0; if (i !== cyc && u > 0.25) { cyc = i; J.sons.terre(); x(i); } };
    const agir = {
      pelleteuse(t) { eng.pelleteuse.x = -6.6; cycle(t, 3, () => { S.creuser(AR[0], AR[1], 1.7, 0.5, -1.2); S.verser(-6.6, 11.3, 1.9, 0.75); M.jeterMottes(AR[0], 0.3, AR[1], 14, {monte: 2}); }); },
      camion(t) { eng.pelleteuse.x = -6.6; const o = eng.pelleteuse; const u = (t * 3) % 1, i = Math.floor(t * 3), s = Math.sin(Math.min(1, u * 2) * Math.PI); o.tour = u < 0.5 ? 1.57 : 1.57 + 1.35 * Math.sin((u - 0.5) * TAU); o.bras(4.9, 3.7 - s * 2.5 * (u < 0.5 ? 1 : 0), u < 0.25 ? 0.5 : u < 0.72 ? -0.9 : 1.5); o.charge = u > 0.25 && u < 0.74 ? 1 : 0; if (i !== cyc && u > 0.25) { cyc = i; J.sons.terre(); S.creuser(-6.6, 11.3, 2.3, 1.1, 0.03); J.apres(0.5, () => { eng.camion.charge = Math.min(1, (i + 1) / 3); }); } },
      betonniere(t) { const o = eng.betonniere; const z = mel(6, 14.4, t); o.x = 5; o.z = z - 0.6; o.cap = Math.PI / 2; o.v = 0; o.lacet = -Math.PI / 2; o.verse = t < 1 ? 1 : 0; o.fond = 0.08; e.courAllee.visible = t > 0.01; e.courAllee.scale.z = Math.max(0.01, t); e.courAllee.position.z = 5.15 + 4.75 * t; tsn -= 0.016; if (tsn < 0) { tsn = 1; J.sons.verse(); } },
      rouleau(t, dt) { const o = eng.rouleau, u = t * 3, i = Math.min(2, Math.floor(u)), f = u - i, z = [5.6, 7.8, 10][i], sens = i % 2 ? -1 : 1, x = 8 + sens * mel(-5.6, 5.6, f); o.x = x - sens * 1.4; o.z = z; o.cap = sens > 0 ? 0 : Math.PI; for (const [r] of o.roues) r.rotation.z -= dt * 3; S.modifier(x - 1, x + 1, z - 1.3, z + 1.3, (a, b, h, n) => { S.DUR[n] = 1; return S.H0[n]; }); tsn -= dt; if (tsn < 0) { tsn = 0.7; J.sons.roule(); } },
      grue(t) { const g = eng.grue; if (!g.charge) { g.versXZ(10.4, 11.6); g.y = 4.6; g.neuf = true; g.prendre(tob, 4.6, 0); J.sons.clac(); } const u = lisse(0.2, 0.75, t); g.versXZ(mel(10.4, TB[0], u), mel(11.6, TB[1], u)); g.y = 4.6 + 2.6 * lisse(0, 0.25, t) - 2.6 * lisse(0.75, 1, t); }
    };
    function fini() {
      etat = 'fini'; J.commandes(null); J.sons.compte(k + 1); J.pips(k + 1, L.length); J.progres(); const w = q.id, o = eng[w]; if (w === 'pelleteuse') { o.charge = 0; o.tour = 0; J.apres(0.4, () => { S.verser(AR[0], AR[1], 1.8, 1.0); S.modifier(AR[0] - 2, AR[0] + 2, AR[1] - 2, AR[1] + 2, (a, b, h, n) => S.H0[n] + 0.03); e.courArbre.visible = true; J.sons.plouf(); M.confettis(AR[0], 5, AR[1], 40); }); }
      if (w === 'camion') { o.v = 4; S.modifier(-9.5, -3.6, 8.5, 14, (a, b, h, n) => Math.min(h, S.H0[n] + 0.02)); eng.pelleteuse.charge = 0; o.part = 1; } if (w === 'betonniere') { o.verse = 0; J.apres(0.3, () => M.confettis(0, 3, 9, 40)); } if (w === 'grue') { const g = eng.grue; g.lacher(); J.enleve(tob); e.courToboggan.visible = true; J.sons.choc(); M.poussiere(TB[0], 0.3, TB[1], 10); g.versXZ(4, -9); g.y = 9; } J.bien(['L’arbre est planté !', 'Au revoir, la terre !', 'Un beau chemin tout neuf !', 'C’est tout plat !', 'Un toboggan pour les enfants !'][k]); J.apres(2.6, suite);
    }
    function fete() { q = null; etat = 'fete'; J.pips(5, 5); for (const n in eng) eng[n].voir(false); M.ecole.chantier.visible = false; e.courBanc.visible = e.courDrapeau.visible = true; cadre(); M.cadrer({x: 0, y: 2.6, z: 5, l: J.debout ? 15 : 24, h: 11, az: 10, el: 17}); J.prendre('enfant1').placer(-2.2, 12, 0, 'joie').aller(-2, 8.4, 2.4); J.prendre('enfant2').placer(2.4, 13, 0, 'joie').aller(1.8, 8.8, 2.4); J.prendre('ouvriere').placer(-4.4, 7.4, -1.2, 'joie'); J.prendre('ouvrier').placer(4.2, 8.2, -1.8, 'joie'); J.consigne('L’école est finie !', 'L’école est finie ! Les enfants arrivent !', 'toit'); J.sons.fete(); for (let i = 0; i < 6; i++) J.apres(i * 0.6, () => M.confettis((Math.random() - 0.5) * 12, 6, 6, 50)); J.apres(5.5, () => J.reussir()); }
    suite();
    return {
      cadre, moteur: () => etat === 'travail' && J.cmd.action ? 0.8 : etat === 'arrive' ? 0.6 : 0.05, get attendu() { return q && etat === 'choix' ? q.id : null; },
      tic(dt) {
        if (etat === 'arrive') { const o = eng[q.id]; if (q.id === 'pelleteuse') { o.v = o.x > -6.6 ? 2 : 0; o.rouler(dt); o.x = Math.max(o.x, -6.6); } if (q.id === 'camion') { if (o.x > -7.6) o.v = mel(o.v, 3, amorti(3, dt)); else o.v = 0; o.rouler(dt); eng.pelleteuse.x = -6.6; } if (q.id === 'betonniere') { o.placer(5, mel(o.z, 5.4, amorti(2, dt)), Math.PI / 2); o.lacet = -Math.PI / 2; } if (q.id === 'rouleau') { o.v = o.x < 1 ? 2 : 0; o.rouler(dt); } }
        if (etat === 'travail' && J.cmd.action) { p = Math.min(1, p + dt / 5.5); agir[q.id](p, dt); if (p >= 1) fini(); } else if (etat === 'travail' && q.id === 'betonniere') eng.betonniere.verse = 0;
        const c = eng.camion; if (c.part && c.g.visible) { c.rouler(dt); if (c.x < -30) { c.part = 0; c.v = 0; c.voir(false); } }
      },
      guide() { if (etat === 'choix') return {choix: q.id, aide: 'C’est ' + ENGINS[q.id].nom + ' : ' + ENGINS[q.id].role + '.'}; if (etat === 'travail') return {cmd: 'action', aide: 'Garde ton doigt sur le bouton vert.'}; return null; }
    };
  }
};

export function creerMissions() { return {4: M4, 7: missions7({grueFacile, sousLeDoigt, bloc, BRIQUE, BETON, BOIS}), 9: missions9({bloc, codes: CODES})}; }
