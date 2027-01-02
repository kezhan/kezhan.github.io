/* Dans la vraie cabine d'Apollo 11 : on est assis au milieu, on regarde partout ; trois secrets à trois étapes, huit petites choses à trouver.
 * La 3D : cabine-monde.js ; sans WebGL, des images : cabine-plat.js ; les textes et l'ordinateur : cabine-secrets.js ; les vues : cabine-vues.js ; le déroulé commun : joueurs/secrets3d.js.
 * Gardé : cabine-v1 { faits }, cabine-v1-journal { muet, vus: { boule: 1 } }. */
import { jouer } from '../joueurs/secrets3d.js?v=12';
import { VUES } from './cabine-vues.js';
const S = window.Secrets, $ = id => document.getElementById(id), CLE = 'cabine-v1'; let M = null, E = null, vuePetit = null, tape = null, secretOuvert = false, dernier = '';      // dernier : le secret d'où l'on sort, on continue à regarder de son côté
const N = '#1d2340', DESSINS = {
  siege: `<path d="M8 8v24h24" fill="none" stroke="${N}" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/><path d="M22 42h20M36 36l6 6-6 6" fill="none" stroke="${N}" stroke-width="4" stroke-linecap="round" stroke-linejoin="round" transform="translate(0 -3)"/>`,
  calendrier: `<path d="M5 13h38v22H5zM5 24h38M12.600 13v22M20.200 13v22M27.800 13v22M35.400 13v22" fill="none" stroke="${N}" stroke-width="2.600"/><path d="M21 14l6 9M27 14l-6 9M29 14l6 9M35 14l-6 9M6 25l6 9M12 25l-6 9" stroke="${N}" stroke-width="2.400"/>`,
  ordinateur: `<path d="M8 5h32v38H8z" fill="none" stroke="${N}" stroke-width="4" stroke-linejoin="round"/><path d="M14 11h20v9H14z" fill="${N}"/><path d="M14 25h5v5h-5zM21.500 25h5v5h-5zM29 25h5v5h-5zM14 33h5v5h-5zM21.500 33h5v5h-5zM29 33h5v5h-5z" fill="${N}"/>` };
/* la cabine coupée en deux, vue de côté : un dessin à nous */
const planche = () => `<svg viewBox="0 0 240 210" role="img" aria-label="La cabine coupée en deux : trois sièges, le tableau de bord au-dessus, le mur du calendrier au pied des sièges"><path d="M20 176Q120 206 220 176L156 28H84z" fill="#eef2f4" stroke="${N}" stroke-width="5" stroke-linejoin="round"/><path d="M90 28V8h60v20" fill="#eef2f4" stroke="${N}" stroke-width="4"/><path d="M96 66l74 -2 9 20-78 10z" fill="#8fa596" stroke="${N}" stroke-width="3"/><path d="M58 104l10 34 34-6 8 14h78" fill="none" stroke="#d99a72" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"/><g fill="#f6c85f" stroke="${N}" stroke-width="3"><circle cx="126" cy="128" r="12"/><circle cx="50" cy="146" r="12"/><circle cx="138" cy="80" r="12"/></g><g font-size="15" font-weight="800" fill="${N}" text-anchor="middle"><text x="126" y="133">1</text><text x="50" y="151">2</text><text x="138" y="85">3</text></g></svg>`;
const vus = () => { const v = E.lire(CLE + '-journal').vus; return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; };
const vue = n => { const v = VUES[n]; return Object.assign({ nom: n }, v); };
/* passer à une vue : si elle est debout, le siège du milieu se range tout seul ; sinon il revient */
function aller(n) { const v = VUES[n]; if (!!v.debout !== M.siege > .5) M.ranger(v.debout ? 1 : 0, 900); M.plan(vue(n)); }

/* ---------- les points qui brillent : trois secrets, huit petites choses ---------- */
const boite = $('points'), POINTS = [];
function semer() {
  for (const s of S.LISTE) POINTS.push({ s, ou: s.ou }); for (const p of S.PETITS) POINTS.push({ p, ou: p.ou });
  for (const o of POINTS) { const b = document.createElement('button'); b.type = 'button'; b.dataset.point = (o.s || o.p).id; b.innerHTML = o.s ? '<i>?</i>' : '<i></i>'; if (o.s) b.className = 's'; b.setAttribute('aria-label', (o.s || o.p).lieu || o.p.nom); b.onclick = () => { E.son.touche(); if (o.s) M.aller(o.s.id); else petit(o.p); }; o.b = b; boite.append(b); }
}
const visibles = () => document.body.dataset.ecran === 'jeu' && !secretOuvert && !vuePetit && $('feuille').hidden;
function placer() {
  const oui = visibles(); boite.hidden = !oui; if (!oui) return; const fond = $('mot').hidden ? innerHeight : $('mot').getBoundingClientRect().top;
  for (const o of POINTS) { const q = M.ecran(...o.ou), x = o.s ? 30 : 28, v = q.devant && q.x > x && q.x < innerWidth - x && q.y > (innerWidth <= 560 ? 142 : 92) && q.y < fond - 26; o.b.hidden = !v; if (v) o.b.style.transform = `translate(${q.x.toFixed(1)}px, ${q.y.toFixed(1)}px)`; }
}
function marquer() { const v = vus(); for (const o of POINTS) o.b.classList.toggle('vu', o.s ? E.combien(o.s.id) > 0 : !!v[o.p.id]); }
function petit(p) {
  vuePetit = p; $('debout').hidden = true; aller(p.id); E.mot(p.texte, 'Continuer', () => { E.son.touche(); finPetit(); }); E.dire(p.texte); E.son.etrange();
  const v = vus(); if (!v[p.id]) { v[p.id] = 1; E.garder(CLE + '-journal', Object.assign(E.lire(CLE + '-journal'), { vus: v })); } marquer(); cadreMot();
}
/* la chose regardée reste au-dessus du bandeau */
const cadreMot = () => { if (vuePetit) { const t = $('mot').getBoundingClientRect().top; M.cadre({ x: 0, y: 60, w: innerWidth, h: Math.max(120, t - 66) }); } };
function finPetit() { const p = vuePetit; vuePetit = null; E.ajuster(); libre(); M.regarder(M.plat ? p.id : VUES[p.id].vers); const n = Object.keys(vus()).length, r = S.PETITS.length - n, t = r > 0 ? 'Encore ' + r + (r > 1 ? ' choses' : ' chose') + ' à trouver. Glisse pour regarder partout.' : 'Tu as tout trouvé dans la cabine !'; E.mot(t); E.dire(t); setTimeout(() => { if (!vuePetit && !secretOuvert && /^(Encore|Tu as tout)/.test($('motTexte').textContent)) E.mot(''); }, 5200); }
/* ---------- assis ou debout : le bouton arrive avec le premier secret ---------- */
function libre() { const d = M.siege > .5; M.asseoir(d ? 'debout' : 'assis'); M.plan(null); $('debout').hidden = !E.combien('siege'); $('debout').textContent = d ? 'S’asseoir' : 'Se lever'; }
$('debout').onclick = () => { E.son.touche(); const d = M.siege > .5; $('debout').disabled = true; M.asseoir(d ? 'assis' : 'debout', 0, d ? -.08 : -.22); M.ranger(d ? 0 : 1, 1500, () => { $('debout').disabled = false; libre(); }); };
addEventListener('resize', () => setTimeout(cadreMot, 120));

/* ---------- les gestes ---------- */
function gestes(e) {
  E = e; const { son, demander, reussir, aider, minute, noter, ajuster } = E, geste = $('geste');
  /** Des réponses écrites : une seule est juste (son aide est vide). Une erreur s'explique, et la partie continue. */
  function choisir(L, aides, apres) {
    let rate = 0; geste.innerHTML = '<div class="actes">' + L.map((t, i) => `<button type="button" class="gros" data-r="${i}">${t}</button>`).join('') + '</div>'; ajuster();
    geste.firstChild.onclick = ev => { const b = ev.target.closest('button'); if (!b || b.disabled) return; const i = +b.dataset.r; if (aides[i]) { if (!rate++) noter(false); b.disabled = true; son.non(); aider(aides[i]); return; } if (!rate) noter(true); son.bon(); $('aide').hidden = true; geste.innerHTML = ''; apres(i); };
  }
  const cube = k => '<svg viewBox="0 0 60 50" aria-hidden="true">' + ['<path d="M15 8v24h26M41 32v10M17 32v10" stroke="#fff" stroke-width="5" fill="none" stroke-linecap="round"/>', '<path d="M12 9h36v32H12zM12 25h36M26 17h8M26 33h8" stroke="#fff" stroke-width="4" fill="none" stroke-linecap="round"/>', '<circle cx="20" cy="17" r="7" fill="#fff"/><path d="M9 43q0-16 11-16t11 16" fill="#fff"/><circle cx="42" cy="17" r="7" fill="#fff"/><path d="M33 43q0-16 9-16t11 16" fill="#fff"/>', '<circle cx="30" cy="16" r="8" fill="#fff"/><path d="M16 44q0-18 14-18t14 18" fill="#fff"/>'][k] + '</svg>';
  /* le doigt vise-t-il cette case du calendrier ? la plus proche, si elle est assez près */
  const caseSous = (x, y) => { let m = -1, d = 1e9; for (let i = 0; i < 14; i++) { const p = M.ecran(...S.caseOu(i)), q = Math.hypot(p.x - x, p.y - y); if (q < d) { d = q; m = i; } } const a = M.ecran(...S.caseOu(0)), b = M.ecran(...S.caseOu(1)); return d < Math.max(24, Math.hypot(a.x - b.x, a.y - b.y) * .8) ? m : -1; };
  let ronds = []; const rond = (i, t) => { const r = document.createElement('b'); r.className = 'rondCase'; r.textContent = t; document.body.append(r); ronds.push([r, S.caseOu(i)]); E.ronds(); };
  E.ronds = () => { for (const [r, p] of ronds) { const q = M.ecran(...p); r.style.transform = `translate(${q.x.toFixed(1)}px, ${q.y.toFixed(1)}px)`; } }; E.effacer = () => { ronds.forEach(r => r[0].remove()); ronds = []; };

  return {
    siege(n) {
      if (E.niv === 0) {
        M.bouger(0); M.plan(vue('siege')); demander(n.q);
        choisir(n.choix, n.aides, () => {
          E.etape = 1; demander(n.q2); geste.innerHTML = '<div class="regle tire"><svg viewBox="0 0 48 48" width="42" height="42" aria-hidden="true">' + DESSINS.siege + '</svg><input id="tirer" type="range" min="0" max="100" value="0" step="1" aria-label="Faire glisser le siège du milieu"></div>'; ajuster(); const i = $('tirer'); let cran = 0, fini = false;
          const va = v => { if (fini) return; v = Math.max(0, Math.min(100, v)); i.value = v; M.bouger(v / 100); if (Math.floor(v / 12) !== cran) { cran = Math.floor(v / 12); son.fer(); } if (v > 45) M.plan(vue('range')); else M.plan(vue('siege')); if (v >= 97) { fini = true; i.disabled = true; M.bouger(1); son.craque(); M.gestes(null); minute(() => { M.plan(vue('coin')); $('question').textContent = 'Debout !'; geste.innerHTML = ''; ajuster(); minute(reussir, 1500); }, 1100); } };
          i.oninput = () => va(+i.value); M.gestes({ glisse: (dx, dy) => va(+i.value + (Math.abs(dx) > Math.abs(dy) ? Math.abs(dx) : Math.abs(dy)) * .34) });      // on peut aussi tirer le siège lui-même
        });
      } else if (E.niv === 1) {
        aller('coin'); demander(n.q); const plein = new Set(), noms = ['les sièges', 'les placards', 'deux personnes', 'une personne']; geste.innerHTML = '<div class="cubes" role="group" aria-label="Dix cubes d’un mètre">' + Array.from({ length: S.CUBES }, (_, i) => `<button type="button" data-c="${i}" aria-pressed="false" aria-label="Cube ${i + 1}"></button>`).join('') + '</div><p id="compte"></p>'; const dit = () => { $('compte').textContent = plein.size ? plein.size + ' pleins, ' + (S.CUBES - plein.size) + ' libres' : ''; }; ajuster();
        geste.firstChild.onclick = ev => { const b = ev.target.closest('button'); if (!b || E.etape) return; const c = +b.dataset.c; if (plein.has(c)) return; b.innerHTML = cube(plein.size); b.className = 'plein'; b.setAttribute('aria-pressed', 'true'); b.setAttribute('aria-label', noms[plein.size]); plein.add(c); son.touche(); dit(); if (plein.size === S.PRIS) { E.etape = 1; geste.querySelectorAll('.cubes button').forEach(x => { x.disabled = true; }); minute(() => demander(n.q2, n), 900); } };
      } else {
        let k = 0; const une = () => { const t = n.trois[k]; aller(t.vue); demander(k ? t.q : n.q); choisir(t.choix, t.aides, () => { $('question').textContent = E.insecable(t.oui); E.dire(t.oui); ajuster(); minute(() => { if (++k < n.trois.length) une(); else reussir(); }, 2600); }); }; une();
      }
    },
    calendrier(n) {
      if (E.niv === 0) {
        M.bouger(1); M.asseoir('debout', .1, -.1); M.plan(null); demander(n.q); geste.innerHTML = '<button type="button" id="indice" class="gros clair">Un indice</button>'; ajuster(); let faux = 0, aides = 0;
        const cible = () => { const p = M.ecran(-70.6, 154.5, S.CAL.z); return p; };
        $('indice').onclick = () => { son.touche(); aides++; if (M.plat) M.regarder('mur'); else M.regarder([-70.6, 156, S.CAL.z]); M.plan(aides > 1 ? vue('mur') : null); aider(aides > 1 ? 'Le voilà ! Touche-le.' : 'Il est par ici, sur le mur blanc.'); };
        tape = (x, y) => { const p = cible(); if (p.devant && Math.hypot(p.x - x, p.y - y) < Math.max(56, Math.min(innerWidth, innerHeight) * .15)) { tape = null; son.bon(); if (!faux) noter(true); geste.innerHTML = ''; $('aide').hidden = true; $('question').textContent = 'Le voilà !'; M.plan(vue('calendrier')); ajuster(); minute(reussir, 2600); } else { if (faux++ === 2) noter(false); son.non(); aider(n.aide0); } };
      } else {
        aller('calendrier'); demander(n.q); let rate = 0; const faits = new Set(); geste.innerHTML = E.niv === 1 ? '<p id="compte">0</p>' : ''; ajuster();
        tape = (x, y) => { const i = caseSous(x, y); if (i < 0 || faits.has(i)) return; const bon = E.niv === 1 ? S.barree(i) : S.CAL.cases[i] === S.CAL.sans; if (!bon) { if (!rate++) noter(false); son.non(); aider(n.aide0); return; } faits.add(i); $('aide').hidden = true; rond(i, E.niv === 1 ? faits.size : '24'); E.note(480 + faits.size * 50, 0, .14, .06);
          if (E.niv === 1) { $('compte').textContent = faits.size; if (faits.size === 8) { tape = null; if (!rate) noter(true); $('question').textContent = 'Huit jours !'; minute(reussir, 1500); } }
          else { tape = null; demander(n.q2); choisir(n.choix, n.aides, reussir); } };
      }
    },
    ordinateur(n) {
      const O = S.ordinateur(); let k = 0, rate = 0, lampes = false, chiffres = null, tic = 0, pause = false; aller('clavier'); demander(n.q);
      const deux = v => String(v).padStart(2, '0'), voir = faux => { const e = $('ecran'); if (!e) return; const c = v => (v + '--').slice(0, 2), t = lampes ? { prog: '88', verbe: '88', nom: '88' } : O; e.className = 'ecran' + (chiffres || lampes ? ' plein' : '') + (faux ? ' non' : ''); e.innerHTML = `<span>PROG <b>${c(t.prog)}</b></span><span>VERB <b>${c(t.verbe)}</b></span><span>NOUN <b>${c(t.nom)}</b></span><span class="r"><b>${(lampes ? ['+88888', '+88888', '+88888'] : chiffres || []).join(' ')}</b></span>`; if (M.montrer) M.montrer({ prog: c(t.prog), verbe: c(t.verbe), nom: c(t.nom), lignes: lampes ? ['+88888', '+88888', '+88888'] : chiffres || [], lampes }); };
      const TOUCHES = [['VERB', 1, 2], ['NOUN', 1, 4], ['+', 2, 1], ['7', 3, 1], ['8', 4, 1], ['9', 5, 1], ['CLR', 6, 1], ['ENTR', 7, 2], ['−', 2, 3], ['4', 3, 3], ['5', 4, 3], ['6', 5, 3], ['PRO', 6, 3], ['RSET', 7, 4], ['0', 2, 5], ['1', 3, 5], ['2', 4, 5], ['3', 5, 5], ['KEY REL', 6, 5]];
      const clavier = () => { geste.innerHTML = (n.table ? `<div class="table"><div><b>VERB 06</b> montre</div><div><b>NOUN 36</b> ton horloge</div><div><b>VERB 37</b> change de programme</div><div><b>NOUN 43</b> où nous sommes</div></div>` : '') + `<div class="ordi" translate="no"><div id="ecran" class="ecran" role="status"></div><div class="touches">${TOUCHES.map(([t, x, y]) => `<button type="button" data-t="${t}" class="${t.length > 1 ? 'm' : ''}" style="grid-column:${x};grid-row:${y} / span 2">${t}</button>`).join('')}</div></div>`; voir(); ajuster(); geste.querySelector('.touches').onclick = ev => { const b = ev.target.closest('button'); if (b) taper(b.dataset.t); }; };
      const heure = () => { const d = new Date(); return ['+000' + deux(d.getHours()), '+000' + deux(d.getMinutes()), '+0' + deux(d.getSeconds()) + '00']; };
      function taper(t) {
        const but = n.faire[k]; if (!but || pause) return; son.touche(); const r = O.taper(t); if (t !== 'ENTR') chiffres = null; voir(O.erreur); if (t !== 'ENTR') { $('aide').hidden = true; return; }
        const juste = r && (but.prog ? r.prog === but.prog : r.v === but.v && (!but.n || r.n === but.n)); if (!juste) { if (r && r.v === '37' && but.prog) { aider('Bien ! Il attend un nombre : 0, 0, puis ENTR.'); return; } if (!rate++) noter(false); son.non(); voir(true); aider(k ? n.aide1 : n.aide0); return; }
        if (r.v === '35') { lampes = true; [0, 1, 2, 3, 4, 5].forEach(i => E.note(500 + i * 130, i * .07, .16, .04, 'square')); } if (r.v === '06') chiffres = r.n === '36' ? heure() : ['+01332', '-16915', '+00000']; voir(); son.bon(); k++; if (r.v === '06' && r.n === '36') { clearInterval(tic); const j = E.jeton; tic = setInterval(() => { if (j !== E.jeton) { clearInterval(tic); return; } chiffres = heure(); voir(); }, 1000); }
        if (k < n.faire.length) { pause = true; const t = geste.querySelector('.table'); if (t) t.remove(); $('aide').hidden = true; $('question').textContent = E.insecable(n.oui); E.dire(n.oui); ajuster(); minute(() => { pause = false; demander(n.q2); }, 5200); return; }
        if (!rate) noter(true); $('aide').hidden = true; geste.querySelectorAll('button').forEach(b => { b.disabled = true; }); if (n.q3) minute(() => { geste.innerHTML = ''; demander(n.q3, n); }, 1500); else minute(reussir, 2300);
      }
      E.touches = t => { if (geste.querySelector('.touches')) taper(t); };
      if (n.choix) choisir(n.choix, n.aides, () => { demander(n.q2); clavier(); }); else clavier();
    } };
}
addEventListener('keydown', ev => { if (!secretOuvert || !E || !E.touches || !$('feuille').hidden) return; const t = /^\d$/.test(ev.key) ? ev.key : { v: 'VERB', n: 'NOUN', Backspace: 'CLR' }[ev.key] || (ev.key === 'Enter' && document.activeElement.tagName !== 'BUTTON' ? 'ENTR' : ''); if (t) E.touches(t); });

/* ---------- ouvrir : la 3D si l'appareil sait la faire, sinon les images ---------- */
function gl() { if (/[?&]sansgl/.test(location.search)) return false; try { return !!document.createElement('canvas').getContext('webgl2'); } catch (e) { return false; } }
async function ouvrir(cv, joueur, calme, o) {
  const avance = k => { const b = $('entrer'); if (b && b.disabled) b.style.background = `linear-gradient(90deg, #f6c85f ${Math.round(k * 100)}%, #e7e2d6 0)`; };
  const dire = { image: () => { o.image(); if (!M) return; secretOuvert = !$('secret').hidden; placer(); if (E.ronds) E.ronds(); }, tape: (x, y) => { if (secretOuvert && tape) tape(x, y); }, fige: () => !!vuePetit || secretOuvert && !(E.secret && E.secret.id === 'calendrier' && E.niv === 0) };
  let m = null; if (gl()) { try { m = await (await import('./cabine-monde.js')).ouvrir(cv, joueur, calme, dire, avance); } catch (e) { console.warn('3D impossible, on passe aux images : ' + e.message); const c = cv.cloneNode(false); cv.replaceWith(c); cv = c; } }
  if (!m) m = await (await import('./cabine-plat.js')).ouvrir(cv, joueur, calme, dire, avance);
  m.aller = id => { secretOuvert = true; dernier = id; o.touche(id); }; m.poser = id => { if (m.regarder) m.regarder(m.plat ? 'siege' : S.LISTE.find(s => s.id === id).ou); setTimeout(() => m.aller(id), 0); }; $('entrer').style.background = ''; return m;
}
const nettoyer = () => { tape = null; if (E.effacer) E.effacer(); E.touches = null; if (M.montrer) M.montrer(null); M.gestes(null); $('debout').hidden = true; vuePetit = null; boite.hidden = true; };
jouer({ cle: CLE, S, dessins: DESSINS, planche, ouvrir, gestes, vue: vue('accueil'), pret: m => { M = m; semer(); marquer(); $('entrer').addEventListener('click', () => setTimeout(() => { M.asseoir('assis', 0, -.02); libre(); }, 0)); }, nettoyer, occupe: () => !!vuePetit, repos: () => { secretOuvert = false; marquer(); const s = S.LISTE.find(x => x.id === dernier); libre(); if (s) { M.regarder(M.plat ? (M.siege > .5 ? 'coin' : 'siege') : s.ou); M.plan(null); } },
  enPlus: () => `<p class="petits"><b>Petites choses trouvées : ${Object.keys(vus()).length} sur ${S.PETITS.length}</b><br>Elles brillent dans la cabine. Regarde aussi derrière toi !</p>`,
  mots: { plan: 'Les secrets de la cabine', retour: 'Retour dans la cabine', suite: 'Continuer la visite', carnet: 'Mon carnet de bord', ou: 'Que veux-tu chercher ?', revoila: 'Te revoilà à bord ! Glisse pour regarder partout.', marche: 'Glisse pour regarder partout. Touche ce qui brille !', conseil: 'Regarde bien partout : derrière un point d’interrogation, il y a un secret.', trouves: (n, t) => `Te revoilà ! Déjà ${n} ${n > 1 ? 'secrets' : 'secret'} sur ${t}. Chaque secret va aussi plus loin.`, sans: 'La cabine n’a pas pu s’ouvrir. Vérifie la connexion, puis recharge la page.' } });
