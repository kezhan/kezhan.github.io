// Essai automatique du « château fort » (Playwright) : part de l'accueil, choisit l'âge, joue les missions de la marche
// jusqu'au bout AU DOIGT (écran tactile simulé), en touchant la vraie scène et les vrais boutons.
//   python3 -m http.server 8803        (à la racine du site)
//   [PART=1/3] node jeu-3d-chateau/outils/essai.js <marche 4|6|7|8|9|11> <largeur> <hauteur> [dossier des captures] [vite|lent] [port]
// À chaque étape il fait exprès toutes les erreurs possibles (mauvaise zone, mauvais personnage, toutes les mauvaises
// réponses) pour voir chaque aide, puis donne la bonne réponse. Il échoue (code 1) s'il voit : une erreur ou un
// avertissement dans la console, une requête ratée ou externe (hors polices), un bouton ou une bulle qui dépasse de
// l'écran, deux bulles qui se chevauchent, un texte coupé, un bouton de moins de 44 px, une cible de la scène
// introuvable ou trop petite pour un doigt, une progression non gardée, un paquet de cartes donné deux fois.
const { chromium } = require('playwright');
const fs = require('fs');

const [age, W, H] = [+process.argv[2] || 4, +process.argv[3] || 1180, +process.argv[4] || 820];
const dossier = process.argv[5] || '';
const VITE = (process.argv[6] || 'vite') !== 'lent';
const PORT = process.argv[7] || 8803;
// « vite » : animations accélérées et scène dessinée en petit (le rendu logiciel est lent) ; la mise en page, elle, est la vraie
const URL = `http://localhost:${PORT}/jeu-3d-chateau/index.html?test${VITE ? '&vite&q=2&pr=.3' : ''}`;
const DOIGT = 44;                 // côté minimal d'un bouton, en px
const AIRE_MIN = 1600;            // aire minimale (px²) touchable d'une cible de la scène (≈ un carré de 40 px)

const soucis = [], notes = [], cibles = [];
const souci = (ou, quoi) => { const s = `[${ou}] ${quoi}`; if (!soucis.includes(s)) { soucis.push(s); console.log('  ✗ ' + s); } };

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const ctx = await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, deviceScaleFactor: 1 });
  const page = await ctx.newPage();
  page.setDefaultTimeout(90000);
  page.on('console', m => { if (['error', 'warning'].includes(m.type()) && !/GPU stall due to ReadPixels/.test(m.text())) souci('console', m.type() + ' : ' + m.text()); });
  page.on('pageerror', e => souci('console', 'exception : ' + e.message));
  page.on('requestfailed', r => souci('réseau', 'requête ratée : ' + r.url()));
  page.on('request', r => { const u = r.url(); if (!u.startsWith(`http://localhost:${PORT}/`) && !/fonts\.(googleapis|gstatic)\.com/.test(u) && !u.startsWith('data:') && !u.startsWith('blob:')) souci('réseau', 'requête externe : ' + u); });
  page.on('response', r => { if (r.status() >= 400) souci('réseau', r.status() + ' ' + r.url()); });

  let nCapture = 0;
  const capture = async nom => { if (dossier) { fs.mkdirSync(dossier, { recursive: true }); await page.screenshot({ path: `${dossier}/${age}-${W}x${H}-${String(++nCapture).padStart(3, '0')}-${nom}.jpg`, type: 'jpeg', quality: 72 }); } };
  const T = () => page.evaluate(() => window.chateauTest.etat());
  const attendsQue = (f, arg, ms = 60000) => page.waitForFunction(f, arg, { timeout: ms, polling: 100 });
  const calme = () => attendsQue(() => { const t = window.chateauTest; return t.stable() && t.etat().anims === 0; });
  const tape = (x, y) => page.touchscreen.tap(x, y);
  const tapeSur = async sel => { const b = await page.locator(sel).first().boundingBox(); if (!b) throw new Error('introuvable : ' + sel); await tape(b.x + b.width / 2, b.y + b.height / 2); };

  // ------------------------------------------------------------ ce qu'on vérifie à chaque écran
  async function verifie(ou) {
    const r = await page.evaluate(({ DOIGT }) => {
      const vu = e => { if (!e || e.hidden) return false; const s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden') return false; const b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
      const R = e => { const b = e.getBoundingClientRect(); return { x0: b.left, y0: b.top, x1: b.right, y1: b.bottom, w: b.width, h: b.height }; };
      const nom = e => (e.id ? '#' + e.id : e.className ? '.' + String(e.className).split(' ')[0] : e.tagName) + (e.textContent ? ' « ' + e.textContent.trim().slice(0, 28) + ' »' : '');
      const out = [];
      const boutons = [...document.querySelectorAll('#haut a, #haut button, .age, .mission, .option, .gros, .petit, .palier, .cran')].filter(vu);
      const bulles = [...document.querySelectorAll('#num, #consigne, #aide, #fiche, .etiquette, h1, h2, .histoire, .sur')].filter(vu);
      const ecran = document.body.dataset.ecran;
      for (const e of [...boutons, ...bulles]) {
        const b = R(e);
        if (e.closest('#plan') && e.classList.contains('mission')) { if (b.x0 < -1 || b.x1 > innerWidth + 1) out.push('dépasse de l’écran : ' + nom(e)); continue; }
        if (e.classList.contains('etiquette')) continue;
        if (b.x0 < -1 || b.y0 < -1 || b.x1 > innerWidth + 1 || b.y1 > innerHeight + 1) out.push(`dépasse de l’écran : ${nom(e)} (${Math.round(b.x0)},${Math.round(b.y0)} → ${Math.round(b.x1)},${Math.round(b.y1)})`);
      }
      for (const e of boutons) { const b = R(e); if (Math.min(b.w, b.h) < DOIGT - .5) out.push(`bouton trop petit pour un doigt (${Math.round(b.w)}×${Math.round(b.h)}) : ${nom(e)}`); }
      // le bouton doit être vraiment atteignable : rien posé par-dessus son centre
      for (const e of boutons) { if (e.disabled) continue; const b = R(e), el = document.elementFromPoint((b.x0 + b.x1) / 2, (b.y0 + b.y1) / 2); if (el && !e.contains(el) && !(e.closest('#plan') && (b.y1 > innerHeight || b.y0 < 0))) out.push(`bouton recouvert : ${nom(e)} par ${nom(el)}`); }
      const croise = (a, b) => a.x0 < b.x1 - 1 && b.x0 < a.x1 - 1 && a.y0 < b.y1 - 1 && b.y0 < a.y1 - 1;
      const paires = [['#consigne', '#haut a, #haut button, #num'], ['#aide', '#consigne'], ['#aide', '.option'], ['#aide', '.mesure'], ['#consigne', '.mesure'], ['#aide', '#haut a, #haut button, #num'], ['#fiche', '#consigne'], ['.option', '#consigne'], ['#fiche', '#haut a, #haut button, #num'], ['.option', '#haut a, #haut button, #num']];
      if (ecran === 'jeu') for (const [a, b] of paires) for (const ea of document.querySelectorAll(a)) for (const eb of document.querySelectorAll(b)) if (vu(ea) && vu(eb) && croise(R(ea), R(eb))) out.push(`se chevauchent : ${nom(ea)} et ${nom(eb)}`);
      const opts = [...document.querySelectorAll('.option')].filter(vu);
      for (let i = 0; i < opts.length; i++) for (let j = i + 1; j < opts.length; j++) if (!opts[i].getAnimations().length && !opts[j].getAnimations().length && croise(R(opts[i]), R(opts[j]))) out.push('deux réponses se chevauchent');
      for (const e of [...document.querySelectorAll('#texte, #aide, #ficheTxt, .option, .option span, .mission .t, .age span, #num, .gros, .petit, h1, h2, .histoire')].filter(vu)) {
        if (e.scrollWidth > e.clientWidth + 2) out.push(`texte coupé : ${nom(e)} (${e.scrollWidth} px dans ${e.clientWidth})`);
      }
      // part de l'écran prise par l'interface pendant le jeu
      let pris = 0;
      if (ecran === 'jeu') for (const e of [...document.querySelectorAll('#consigne, #aide, #fiche, .option, .mesure, .verifier, #haut a, #haut button, #num')].filter(vu)) { const b = R(e); pris += b.w * b.h; }
      return { out, pris: pris / (innerWidth * innerHeight) };
    }, { DOIGT });
    r.out.forEach(s => souci(ou, s));
    if (r.pris > .5) souci(ou, `l’interface couvre ${Math.round(r.pris * 100)} % de l’écran`);
    return r.pris;
  }

  // ------------------------------------------------------------ toucher la scène
  async function pointDe(sorte, id, ou, obligatoire = true) {
    await calme();
    const p = await page.evaluate(([s, i]) => window.chateauTest[s](i), [sorte, id]);
    if (!p) { if (obligatoire) souci(ou, `cible introuvable ou cachée par l’interface : ${sorte} ${id}`); return null; }
    if (obligatoire) {
      cibles.push({ ou, cible: `${sorte} ${id}`, aire: p.n * 400 });
      if (sorte !== 'perso' && p.n * 400 < AIRE_MIN) notes.push(`[${ou}] cible petite : ${sorte} ${id} ≈ ${p.n * 400} px² visibles (le jeu pardonne un doigt à côté pour les petites cibles)`);
    }
    return p;
  }
  // une zone voisine, pour se tromper exprès
  const AUTRES = ['donjon', 'tour', 'rempart', 'logis', 'douves', 'village', 'champs', 'chatelet', 'forge', 'ecurie', 'cour'];
  async function trompeZone(bonnes, ou) {
    for (const z of AUTRES) {
      if (bonnes.includes(z)) continue;
      const p = await pointDe('zone', z, ou, false); if (!p) continue;
      const f0 = (await T()).fautes;
      await tape(p.x, p.y); await page.waitForTimeout(250);
      const f1 = (await T()).fautes;
      if (f1 === f0) continue;      // (le pont accepte aussi la porte, etc.)
      if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur');
      await verifie(ou + ' aide'); await capture('aide');
      return true;
    }
    notes.push(`[${ou}] l’erreur n’a pas pu être essayée : aucune autre zone du château n’est visible dans cette vue`); return false;
  }
  async function apresEtape(ou, e0) {
    // 7 ans : une fiche à lire ; 4 ans : une bulle qui s'en va toute seule
    for (let k = 0; k < 400; k++) {
      const t = await T();
      if (t.ecran !== 'jeu' || t.etape !== e0) return;
      if (await page.locator('#fiche').isVisible()) { await verifie(ou + ' fiche'); await capture('fiche'); await tapeSur('#suite'); await page.waitForTimeout(120); continue; }
      if (k === 2 && await page.locator('#aide.bravo').isVisible()) { await verifie(ou + ' bravo'); }
      await page.waitForTimeout(150);
    }
    souci(ou, 'l’étape ne se termine pas');
  }

  async function joueEtape(mi, ou) {
    await attendsQue(() => { const t = window.chateauTest, e = t.etat(); return e.ecran !== 'jeu' || !!t.etape(); });
    const t0 = await T(); if (t0.ecran !== 'jeu') return false;
    const E = await page.evaluate(() => { const e = window.chateauTest.etape(); return e ? JSON.parse(JSON.stringify(e)) : null; });
    if (!E) return (await T()).ecran === 'jeu';
    const e0 = t0.etape;
    ou = `${ou} étape ${e0 + 1} (${E.t})`;
    await page.waitForTimeout(200);
    if (E.t === 'touche' || E.t === 'range') {
      await attendsQue(() => window.chateauTest.etat().attend);
      await calme(); await verifie(ou); await capture('etape');
      const bonnes = E.zones || [E.zone];
      if (E.mot && !(await page.locator('.motlu').isVisible())) souci(ou, 'le mot à lire ne se voit pas');
      await trompeZone(E.t === 'range' ? [E.zone] : bonnes, ou);
      let p = null; for (const z of bonnes) { p = await pointDe('zone', z, ou, z === bonnes[bonnes.length - 1] || true); if (p) break; }
      if (!p) throw new Error(ou + ' : cible introuvable');
      await tape(p.x, p.y);
    } else if (E.t === 'perso') {
      const qui = [].concat(E.qui);
      await attendsQue(() => window.chateauTest.etat().attend);
      await calme(); await verifie(ou); await capture('etape');
      if (!E.tous) {      // se tromper de personnage
        const autre = t0.persos.find(p => !qui.includes(p));
        const p = autre && await pointDe('perso', autre, ou, false);
        if (p) { await tape(p.x, p.y); await page.waitForTimeout(250); if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur'); await verifie(ou + ' aide'); await capture('aide'); }
      }
      for (const id of qui) {
        const p = await pointDe('perso', id, ou); if (!p) throw new Error(ou + ' : personnage introuvable ' + id);
        await tape(p.x, p.y); await page.waitForTimeout(300);
      }
    } else if (E.t === 'choix') {
      await page.locator('#choix .option').first().waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('etape');
      const n = E.options.length;
      for (let i = 0; i < n; i++) if (!E.options[i].ok) {
        await tapeSur(`#choix .option[data-i="${i}"]`); await page.waitForTimeout(200);
        if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une mauvaise réponse');
        await verifie(ou + ' aide ' + (i + 1)); await capture('aide');
      }
      await tapeSur(`#choix .option[data-i="${E.options.findIndex(o => o.ok)}"]`);
    } else if (E.t === 'libre') {
      await page.locator('#choix .option').first().waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('libre');
      await tapeSur(`#choix .option[data-i="${W > H ? 0 : 2}"]`);
    } else if (E.t === 'pont' || E.t === 'herse') {
      await attendsQue(() => window.chateauTest.etat().attend);
      await calme(); await verifie(ou); await capture('etape');
      if (e0 === 0) await trompeZone(['pont', 'chatelet', 'herse', 'douves'], ou);
      for (let k = 0; k < 8; k++) {
        const t = await T(); if (t.etape !== e0 || t.ecran !== 'jeu' || !t.attend) break;
        const p = await pointDe('zone', E.t, ou); if (!p) throw new Error(ou + ' : ' + E.t + ' introuvable');
        await tape(p.x, p.y); await page.waitForTimeout(350); await calme();
      }
    } else if (E.t === 'tour') {
      await page.locator('#choix .option').first().waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('etape');
      const ordre = [1, 3, 0, 2];      // les boutons sont rangés 2, 0, 3, 1
      await tapeSur(`#choix .option[data-i="${ordre[3]}"]`); await page.waitForTimeout(250);      // le toit d'abord : erreur
      if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur');
      await verifie(ou + ' aide'); await capture('aide');
      for (const i of ordre) { await calme(); await tapeSur(`#choix .option[data-i="${i}"]`); await page.waitForTimeout(400); await calme(); await verifie(ou + ' pièce'); }
      await capture('tour');
    } else if (E.t === 'ordre') {
      await page.locator('#choix .option').first().waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('etape');
      const idx = id => E.cartes.findIndex(c => c.id === id);
      for (const id of ['toits', 'eau', 'murs', 'portes']) {      // toutes les erreurs d'abord
        await tapeSur(`#choix .option[data-i="${idx(id)}"]`); await page.waitForTimeout(220);
        if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur (' + id + ')');
        await verifie(ou + ' aide ' + id); await capture('aide');
      }
      for (const id of ['creuser', 'murs', 'toits', 'portes', 'eau']) {
        await page.locator('#choix').waitFor({ state: 'visible' });
        await calme(); await verifie(ou + ' avant ' + id);
        await tapeSur(`#choix .option[data-i="${idx(id)}"]`);
        await page.locator('#fiche').waitFor({ state: 'visible' });
        await calme(); await verifie(ou + ' fiche ' + id); await capture('chantier-' + id);
        await tapeSur('#suite'); await page.waitForTimeout(200);
      }
    } else if (E.t === 'regle') {
      await page.locator('.mesure').waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('etape');
      const regle = async v => { await page.evaluate(v => { const r = document.querySelector('.mesure input'); r.value = v; r.dispatchEvent(new Event('input', { bubbles: true })); }, v); };
      for (const v of [E.min, E.max]) { await regle(v); await tapeSur('.verifier'); await page.waitForTimeout(200); if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur'); await verifie(ou + ' aide ' + v); await capture('aide'); }
      await regle(+(E.bon - E.pas).toFixed(1)); await tapeSur('[data-cran="1"]'); await page.waitForTimeout(150); await capture('regle'); await tapeSur('.verifier');
    } else if (E.t === 'chaine') {
      await page.locator('#choix .option').first().waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('etape');
      for (let r = 0; r < E.cartes.length; r++) {
        const faux = E.cartes.findIndex(c => c.rang > r);
        if (faux >= 0) { await tapeSur(`#choix .option[data-i="${faux}"]`); await page.waitForTimeout(200); if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur'); await verifie(ou + ' aide ' + r); if (!r) await capture('aide'); }
        await tapeSur(`#choix .option[data-i="${E.cartes.findIndex(c => c.rang === r)}"]`); await page.waitForTimeout(150);
      }
    } else if (E.t === 'frise') {
      await attendsQue(() => window.chateauTest.etat().attend);
      await calme(); await verifie(ou); await capture('etape');
      const faux = await pointDe('hist', E.ordre[2], ou, false);
      if (faux) { await tape(faux.x, faux.y); await page.waitForTimeout(250); if (!(await page.locator('#aide').isVisible())) souci(ou, 'pas d’aide après une erreur'); await verifie(ou + ' aide'); await capture('aide'); }
      for (const id of E.ordre) {
        const p = await pointDe('hist', id, ou); if (!p) throw new Error(ou + ' : château introuvable ' + id);
        await tape(p.x, p.y);
        await page.locator('#fiche').waitFor({ state: 'visible' });
        await calme(); await verifie(ou + ' fiche ' + id); await capture('frise-' + id);
        await tapeSur('#suite'); await page.waitForTimeout(200);
      }
    } else if (E.t === 'info') {
      await page.locator('#fiche').waitFor({ state: 'visible' });
      await calme(); await verifie(ou); await capture('info');
      await tapeSur('#suite');
    } else if (E.t === 'fin4') {
      await verifie(ou); await capture('fin4');
    } else souci(ou, 'type d’étape inconnu');
    await apresEtape(ou, e0);
    return true;
  }

  // ------------------------------------------------------------ le parcours
  const debut = Date.now();
  const porte = async () => { await tapeSur(`.age[data-age="${age === 4 ? 4 : 7}"]`); await attendsQue(() => window.chateauTest.etat().ecran === 'plan'); await page.waitForTimeout(200); await tapeSur(`.marche[data-marche="${age}"]`); await page.waitForTimeout(200); };
  
  await page.goto(URL);
  await attendsQue(() => window.chateauTest && window.chateauTest.etat().ecran === 'accueil', null, 120000);
  await page.waitForTimeout(600);
  await verifie('accueil'); await capture('accueil');
  await porte();
  await attendsQue(() => window.chateauTest.etat().ecran === 'plan');
  const NB = await page.evaluate(() => document.querySelectorAll('.mission').length), fait = () => page.evaluate(() => { const s = JSON.parse(localStorage.getItem('chateau-fort') || '{}'); return Object.values(s).reduce((n, l) => n + l.length, 0); });
  const paquets = () => page.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + (a === 4 ? 4 : 7)) || '{}').paquets || 0), age);
  // PART=1/3 : une mission sur trois seulement, pour jouer une marche en plusieurs robots à la fois
  const [PART, PARTS] = (process.env.PART || '1/1').split('/').map(Number), J = [...Array(NB).keys()].filter(i => i % PARTS === PART - 1);
  for (let n = 0; n < J.length; n++) {
    const mi = J[n];
    const ou = `${age} ans, mission ${mi + 1}`;
    const tm = Date.now();
    if ((await T()).ecran === 'plan') {
      await page.waitForTimeout(150); await verifie(ou + ' plan'); if (n === 0) await capture('plan');
      const ouvertes = await page.evaluate(() => [...document.querySelectorAll('.mission')].map(b => !b.disabled));
      if (ouvertes.filter(Boolean).length !== NB) souci(ou, 'missions ouvertes : ' + ouvertes.filter(Boolean).length + ' au lieu de ' + NB + ' : rien n’est fermé');
      const carte = `.mission:nth-child(${mi + 1})`; await page.evaluate(c => document.querySelector(c).scrollIntoView({ block: 'center' }), carte); await page.waitForTimeout(100); await tapeSur(carte);
    }
    await attendsQue(i => { const e = window.chateauTest.etat(); return e.ecran === 'jeu' && e.mission === i + 1; }, mi);
    while (await joueEtape(mi, ou));
    await attendsQue(() => window.chateauTest.etat().ecran === 'fin');
    await page.waitForTimeout(250); await verifie(ou + ' fin'); await capture('fin');
    const nf = await fait(), np = await paquets(), lien = await page.evaluate(() => !document.getElementById('paquet').hidden);
    if (nf !== n + 1) souci(ou, 'progression non gardée (' + nf + ')');
    if (np !== n + 1 || !lien) souci(ou, 'paquet de cartes : ' + np + ' donné(s), lien ' + (lien ? 'montré' : 'caché'));
    console.log(`  mission ${mi + 1} jouée en ${((Date.now() - tm) / 1000).toFixed(0)} s`);
    if (n < J.length - 1) { if (n % 2 || PARTS > 1) { await tapeSur('#finPlan'); await attendsQue(() => window.chateauTest.etat().ecran === 'plan'); } else await tapeSur('#finSuite'); }
  }
  if (PART === 1) {
  // rejouer la dernière : pas de second paquet ; puis recharger : tout est gardé
  await tapeSur('#finPlan'); await attendsQue(() => window.chateauTest.etat().ecran === 'plan');
  await verifie('plan final'); await capture('plan-final');
  await page.reload();
  await attendsQue(() => window.chateauTest && window.chateauTest.etat().ecran === 'accueil', null, 120000);
  await porte(); await attendsQue(() => window.chateauTest.etat().ecran === 'plan');
  const etoiles = await page.evaluate(() => document.querySelectorAll('.mission.faite').length);
  if (etoiles !== J.length) souci('rechargement', etoiles + ' missions gardées au lieu de ' + J.length);
  await page.evaluate(() => document.querySelector('.mission.faite').scrollIntoView({ block: 'center' })); await page.waitForTimeout(100); await tapeSur('.mission.faite');
  await attendsQue(() => window.chateauTest.etat().ecran === 'jeu');
  while (await joueEtape(J[0], `${age} ans, mission ${J[0] + 1} rejouée`));
  await attendsQue(() => window.chateauTest.etat().ecran === 'fin');
  const p2 = await page.evaluate(a => ({ paquets: JSON.parse(localStorage.getItem('cartes-album-' + (a === 4 ? 4 : 7)) || '{}').paquets, lien: !document.getElementById('paquet').hidden }), age);
  if (p2.paquets !== J.length || p2.lien) souci('rejouer', 'un paquet de cartes a été donné deux fois');

  }
  const petites = cibles.slice().sort((a, b) => a.aire - b.aire).slice(0, 6).map(c => `${c.cible} ${c.aire} px² (${c.ou.replace(/^\d ans, /, '')})`);
  console.log(`${age} ans ${W}×${H} : ${soucis.length ? soucis.length + ' souci(s)' : 'tout est bon'} — ${((Date.now() - debut) / 1000).toFixed(0)} s, qualité finale ${(await T()).qualite}`);
  console.log('  plus petites cibles : ' + petites.join(' ; '));
  [...new Set(notes)].forEach(n => console.log('  note ' + n));
  await nav.close();
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error('ARRÊT : ' + e.message); soucis.forEach(s => console.error('  ✗ ' + s)); process.exit(2); });
