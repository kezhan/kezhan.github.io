// Mission fusée — l'essai complet : joue vraiment les huit missions d'un âge, de l'accueil jusqu'à la dernière,
// avec une erreur volontaire à chaque sorte d'étape, et vérifie qu'il n'y a ni erreur console, ni débordement.
//   python3 -m http.server 8765   (à la racine du site)
//   node jeu-3d-fusee/outils/essai.js <âge 4|7> [largeur] [hauteur] [dossier des captures] [vite] [tactile 0|1]
const { chromium } = require('playwright');
const fs = require('fs');
const [, , AGE = '4', W = '1180', H = '820', DOS = '', VITE = '2.5', TACTILE = '0'] = process.argv;
const URL = (process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/') + `?q=${process.env.FUSEE_Q || 0}&vite=${VITE}` + (process.env.FUSEE_PLUS || '');
const pause = ms => new Promise(r => setTimeout(r, ms));
const soucis = [], notes = [];
const souci = t => { soucis.push(t); console.log('  !! ' + t); };

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const ctx = await nav.newContext({ viewport: { width: +W, height: +H }, hasTouch: TACTILE === '1', reducedMotion: process.env.FUSEE_CALME ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.on('console', m => { const t = m.text(); if ((m.type() === 'error' || m.type() === 'warning') && !/ReadPixels|GPU stall/i.test(t)) souci('console ' + m.type() + ' : ' + t); });
  p.on('pageerror', e => souci('erreur de page : ' + e.message + '\n' + e.stack));
  p.on('requestfailed', r => souci('requête ratée : ' + r.url()));
  p.on('request', r => { const u = r.url(); if (!/^http:\/\/localhost|^data:|^blob:|fonts\.(googleapis|gstatic)\.com/.test(u)) souci('requête externe : ' + u); });
  await p.goto(URL);
  await p.waitForFunction(() => window.__jeu && document.body.dataset.ecran === 'accueil', null, { timeout: 60000 });
  // on compte les paquets de cartes donnés
  await p.evaluate(() => { window.__dons = []; if (window.Paquet) { const d = window.Paquet.donner.bind(window.Paquet); window.Paquet.donner = (a, r) => { window.__dons.push(a + ':' + r); return d(a, r); }; } });
  let nCap = 0;
  const capture = async nom => { if (!DOS) return; fs.mkdirSync(DOS, { recursive: true }); await p.screenshot({ path: `${DOS}/${String(++nCap).padStart(3, '0')}-${nom}.png` }); };
  /** Rien ne dépasse de l'écran : ni la page, ni un bouton visible. */
  const cadre = async ou => {
    const r = await p.evaluate(() => {
      const mal = [], d = document.documentElement;
      if (d.scrollWidth > innerWidth + 1 || d.scrollHeight > innerHeight + 1) mal.push(`page ${d.scrollWidth}x${d.scrollHeight}`);
      for (const e of document.querySelectorAll('button, a, #consigne, #aide, #tableau, #viseur, #glisse, .carte')) {
        if (!e.offsetParent && getComputedStyle(e).position !== 'fixed') continue;
        const b = e.getBoundingClientRect(); if (!b.width || getComputedStyle(e).visibility === 'hidden') continue;
        if (b.left < -1 || b.top < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1) mal.push(`${e.id || e.className || e.tagName} [${Math.round(b.left)},${Math.round(b.top)},${Math.round(b.right)},${Math.round(b.bottom)}]`);
      }
      // la consigne ne passe pas sous la barre du haut
      const c = document.getElementById('consigne');
      if (c && !c.hidden && c.offsetParent) { const cb = c.getBoundingClientRect(); for (const e of document.querySelectorAll('#haut > :not(.pousse)')) { if (e.hidden) continue; const b = e.getBoundingClientRect(); if (b.width && cb.left < b.right - 2 && cb.right > b.left + 2 && cb.top < b.bottom - 2 && cb.bottom > b.top + 2) mal.push('consigne sous ' + (e.id || e.tagName)); } }
      return mal;
    });
    if (r.length) souci(`débordement (${ou}) : ` + r.join(' ; '));
  };
  const touche = async (x, y) => { if (TACTILE === '1') await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); };
  /** Un vrai clic (ou un vrai toucher) au milieu de l'élément, là où il est à l'écran ; il doit être celui du dessus. */
  const clic = async sel => {
    const b = await p.evaluate(s => { const e = document.querySelector(s); if (!e) return null; const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, h = document.elementFromPoint(x, y); return { x, y, dessus: !!h && (h === e || e.contains(h)) }; }, sel);
    if (!b) return souci('introuvable : ' + sel);
    if (!b.dessus) souci('recouvert par autre chose : ' + sel);
    await touche(b.x, b.y);
  };
  const vu = sel => p.evaluate(s => { const e = document.querySelector(s); return !!e && !e.hidden && !!e.offsetParent && !e.closest('[hidden]'); }, sel);
  const etat = () => p.evaluate(() => ({ ecran: __jeu.ecran, etape: __jeu.etat.etape, attente: __jeu.etat.attente, erreurs: __jeu.etat.erreurs, aide: !document.getElementById('aide').hidden && !document.getElementById('aide').classList.contains('bien'), aideTxt: document.getElementById('aide').textContent, txt: document.getElementById('texte').textContent }));
  let aides = 0;
  const aideVue = async (quoi, conseil = false) => { await pause(250); const e = await etat(); if (conseil) e.aide = await vu('#aide'); if (e.aide) aides++; if (!e.aide) souci(`pas d'aide après l'erreur volontaire (${quoi})`); else notes.push(`  erreur « ${quoi} » → aide : ${e.aideTxt}`); await capture('aide-' + quoi.replace(/[^a-z0-9]+/gi, '-')); await cadre('aide ' + quoi); };

  await capture('accueil'); await cadre('accueil');
  await clic(`.age[data-age="${AGE}"]`);
  await p.waitForFunction(() => __jeu.ecran === 'plan');
  await pause(600); await capture('plan'); await cadre('plan');
  const verrou = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.disabled));
  if (verrou.join() !== 'false,true,true,true,true,true,true,true') souci('plan : au départ, seule la mission 1 devrait être ouverte : ' + verrou);

  for (let m = 1; m <= 8; m++) {
    const t0 = Date.now(); aides = 0;
    if (m === 1) await clic('.mission:not([disabled])');
    await p.waitForFunction(n => __jeu.ecran === 'jeu' && __jeu.mission === n - 1, m, { timeout: 20000 });
    console.log(`— ${AGE} ans, mission ${m}`);
    const fautes = new Set(); let etapeVue = '', dernier = Date.now(), tenues = new Set(), consignes = new Set();
    const tiens = async (k, v) => { if (v && !tenues.has(k)) { await p.keyboard.down(k); tenues.add(k); } if (!v && tenues.has(k)) { await p.keyboard.up(k); tenues.delete(k); } };
    const faute = k => { if (fautes.has(k)) return false; fautes.add(k); return true; };
    while (true) {
      const e = await etat();
      if (e.ecran === 'fin') break;
      if (e.ecran !== 'jeu') { souci('écran inattendu : ' + e.ecran); break; }
      if (Date.now() - t0 > 600000) { souci(`mission ${m} : bloquée à l'étape « ${e.etape} » (${e.attente})`); await capture('bloque'); break; }
      if (e.txt && !consignes.has(e.txt)) { consignes.add(e.txt); notes.push(`  consigne : ${e.txt}`); }
      if (e.etape !== etapeVue) { etapeVue = e.etape; await pause(700); await capture(`m${m}-${e.etape || 'debut'}`); await cadre(`m${m} ${e.etape}`); }
      // ---- des réponses à choisir
      if (await vu('#choix .option')) {
        if (await vu('#choix .option[data-ok="1"]:not(.oui)')) {
          if (faute('choix') && await vu('#choix .option[data-ok="0"]:not(.non)')) { await clic('#choix .option[data-ok="0"]:not(.non)'); await aideVue('mauvaise réponse'); await pause(300); }
          await capture(`m${m}-choix`); await cadre(`m${m} choix`);
          await clic('#choix .option[data-ok="1"]');
        }
        await pause(400); continue;
      }
      // ---- le pavé du compte à rebours
      if (e.attente === 'pave') {
        const n = +e.etape.split('-')[1];
        if (n === 10 && faute('pave10')) { await clic('.chiffre[data-n="3"]'); await aideVue('compte : 3 au lieu de 10'); }
        if (n === 6 && faute('pave6')) { await clic('.chiffre[data-n="2"]'); await aideVue('compte : 2 au lieu de 6'); }
        await clic(`.chiffre[data-n="${n}"]`); await p.waitForFunction(k => __jeu.etat.etape !== 'compte-' + k, n, { timeout: 8000 }).catch(() => {}); continue;
      }
      // ---- des curseurs
      if (e.etape === 'panneaux' && await vu('#suite')) {
        if (faute('panneaux')) { await clic('#suite'); await aideVue('panneaux de travers'); await pause(400); continue; }
        await p.evaluate(() => { const c = document.getElementById('curseur'); c.value = 48; c.dispatchEvent(new Event('input')); }); await pause(500); await capture(`m${m}-panneaux-bons`); await clic('#suite'); await pause(500); continue;
      }
      if (e.etape === 'distance' && await vu('#suite')) {
        if (faute('distance')) { await clic('#suite'); await aideVue('Lune trop près'); await pause(400); continue; }
        await p.evaluate(() => { const c = document.getElementById('curseur'); c.value = 30; c.dispatchEvent(new Event('input')); }); await pause(1500); await capture(`m${m}-distance-30`); await clic('#suite'); await pause(500); continue;
      }
      if (await vu('#bAllumer')) {
        if (faute('poussee')) { await clic('#bAllumer'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 20000 }).catch(() => {}); await aideVue('poussée trop faible'); continue; }
        if (faute('poussee2')) { await p.evaluate(() => { const c = document.getElementById('curseur'); c.value = 250; c.dispatchEvent(new Event('input')); }); await clic('#bAllumer'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 20000 }).catch(() => {}); await aideVue('moteurs à fond sans appoint'); continue; }
        await clic('#bAppoint'); await pause(400); await capture(`m${m}-pret`); await clic('#bAllumer'); await pause(800); continue;
      }
      if (await vu('#bLacher')) {
        if (e.etape === 'coiffe') { await clic('#bLacher'); await pause(500); continue; }
        if (faute('lacher')) { await clic('#bLacher'); await aideVue('lâché trop tôt'); }
        if (await p.evaluate(() => __jeu.etat.res <= .08)) { await clic('#bLacher'); await pause(400); } else await pause(150);
        continue;
      }
      if (await vu('#v28000')) {
        if (faute('v10000')) { await clic('#v10000'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 30000 }).catch(() => {}); await aideVue('10 000 km/h'); await pause(1500); continue; }
        if (faute('v20000')) { await clic('#v20000'); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 30000 }).catch(() => {}); await aideVue('20 000 km/h'); await pause(1500); continue; }
        await clic('#v28000'); await pause(3000); await capture(`m${m}-orbite`); continue;
      }
      // ---- des choses à toucher dans la scène
      if (e.attente === 'cible') {
        const c = await p.evaluate(() => __jeu.cibles());
        const bon = c.find(x => x.bon && x.ou), mauvais = c.find(x => !x.bon && x.ou);
        if (mauvais && faute('cible-' + (e.etape === 'etoile' ? 'etoile' : 'x'))) { await touche(mauvais.ou.x, mauvais.ou.y); await aideVue(`touché ${mauvais.nom} au lieu de ${e.etape}`); await pause(300); continue; }
        if (e.etape === 'terre' && faute('vide')) { await touche(+W * .24, +H * .5); await aideVue('touché le ciel vide'); continue; }
        if (bon) { await touche(bon.ou.x, bon.ou.y); await pause(500); } else await pause(300);
        continue;
      }
      // ---- 4 ans : glisser la capsule devant le rond vert
      if (e.etape === 'glisser') {
        const g = await p.evaluate(() => { const c = __jeu.etat.capsule(), a = __jeu.projette(6.2 + c.d + 1.2, c.e.y, c.e.z), b = __jeu.projette(6.2 + c.d, 0, 0); return { a, b, ecart: Math.hypot(c.e.y, c.e.z) }; });
        if (g.ecart > 1) {
          if (faute('glisse')) { await p.mouse.move(g.a.x, g.a.y); await p.mouse.down(); await p.mouse.move(g.a.x - 60, g.a.y - 120, { steps: 6 }); await p.mouse.up(); await pause(600); await capture(`m${m}-glisse-ailleurs`); await p.waitForFunction(() => !document.getElementById('aide').hidden, null, { timeout: 40000 }).catch(() => {}); await aideVue('capsule laissée à côté', true); continue; }
          await p.mouse.move(g.a.x, g.a.y); await p.mouse.down(); await p.mouse.move(g.b.x, g.b.y, { steps: 12 }); await pause(1600); await capture(`m${m}-glisse-en-face`); await p.mouse.up();
        }
        await pause(300); continue;
      }
      // ---- 7 ans : piloter la capsule jusqu'au port, au clavier
      if (e.etape === 'piloter') {
        const c = await p.evaluate(() => { const c = __jeu.etat.capsule(); return { y: c.e.y, z: c.e.z, d: c.d, vd: c.vd, vy: c.vl.y, vz: c.vl.z }; });
        if (!fautes.has('amarrage')) {                       // erreur volontaire : foncer sans s'aligner
          await tiens('a', c.vd < 1.4);
          if (e.aide) { fautes.add('amarrage'); await tiens('a', false); await aideVue('amarrage de travers'); await pause(2500); }
          await pause(80); continue;
        }
        const vise = (pos, v) => Math.max(-.9, Math.min(.9, -pos * .5)) - v, ecart = Math.hypot(c.y, c.z);
        const dy = vise(c.y, c.vy), dz = vise(c.z, c.vz);
        await tiens('ArrowUp', dy > .06); await tiens('ArrowDown', dy < -.06); await tiens('ArrowLeft', dz > .06); await tiens('ArrowRight', dz < -.06);
        const vVoulue = ecart < .35 ? (c.d > 6 ? 1.6 : .5) : (c.d > 8 ? .4 : 0);
        await tiens('a', c.vd < vVoulue - .08); await tiens('f', c.vd > vVoulue + .08);
        if (c.d < 3 && faute('cap-amarrage')) await capture(`m${m}-approche`);
        await pause(50); continue;
      }
      // ---- l'alunissage
      if (e.etape === 'descente') {
        const s = await p.evaluate(() => { const s = __jeu.etat.module(), a = document.querySelector('#l-alt output'); return { x: s.x, y: s.y, vx: s.vx, vy: s.vy, carb: s.carb, h: a ? parseFloat(a.textContent.replace(',', '.')) : s.y }; });
        if (!fautes.has('alunir')) { if (e.aide) { fautes.add('alunir'); await aideVue('alunissage trop rapide'); await pause(3000); } await pause(100); continue; }   // erreur volontaire : ne pas freiner
        if (AGE === '4') { await tiens(' ', s.y < 30); }
        else {
          const vx = Math.max(-3, Math.min(3, -s.x * .22));
          await tiens('ArrowRight', s.vx < vx - .25); await tiens('ArrowLeft', s.vx > vx + .25);
          const vMax = Math.max(1.1, Math.sqrt(2 * 1.7 * Math.max(0, s.h - 1)));
          await tiens(' ', -s.vy > vMax);
          if (s.h < 12 && faute('cap-alunir')) await capture(`m${m}-approche`);
        }
        await pause(40); continue;
      }
      for (const k of [...tenues]) await tiens(k, false);
      if (e.attente === 'suite' && await vu('#suite')) { await clic('#suite'); await pause(300); continue; }
      await pause(200);
    }
    for (const k of [...tenues]) await tiens(k, false);
    await pause(900); await capture(`m${m}-fin`); await cadre(`m${m} fin`);
    const f = await p.evaluate(() => ({ sauve: localStorage.getItem('mission-fusee'), dons: window.__dons.slice(), paquet: !document.getElementById('paquet').hidden, titre: document.getElementById('finTitre').textContent, txt: document.getElementById('finTxt').textContent, erreurs: __jeu.etat.erreurs, ips: __jeu.E.ips, q: __jeu.E.qualite }));
    console.log(`   réussie en ${Math.round((Date.now() - t0) / 1000)} s — erreurs expliquées : ${f.erreurs} — ${f.titre} ${f.txt} — ${f.ips} images/s, qualité ${f.q}`);
    if (!aides) souci(`mission ${m} : aucune erreur volontaire n'a été jouée`);
    if (!(JSON.parse(f.sauve || '{}')[AGE] || []).includes(m - 1)) souci(`mission ${m} : progression non gardée (${f.sauve})`);
    if (f.dons.length !== m || f.dons[m - 1] !== `${AGE}:mission-fusee-${AGE}-${m}`) souci(`mission ${m} : paquets donnés = ${f.dons}`);
    if (m < 8) await clic('#finSuite'); else { await clic('#finSuite'); await p.waitForFunction(() => __jeu.ecran === 'plan'); await pause(500); await capture('plan-fini'); await cadre('plan fini'); }
  }
  // la progression survit au rechargement, et rejouer une mission ne redonne pas de paquet
  await p.reload(); await p.waitForFunction(() => window.__jeu && document.body.dataset.ecran === 'accueil', null, { timeout: 60000 });
  await clic(`.age[data-age="${AGE}"]`); await p.waitForFunction(() => __jeu.ecran === 'plan');
  const apres = await p.evaluate(() => [...document.querySelectorAll('.mission')].map(b => b.classList.contains('faite') && !b.disabled));
  if (apres.some(x => !x)) souci('après rechargement, des missions ne sont plus marquées réussies : ' + apres);
  console.log(notes.join('\n'));
  console.log(soucis.length ? `\n${soucis.length} SOUCI(S)` : '\nTOUT VA BIEN : huit missions jouées jusqu’au bout, aucune erreur console, aucun débordement.');
  await nav.close();
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
