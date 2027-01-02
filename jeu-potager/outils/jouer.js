#!/usr/bin/env node
// Joue vraiment au « Potager des saisons » dans Chromium (Playwright), comme un enfant sur une tablette ou un téléphone.
//
//   node jeu-potager/outils/jouer.js [options]
//
//   (sans option)        tout : les 52 missions (six étapes) aux 4 tailles d'écran, puis les bêtises et la sauvegarde
//   --tailles 390x844,1024x768   seulement ces tailles (au doigt en dessous de 900 px de large, à la souris au-dessus)
//   --etapes 0,3         seulement ces étapes (0 : l'étoile)
//   --missions a,b       seulement ces missions (leurs identifiants : p4-radis, e7-cycle…)
//   --seulement a,b      seulement ces parties : parcours, betises, sauvegarde
//   --captures dossier   où ranger les images de chaque écran (par défaut : dossier temporaire, hors du dépôt)
//   --sans-captures      ne rien photographier
//   --voix fausse|absente|muette   fausse (défaut) : une voix française factice, qui met du temps à dire les phrases ;
//                        absente : pas de speechSynthesis ; muette : celle du navigateur sans tête (aucune voix)
//   --calme              avec « prefers-reduced-motion »
//   --racine dossier     sert un autre dossier que ce dépôt
//
// Relève : erreurs JavaScript et console, débordements, éléments hors de l'écran, cibles tactiles de moins de 44 px,
// textes coupés, cibles recouvertes, étapes bloquées, étapes gagnées en tapant n'importe où, aides absentes après une
// erreur, sauvegarde perdue. Code de sortie 1 au moindre défaut.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), os = require('os');
const { chromium } = require('playwright');

const ARG = process.argv.slice(2);
const option = nom => { const i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); };
const liste = nom => typeof option(nom) === 'string' ? option(nom).split(',') : null;
const RACINE = path.resolve(typeof option('racine') === 'string' ? option('racine') : path.join(__dirname, '..', '..'));
const TAILLES = (liste('tailles') || ['390x844', '844x390', '1024x768', '1366x768']).map(t => t.split('x').map(Number));
const ETAPES = (liste('etapes') || ['0', '1', '2', '3', '4', '5']).map(Number), MISSIONS = liste('missions'), SEUL = liste('seulement'), VOIX = option('voix') || 'fausse', CALME = !!option('calme');
const CAPTURES = option('sans-captures') ? '' : path.resolve(typeof option('captures') === 'string' ? option('captures') : path.join(os.tmpdir(), 'captures-jeu-potager'));
const CLE = 'jeu-potager-v1';

const defauts = []; let controles = 0;
const dit = s => console.log(s);
function defaut(ou, quoi) { const d = ou + ' : ' + quoi; if (defauts.indexOf(d) < 0) { defauts.push(d); dit('  ✗ ' + d); } }
function verifie(vrai, ou, quoi) { controles++; if (!vrai) defaut(ou, quoi); return vrai; }

/* ───────── le serveur ───────── */
const TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml' };
function servir() {
  return new Promise(res => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      const f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); return r.end(); }
      fs.readFile(f, (err, d) => {
        if (err) { r.writeHead(404); return r.end('absent'); }
        r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', () => res(s));
  });
}

/* ───────── la voix factice : elle « dit » chaque phrase en 25 ms par lettre, et prévient quand elle a fini ───────── */
const VOIX_FAUSSE = () => {
  let cours = null, minuterie = 0; window.__dit = [];
  const fin = (type) => { const u = cours; cours = null; clearTimeout(minuterie); if (u) { const f = type === 'end' ? u.onend : u.onerror; if (f) f({ type: type, error: 'interrupted' }); } };
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: {
    get speaking() { return !!cours; }, getVoices: () => [{ lang: 'fr-FR', name: 'Factice' }], addEventListener() {},
    cancel() { fin('error'); },
    speak(u) { fin('error'); cours = u; window.__dit.push(u.text); setTimeout(() => { if (cours === u && u.onstart) u.onstart({}); }, 30); minuterie = setTimeout(() => { if (cours === u) fin('end'); }, 200 + u.text.length * 25); }
  } });
};
const VOIX_ABSENTE = () => { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { configurable: true, get: undefined }); delete Window.prototype.speechSynthesis; } catch (e) { /* rien */ } };

/* ───────── une page prête à jouer ───────── */
async function ouvrir(nav, L, H, URL, memoire) {
  const tactile = L < 900;
  const ctx = await nav.newContext({ viewport: { width: L, height: H }, hasTouch: tactile, isMobile: tactile, reducedMotion: CALME ? 'reduce' : 'no-preference' });
  const page = await ctx.newPage(), J = { page, ctx, L, H, tactile, ou: L + 'x' + H };
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource|ERR_/.test(m.text())) defaut(J.ou, 'console : ' + m.text()); });
  page.on('pageerror', e => defaut(J.ou, 'erreur JavaScript : ' + e.message));
  await page.route(/fonts\.(googleapis|gstatic)\.com/, r => r.abort());     // la police de secours suffit pour mesurer : elle est plus large
  if (VOIX === 'fausse') await page.addInitScript(VOIX_FAUSSE); else if (VOIX === 'absente') await page.addInitScript(VOIX_ABSENTE);
  if (memoire !== undefined) await page.addInitScript(([c, m]) => { if (!sessionStorage.getItem('__pose')) { sessionStorage.setItem('__pose', '1'); localStorage.setItem(c, m); } }, [CLE, memoire]);
  await page.goto(URL); await page.waitForTimeout(300);
  // toucher le milieu d'un élément, au doigt ou à la souris, sans attendre qu'il cesse de bouger (certains palpitent pour appeler l'enfant)
  J.point = async s => { const e = page.locator(s).first(); await e.waitFor({ state: 'visible', timeout: 20000 }); const b = await e.boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; };
  J.toucher = async (x, y) => { if (tactile) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); };
  J.clic = async (s, sansControle) => {
    const p = await J.point(s);
    if (!sansControle) verifie(await page.evaluate(([s, x, y]) => { const c = document.querySelector(s), t = document.elementFromPoint(x, y); return !!(t && (c === t || c.contains(t))); }, [s, p.x, p.y]), J.ou, 'cible recouverte : ' + s);
    await J.toucher(p.x, p.y);
  };
  J.attendre = ms => page.waitForTimeout(CALME ? Math.min(ms, 800) : ms);
  J.photo = async nom => { if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, J.ou + '-' + nom + '.png') }); };
  J.mesure = async nom => {
    const r = await page.evaluate(() => {
      const d = document.documentElement, o = [], vu = e => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && !e.closest('[hidden]') && getComputedStyle(e).visibility !== 'hidden'; };
      if (d.scrollWidth > innerWidth + 1 || document.body.scrollWidth > innerWidth + 1) o.push('débordement horizontal');
      if (d.scrollHeight > innerHeight + 1) o.push('la page défile (' + d.scrollHeight + ' > ' + innerHeight + ')');
      const fin = !document.querySelector('#fin').hidden, panier = !document.querySelector('#panier').hidden, racine = fin ? '#fin' : panier ? '#panier' : '#app';
      document.querySelectorAll(racine + ' button, ' + racine + ' a, ' + racine + ' [role="button"]').forEach(b => {
        if (!vu(b)) return; const r = b.getBoundingClientRect(), nom = (b.id ? '#' + b.id : '.' + String(b.className.baseVal || b.className).split(' ')[0]);
        if (r.right > innerWidth + 1 || r.left < -1 || r.bottom > innerHeight + 1 || r.top < -1) o.push('hors de l’écran : ' + nom + ' (' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ')');
        if (!b.disabled && !b.classList.contains('trouve') && (r.width < 43.5 || r.height < 43.5)) o.push('cible de moins de 44 px : ' + nom + ' (' + Math.round(r.width) + ' × ' + Math.round(r.height) + ')');
      });
      document.querySelectorAll(racine + ' p, ' + racine + ' b, ' + racine + ' h2, ' + racine + ' h3, ' + racine + ' span, ' + racine + ' small, ' + racine + ' li').forEach(e => {
        if (!vu(e) || !e.textContent.trim() || e.children.length) return; const r = e.getBoundingClientRect(), s = getComputedStyle(e);
        if (e.scrollWidth > e.clientWidth + 2 && s.overflow !== 'visible' && e.clientWidth > 0) o.push('texte coupé : « ' + e.textContent.trim().slice(0, 30) + ' »');
        if (r.right > innerWidth + 2 || r.left < -2 || (racine === '#app' && (r.bottom > innerHeight + 2 || r.top < -2))) o.push('texte hors de l’écran : « ' + e.textContent.trim().slice(0, 30) + ' »');
        if (parseFloat(s.fontSize) < 11.4) o.push('texte de moins de 11,5 px : « ' + e.textContent.trim().slice(0, 30) + ' » (' + s.fontSize + ')');
      });
      // la consigne et la bulle ne doivent pas déborder de leur boîte, ni la scène de l'écran
      ['#consigne', '#bulle.visible', '.table', '.page-double', '.finale', '.panier-couverture'].forEach(s => { const e = document.querySelector(s); if (!e || !vu(e)) return; const r = e.getBoundingClientRect(); if (r.right > innerWidth + 1 || r.left < -1 || r.bottom > innerHeight + 1 || r.top < -1) o.push('hors de l’écran : ' + s + ' (' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ')'); });
      const t = document.querySelector('.table'); if (t && vu(t) && !fin && !panier) t.querySelectorAll('*').forEach(e => { if (!vu(e) || e.closest('svg') && e.tagName !== 'svg' || e.closest('.abeille-vol, .fruit.file, .porte, .vole, .rang-cueille')) return; const q = e.getBoundingClientRect(), c = document.querySelector('#consigne').getBoundingClientRect(), r = { left: q.left, right: q.right, top: q.top, bottom: q.bottom };
        for (let a = e.parentElement; a && a !== t.parentElement; a = a.parentElement) if (getComputedStyle(a).overflowY !== 'visible') r.top = Math.max(r.top, a.getBoundingClientRect().top);   // ce que le cadre de la scène coupe ne se voit pas
         if (r.top < c.bottom - 6 && r.bottom > c.top && r.height > 20 && getComputedStyle(e).position !== 'absolute') o.push('la scène passe sous la consigne : .' + String(e.className.baseVal || e.className).split(' ')[0]); });
      return o;
    });
    controles++; r.forEach(x => defaut(J.ou + ' ' + nom, x));
  };
  J.ecran = () => page.evaluate(() => document.body.dataset.ecran);
  J.memoire = () => page.evaluate(c => JSON.parse(localStorage.getItem(c) || '{}'), CLE);
  return J;
}

/* ───────── jouer une mission, avec quelques erreurs en chemin (une mauvaise réponse doit toujours donner une aide) ───────── */
const aideVue = async (J, ou) => verifie(await J.page.evaluate(() => { const b = document.querySelector('#bulle'); return !!(b && b.classList.contains('visible') && b.textContent.trim().length > 8); }), ou, 'pas d’aide après une erreur');
const consigne = J => J.page.evaluate(() => document.querySelector('#consigne-txt').textContent);

const PHASES = {
  async semis(J, m, P) {
    for (let k = 0; k < m.rangs.length; k++) {
      const r = m.rangs[k], trou = i => J.clic('.trou[data-i="' + i + '"]');
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.sc-semis .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('.trou.couvert'); }, k, { timeout: 30000 }); await J.attendre(450); await P('semis' + k);
      if (!k) { await J.clic('#recouvrir'); await J.attendre(700); await aideVue(J, J.ou + ' ' + m.id); await P('semis-manque'); }
      for (let i = 0; i < r.trous; i++) for (let g = 0; g < r.par; g++) { await trou(i); await J.page.waitForTimeout(120); }
      await trou(1); await J.page.waitForTimeout(300); await aideVue(J, J.ou + ' ' + m.id); if (k) await P('semis-trop'); await J.attendre(700);
      verifie(await J.page.evaluate(n => document.querySelectorAll('.trou-dedans i').length === n, r.trous * r.par), J.ou + ' ' + m.id, 'le nombre de graines n’est pas juste');
      await J.clic('#recouvrir'); await J.attendre(2400); await P('semis' + k + '-leve');
    }
  },
  async arrosage(J, m, P) {
    for (let k = 0; k < m.jours.length; k++) {
      const j = m.jours[k], verser = i => J.clic('.soif[data-i="' + i + '"]'), ou = J.ou + ' ' + m.id;
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.sc-arrosage .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('.soif.contente'); }, k, { timeout: 30000 }); await J.attendre(450); await P('arrosage' + k);
      await J.clic('#arrose-fini'); await J.attendre(700); await aideVue(J, ou); await P('arrosage-soif');
      if (!k) { for (let g = 0; g <= j.plantes[0][1]; g++) { await verser(0); await J.page.waitForTimeout(120); } await J.page.waitForTimeout(250); await aideVue(J, ou); await P('arrosage-noyee'); await J.page.waitForFunction(() => !document.querySelector('.soif.noyee')); await J.page.waitForTimeout(700); }
      for (let i = 0; i < 3; i++) for (let g = j.pluie; g < j.plantes[i][1]; g++) { await verser(i); await J.page.waitForTimeout(120); }
      await J.attendre(300); await J.clic('#arrose-fini'); await J.attendre(700); await P('arrosage' + k + '-fini');
    }
  },
  async cordeau(J, m, P) {
    for (let k = 0; k < m.rangs.length; k++) {
      const r = m.rangs[k], ou = J.ou + ' ' + m.id;
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.sc-cordeau .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('.plante-rang.leve'); }, k, { timeout: 30000 }); await J.attendre(450); await P('cordeau' + k);
      if (!k) { await J.clic('#planter-ici'); await J.attendre(700); await aideVue(J, ou); }
      for (let x = r.pas; x <= r.long; x += r.pas) {
        if (x === r.pas) { await J.clic('.cran-plus'); await J.clic('#planter-ici'); await J.attendre(700); await aideVue(J, ou); await P('cordeau' + k + '-serre'); for (let c = 1; c < r.pas / 5; c++) await J.clic('.cran-plus'); }
        else if (x === 2 * r.pas) {                   // en touchant la règle au bon endroit
          const b = await J.page.evaluate(() => { const z = document.querySelector('.rang-dedans').getBoundingClientRect(); return [z.left, z.width, z.top + z.height * .85]; }); await J.toucher(b[0] + b[1] * x / r.long, b[2]);
        } else for (let c = 0; c < r.pas / 5; c++) await J.clic('.cran-plus');
        await J.page.waitForTimeout(80); await J.clic('#planter-ici'); await J.page.waitForTimeout(420); if (x === 2 * r.pas) await P('cordeau' + k + '-milieu');
      }
      await J.attendre(1900); await P('cordeau' + k + '-leve');
    }
  },
  async mesure(J, m, P) {
    for (let k = 0; k < m.releves.length; k++) {
      const r = m.releves[k], ou = J.ou + ' ' + m.id; let v = 0;
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.sc-mesure .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('.barre-sem.grand'); }, k, { timeout: 30000 }); await J.attendre(450); await P('mesure' + k);
      for (let i = 0; i < r.hauteurs.length; i++) {
        if (!i) for (let e = 0; e < 2; e++) { await J.clic('#noter-mesure'); await J.attendre(750); await aideVue(J, ou); await P('mesure' + k + '-aide' + e); }
        if (i === 2) {                                // en touchant le carnet à la bonne hauteur
          const b = await J.page.evaluate(i => { const z = document.querySelector('.barre-sem[data-i="' + i + '"]').getBoundingClientRect(); return [z.left + z.width / 2, z.bottom - 22, z.height - 46]; }, i); await J.toucher(b[0], b[1] - b[2] * r.hauteurs[i] / r.max); await J.page.waitForTimeout(100);
          v = parseInt(await J.page.textContent('.cran-valeur'), 10); verifie(Math.abs(v - r.hauteurs[i]) <= r.pas, ou, 'la barre ne suit pas le doigt : ' + v);
        }
        for (; v < r.hauteurs[i]; v += r.pas) await J.clic('.cran-plus'); for (; v > r.hauteurs[i]; v -= r.pas) await J.clic('.cran-moins');
        await J.page.waitForTimeout(80); await J.clic('#noter-mesure'); await J.page.waitForTimeout(350);
      }
      await J.attendre(700); await P('mesure' + k + '-fini');
    }
  },
  async pousse(J, m, P) {
    await P('trou'); await J.clic('#bac-action'); await J.attendre(300);
    await J.clic('.outil[data-o="eau"]'); await J.attendre(700); verifie(/graine|bulbe/.test(await consigne(J)), J.ou + ' ' + m.id, 'arroser avant de semer devrait être refusé');
    await J.clic('.outil[data-o="graine"]');
    for (let i = 0; i < m.etapes.length; i++) {
      const e = m.etapes[i];
      if (e.geste === 'dodo') { await J.page.waitForFunction(() => document.querySelector('#bac').classList.contains('neige'), null, { timeout: 20000 }); await J.attendre(900); await P('hiver'); await J.page.waitForFunction(() => !document.querySelector('#bac').classList.contains('neige'), null, { timeout: 30000 }); continue; }
      await J.page.waitForFunction(() => !document.querySelector('#besoin').hidden, null, { timeout: 25000 }); await J.attendre(250);
      if (i === 1) { await J.clic('.outil[data-o="' + (e.geste === 'eau' ? 'soleil' : 'eau') + '"]'); await J.attendre(700); verifie(/Pas maintenant/.test(await consigne(J)), J.ou + ' ' + m.id, 'le mauvais outil n’est pas expliqué'); await P('erreur'); }
      if (i === 0 || i === m.etapes.length - 1) await P('soin' + i);
      await J.clic('.outil[data-o="' + e.geste + '"]'); await J.attendre(1500); if (i === 0) await P('arrose');
    }
    await J.page.waitForFunction(() => { const a = document.querySelector('#bac-action'); return a && !a.hidden && a.classList.contains('cueille'); }, null, { timeout: 25000 }); await J.attendre(300); await P('cueillir'); await J.clic('#bac-action');
  },
  async ordre(J, m, P) {
    await J.page.waitForSelector('.carte-ordre'); await J.attendre(400); await P('ordre');
    await J.clic('.carte-ordre[data-i="2"]'); await J.attendre(700); await aideVue(J, J.ou + ' ' + m.id); await P('ordre-erreur');
    for (let k = 0; k < m.cartes.length; k++) { await J.clic('.carte-ordre[data-i="' + k + '"]'); await J.attendre(k === m.cartes.length - 1 ? 700 : 750); }
    await P('ordre-fini');
  },
  async tri(J, m, P) {
    for (let k = 0; k < m.objets.length; k++) {
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.table .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('#objet').classList.contains('range'); }, k, { timeout: 30000 });
      await J.attendre(350);
      const id = await J.page.getAttribute('#objet', 'data-id'), o = m.objets.find(z => z.id === id);
      if (k === 0) await P('tri');
      if (k === 1) { const faux = await J.page.evaluate(b => [...document.querySelectorAll('.bac-tri')].find(z => z.dataset.b !== b).dataset.b, o.bac); await J.clic('.bac-tri[data-b="' + faux + '"]'); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await P('tri-erreur'); }
      if (k === 2) {                                   // faire glisser l'objet dans son panier, au doigt ou à la souris
        const a = await J.point('#objet'), b = await J.point('.bac-tri[data-b="' + o.bac + '"]');
        if (J.tactile) { const c = await J.page.context().newCDPSession(J.page), pt = (x, y) => [{ x: Math.round(x), y: Math.round(y), id: 1 }];
          await c.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(a.x, a.y) });
          for (let s = 1; s <= 8; s++) await c.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(a.x + (b.x - a.x) * s / 8, a.y + (b.y - a.y) * s / 8) });
          await c.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await c.detach();
        } else { await J.page.mouse.move(a.x, a.y); await J.page.mouse.down(); await J.page.mouse.move(b.x, b.y, { steps: 8 }); await J.page.mouse.up(); }
      } else await J.clic('.bac-tri[data-b="' + o.bac + '"]');
      await J.attendre(600); if (k === 0) await P('tri-bon');
    }
  },
  async amis(J, m, P) {
    for (const q of m.manches) {
      await J.page.waitForFunction(a => { const b = document.querySelector('.ami[data-a="' + a + '"]'); return b && !b.disabled && !document.querySelector('.ami.juste'); }, q.bon, { timeout: 30000 }); await J.attendre(450);
      if (q === m.manches[0]) { await P('amis'); await J.clic('.ami[data-a="' + q.autres[0] + '"]'); await J.attendre(800); await aideVue(J, J.ou + ' ' + m.id); await P('amis-erreur'); }
      await J.clic('.ami[data-a="' + q.bon + '"]'); await J.attendre(900); if (q === m.manches[0]) await P('amis-bon');
    }
  },
  async trouve(J, m, P) {
    for (let k = 0; k < m.tours.length; k++) {
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.table .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('.image.juste'); }, k, { timeout: 30000 }); await J.attendre(400);
      const cible = await J.page.evaluate(m => { const t = document.querySelector('#consigne-txt').textContent, ids = [...document.querySelectorAll('.image')].map(b => b.dataset.id); return m.tours.map(z => z.cible).find(c => ids.indexOf(c) >= 0 && t.indexOf(window.Potager.NOMS[c][1]) >= 0); }, m);
      if (k === 0) { await P('trouve'); const faux = await J.page.evaluate(c => [...document.querySelectorAll('.image')].find(b => b.dataset.id !== c).dataset.id, cible); await J.clic('.image[data-id="' + faux + '"]'); await J.attendre(800); await aideVue(J, J.ou + ' ' + m.id); await P('trouve-erreur'); }
      await J.clic('.image[data-id="' + cible + '"]'); await J.attendre(500); if (k === 0) await P('trouve-bon');
    }
  },
  async cueillette(J, m, P) {
    await J.attendre(400); await P('cueillette');
    if (m.vertes) { await J.clic('.a-cueillir.verte'); await J.attendre(700); verifie(/verte/.test(await consigne(J)), J.ou + ' ' + m.id, 'la tomate verte n’est pas expliquée'); await P('pas-mur'); }
    const cueillir = async () => { for (;;) { const i = await J.page.evaluate(() => { const b = document.querySelector('.a-cueillir:not(.cueilli):not(.verte)'); return b ? b.dataset.i : null; }); if (i === null) break; await J.clic('.a-cueillir[data-i="' + i + '"]'); await J.attendre(650); } };
    await cueillir(); await P('cueilli');
    if (m.vertes) { await J.page.waitForFunction(() => document.querySelector('.a-cueillir.mure') && !document.querySelector('.sc-cueille.soleil'), null, { timeout: 15000 }); await J.attendre(300); await P('mures'); await cueillir(); }
    verifie(await J.page.evaluate(n => document.querySelector('#compte-cueille').textContent === String(n), m.n), J.ou + ' ' + m.id, 'le panier ne compte pas ' + m.n);
  },
  async planche(J, m, P) {
    const PA = await J.page.evaluate(() => window.Potager.PARTIES); await J.attendre(400); await P('planche');
    await J.clic('.point[data-id="' + PA[3].id + '"]'); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await P('planche-erreur');
    for (const p of PA) { await J.clic('.point[data-id="' + p.id + '"]'); await J.attendre(450); }
    await P('planche-finie'); await J.clic('#suite-planche');
  },
  async experience(J, m, P) {
    const x = await J.page.evaluate(e => window.Potager.EXPERIENCES[e], m.exp), autre = ['eau', 'lumiere', 'chaleur'].find(f => f !== x.facteur), ou = J.ou + ' ' + m.id;
    await J.attendre(400); await P('exp');
    await J.clic('#exp-go'); await J.attendre(750); await aideVue(J, ou);                                                    // rien de changé
    await J.clic('#potB button.reglage[data-f="' + autre + '"]'); await J.attendre(200); await J.clic('#exp-go'); await J.attendre(750); await aideVue(J, ou); await P('exp-autre');   // le mauvais facteur
    await J.clic('#potB button.reglage[data-f="' + x.facteur + '"]'); await J.attendre(200); await J.clic('#exp-go'); await J.attendre(750); await aideVue(J, ou); await P('exp-trop'); // deux facteurs
    await J.clic('#potB button.reglage[data-f="' + autre + '"]'); await J.attendre(700); await P('exp-pret');
    await J.clic('#exp-go'); await J.page.waitForSelector('#prevoir .obs-choix'); await J.attendre(450); await P('exp-prevoir');
    const faux = x.obs.find(o => o.id !== x.bon).id;
    await J.clic('#prevoir .obs-choix[data-id="' + (m.exp === 'eau' ? x.bon : faux) + '"]'); await J.attendre(CALME ? 100 : 4000); await P('exp-jours');
    await J.page.waitForSelector('.obs:not(#prevoir) .obs-choix', { timeout: 15000 }); await J.attendre(450); await P('exp-observer');
    await J.clic('.obs-choix[data-id="' + faux + '"]'); await J.attendre(750); await aideVue(J, ou); await P('exp-obs-erreur');
    await J.clic('.obs-choix[data-id="' + x.bon + '"]'); await J.attendre(500); await P('exp-conclusion');
    verifie(await J.page.evaluate(v => document.querySelector('#bulle').textContent.indexOf(v) >= 0, m.exp === 'eau' ? 'Tu l’avais prévu' : 'pas ce que tu avais prévu'), ou, 'la prévision n’est pas commentée');
    await J.clic('#exp-suite');
  },
  async calendrier(J, m, P) {
    for (let n = 0; n < m.questions.length; n++) {
      const q = m.questions[n], c = await J.page.evaluate(q => window.Potager.moisCible(q), q); await J.attendre(500);
      if (n === 0) { await P('cal'); await J.clic('.mois[data-i="' + ((c + 4) % 12) + '"]'); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await J.clic('.mois[data-i="' + ((c + 5) % 12) + '"]'); await J.page.waitForSelector('.mois.aide', { timeout: 15000 }); await P('cal-aide'); }
      await J.clic('.mois[data-i="' + c + '"]'); await J.page.waitForSelector('#cal-suite', { timeout: 15000 }); await J.attendre(200); if (n === 0) await P('cal-bon'); await J.clic('#cal-suite');
    }
  },
  async butinage(J, m, P) {
    await J.attendre(500); await P('butin');
    if (m.simple) {
      const n = await J.page.locator('.fleur-b').count();
      for (let i = 0; i < n; i++) { await J.clic('.fleur-b[data-i="' + i + '"]'); await J.attendre(900); if (i === 1) { await P('butin-2'); await J.clic('.fleur-b[data-i="0"]'); await J.attendre(300); } }
      await J.attendre(2600); return P('butin-fruits');
    }
    const seq = await J.page.evaluate(nom => { const P = window.Potager; const file = [{ e: P.jardin(nom), s: [] }], vu = {}; while (file.length) { const { e, s } = file.shift(); if (P.jardinFini(e)) return s; for (let i = 0; i < e.fleurs.length; i++) { const r = P.butiner(e, i), k = JSON.stringify(r.etat); if (vu[k]) continue; vu[k] = 1; file.push({ e: r.etat, s: s.concat(i) }); } } return null; }, m.jardin);
    // d'abord une erreur : deux espèces différentes à la suite (ou une fleur femelle sans pollen)
    const piege = await J.page.evaluate(nom => { const P = window.Potager, e = P.jardin(nom); for (let a = 0; a < e.fleurs.length; a++) for (let b = 0; b < e.fleurs.length; b++) { const r = P.butiner(P.butiner(e, a).etat, b); if (r.effet === 'mauvais') return [a, b]; } return null; }, m.jardin);
    if (m.vols) {                                                                   // la réserve de vols : on la gaspille, le jeu recommence avec un conseil
      for (let i = 0; i < m.vols; i++) { await J.clic('.fleur-b[data-i="' + i % 2 + '"]'); await J.page.waitForTimeout(1350); }
      verifie(await J.page.evaluate(() => /Plus de vols/.test(document.querySelector('#bulle').textContent)), J.ou + ' ' + m.id, 'rien ne dit que les vols sont finis'); await P('butin-vols'); await J.page.waitForTimeout(4600);
      for (const i of seq) { await J.clic('.fleur-b[data-i="' + i + '"]'); await J.page.waitForTimeout(1350); }
      await J.attendre(3000); return P('butin-fruits');
    }
    if (piege) { await J.clic('.fleur-b[data-i="' + piege[0] + '"]'); await J.page.waitForTimeout(1000); await J.clic('.fleur-b[data-i="' + piege[1] + '"]'); await J.page.waitForTimeout(1350); await aideVue(J, J.ou + ' ' + m.id); await P('butin-erreur'); }
    const suite = await J.page.evaluate(([nom, piege]) => { const P = window.Potager; let e = P.jardin(nom); (piege || []).forEach(i => { e = P.butiner(e, i).etat; }); const file = [{ e: e, s: [] }], vu = {}; while (file.length) { const z = file.shift(); if (P.jardinFini(z.e)) return z.s; for (let i = 0; i < z.e.fleurs.length; i++) { const r = P.butiner(z.e, i), k = JSON.stringify(r.etat); if (vu[k]) continue; vu[k] = 1; file.push({ e: r.etat, s: z.s.concat(i) }); } } return null; }, [m.jardin, piege]);
    // 1,35 s entre deux fleurs : le vol de l'abeille, puis le court instant où les touchers sont ignorés après une erreur
    let k = 0; for (const i of suite || seq) { await J.clic('.fleur-b[data-i="' + i + '"]'); await J.page.waitForTimeout(1350); if (++k === 2) await P('butin-2'); }
    await J.attendre(3000); await P('butin-fruits');
  },
  async quiz(J, m, P) {
    for (let k = 0; k < m.quiz.tire; k++) {
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.quiz-img .file i'); return f[k] && f[k].classList.contains('ici') && !document.querySelector('#quiz-suite'); }, k, { timeout: 15000 }); await J.attendre(450);
      const Q = await J.page.evaluate(m => { const t = document.querySelector('#consigne').dataset.texte; return m.quiz.questions.find(q => t.indexOf(q.q) === 0); }, m);
      if (!verifie(!!Q, J.ou + ' ' + m.id, 'question inconnue')) return;
      const bouton = i => '#reponses .obs-choix[data-i="' + i + '"]';
      if (k === 0) { await P('quiz'); await J.clic(bouton(Q.choix.findIndex(c => !c.bon))); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await P('quiz-erreur'); }
      await J.clic(bouton(Q.choix.findIndex(c => c.bon))); await J.attendre(450); if (k === 0) await P('quiz-bon'); await J.clic('#quiz-suite');
    }
  },
  async calculs(J, m, P) {
    const ecrire = async n => { for (const c of String(n)) await J.clic('.touche[data-t="' + c + '"]'); await J.clic('.touche[data-t="ok"]'); };
    for (let k = 0; k < m.problemes.length; k++) {
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.calcul .file i'); return f[k] && f[k].classList.contains('ici') && document.querySelector('.pave'); }, k, { timeout: 15000 }); await J.attendre(450);
      const rep = +await J.page.evaluate(() => document.querySelector('.table').dataset.rep); await P('calcul' + k);
      if (k === 0) { await J.clic('.touche[data-t="ok"]'); await J.attendre(700); await aideVue(J, J.ou + ' ' + m.id); }
      await ecrire(rep + 1); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await P('calcul' + k + '-aide'); await ecrire(rep + 2); await J.attendre(750); await P('calcul' + k + '-aide2');
      await J.clic('.touche[data-t="7"]'); await J.clic('.touche[data-t="efface"]');
      await ecrire(rep); await J.page.waitForSelector('#calcul-suite', { timeout: 5000 }); await J.attendre(450); await P('calcul' + k + '-bon'); await J.clic('#calcul-suite');
    }
  },
  async comparer(J, m, P) {
    for (let k = 0; k < m.tests.length; k++) {
      await J.page.waitForFunction(k => { const f = document.querySelectorAll('.sc-comparer .file i'); return f[k] && f[k].classList.contains('ici') && document.querySelector('#valider'); }, k, { timeout: 15000 }); await J.attendre(450);
      const bon = (await J.page.evaluate(() => document.querySelector('.table').dataset.bon)).split(','), autre = ['0', '1', '2', '3'].find(i => bon.indexOf(i) < 0), pot = i => J.clic('.essai[data-i="' + i + '"]');
      await P('comparer' + k); await pot(bon[0]); await pot(autre); await J.clic('#valider'); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); await P('comparer' + k + '-aide');
      await pot(autre); await pot(bon[1]); await J.clic('#valider'); await J.page.waitForSelector('#comparer-suite', { timeout: 5000 }); await J.attendre(450); if (!k) await P('comparer-bon'); await J.clic('#comparer-suite');
    }
  },
  async rotation(J, m, P) {
    await J.attendre(450); const G = JSON.parse(await J.page.evaluate(() => document.querySelector('.table').dataset.grille)); await P('rotation');
    const cases = await J.page.evaluate(() => [...document.querySelectorAll('button.culture')].map(b => [+b.dataset.a, +b.dataset.c])), ici = z => '.culture[data-a="' + z[0] + '"][data-c="' + z[1] + '"]';
    for (let e = 0; e < 2; e++) { await J.clic('.famille[data-f="' + (G[cases[0][0]][cases[0][1]] + 1 + e) % 4 + '"]'); await J.clic(ici(cases[0])); await J.attendre(750); await aideVue(J, J.ou + ' ' + m.id); } await P('rotation-aide');
    for (let f = 0; f < 4; f++) { await J.clic('.famille[data-f="' + f + '"]'); for (const z of cases.filter(z => G[z[0]][z[1]] === f)) { await J.clic(ici(z)); await J.attendre(100); } if (f === 1) await P('rotation-moitie'); }
    await J.page.waitForSelector('#rotation-suite', { timeout: 5000 }); await J.attendre(400); await P('rotation-fin'); await J.clic('#rotation-suite');
  },
  async plan(J, m, P, nom) {
    await J.page.waitForFunction(n => document.querySelector('.table').dataset.plan === n && document.querySelector('.plant'), nom, { timeout: 15000 }); await J.attendre(450); await P('plan-' + nom);
    const sol = await J.page.evaluate(nom => { const P = window.Potager, X = P.PLANS[nom], place = {}; const pose = (i, l) => i === 6 ? X.regles.every(r => P.respecte(r, place)) : l.some(c => { place[X.legumes[i]] = c; return pose(i + 1, l.filter(z => z !== c)); }); pose(0, [0, 1, 2, 3, 4, 5]); return place; }, nom), L = Object.keys(sol);
    await J.clic('#valider'); await J.attendre(700); await aideVue(J, J.ou + ' ' + m.id);
    const mettre = async (l, c) => { await J.clic('.plant[data-l="' + l + '"]'); await J.clic('.plan-carre[data-i="' + c + '"]'); };
    for (let i = 0; i < 6; i++) await mettre(L[i], (sol[L[i]] + 3) % 6);                   // tout est décalé : au moins une règle casse
    await J.clic('#valider'); await J.attendre(750); if (await J.page.locator('#plan-suite').count()) return J.clic('#plan-suite');
    await aideVue(J, J.ou + ' ' + m.id); verifie(await J.page.evaluate(() => document.querySelectorAll('.regles li.non').length > 0), J.ou + ' ' + m.id, 'la règle cassée n’est pas montrée'); await P('plan-' + nom + '-aide');
    for (const l of L) await mettre(l, sol[l]);
    await J.clic('#valider'); await J.page.waitForSelector('#plan-suite', { timeout: 5000 }); await J.attendre(450); await P('plan-' + nom + '-bon'); await J.clic('#plan-suite');
  },
  async coche(J, m, P, c) {
    await J.page.waitForSelector('#valider'); await J.attendre(450); await P('coche');
    const faux = c.options.find(o => !o.bon), bons = c.options.filter(o => o.bon), ou = J.ou + ' ' + m.id;
    await J.clic('#valider'); await J.attendre(750); await aideVue(J, ou);                                                    // rien de coché
    await J.clic('.option[data-id="' + faux.id + '"]'); await J.attendre(200); await J.clic('.option[data-id="' + bons[0].id + '"]'); await J.attendre(200); await P('coche-choix');
    await J.clic('#valider'); await J.attendre(750); await aideVue(J, ou); verifie(await J.page.getAttribute('.option[data-id="' + faux.id + '"]', 'aria-pressed') === 'false', ou, 'la mauvaise case reste cochée'); await P('coche-erreur');
    for (const o of bons.slice(1)) { await J.clic('.option[data-id="' + o.id + '"]'); await J.attendre(200); }
    await J.clic('#valider'); await J.attendre(450); await P('coche-bon'); await J.clic('#coche-suite');
  }
};
function phasesDe(m) {
  if (PHASES[m.type] && !m.planche && !m.objets && !m.quiz && !m.plans) return [[m.type]];
  return [m.planche && ['planche'], m.objets && ['tri'], m.rotation && ['rotation'], m.manches && ['amis'], m.cartes && ['ordre'], m.problemes && ['calculs'], m.quiz && ['quiz']].concat((m.plans || []).map(p => ['plan', p])).concat((m.coches || []).map(c => ['coche', c])).filter(Boolean);
}
async function jouerMission(J, age, m, sansPhotos) {
  const t0 = Date.now(), ou = J.ou + ' étape ' + age + ' ' + m.id; let n = 0;
  await J.clic('.carre[data-id="' + m.id + '"]'); await J.attendre(650);
  verifie(await J.ecran() === 'jeu', ou, 'la mission ne s’ouvre pas');
  const P = async nom => { if (!sansPhotos) await J.photo('e' + age + '-' + m.id + '-' + String(n++).padStart(2, '0') + '-' + nom); await J.mesure('étape ' + age + ' ' + m.id + ' ' + nom); };
  for (const [nom, arg] of phasesDe(m)) await PHASES[nom](J, m, P, arg);
  await J.page.waitForSelector('#fin:not([hidden])', { timeout: 40000 }); await J.attendre(1500); await P('fin');
  return Math.round((Date.now() - t0) / 1000);
}
async function fermerFin(J, age, m, P) {
  await J.clic('#fin-suite'); await J.attendre(700);
  if (await J.page.locator('.finale').count()) { await J.attendre(500); if (P) await P(); await J.clic('#fin-suite'); await J.attendre(600); }
  if (await J.ecran() === 'jeu') { await J.clic('#btn-jardin'); await J.attendre(500); }
}

async function entrerEtape(J, e) { await J.clic('.age[data-age="' + (e < 2 ? 4 : 7) + '"]'); await J.attendre(500); await J.clic('.marche[data-m="' + e + '"]'); await J.attendre(500); }

async function parcours(nav, URL) {
  for (const [L, H] of TAILLES) for (const age of ETAPES) {
    dit('Parcours ' + L + 'x' + H + ', étape ' + age + (CALME ? ', sans animations' : '') + '…');
    const J = await ouvrir(nav, L, H, URL), ou = J.ou + ' étape ' + age;
    await J.attendre(900); await J.photo('accueil'); await J.mesure('accueil');
    await entrerEtape(J, age); await J.attendre(600); await J.photo('e' + age + '-jardin-debut'); await J.mesure('étape ' + age + ' jardin');
    const missions = await J.page.evaluate(e => window.Potager.ETAPES[e].l.map(id => window.Potager.parId[id]), age); let faites = 0;
    for (const m of missions) {
      if (MISSIONS && MISSIONS.indexOf(m.id) < 0) continue;
      let s; try { s = await jouerMission(J, age, m); } catch (e) { defaut(ou + ' ' + m.id, 'mission bloquée : ' + String(e.message).split('\n')[0]); await J.photo('e' + age + '-' + m.id + '-BLOQUE'); await J.page.goto(URL); await J.attendre(400); await entrerEtape(J, age); await J.attendre(500); continue; }
      faites++; const memo = await J.memoire(); verifie(memo.fait && memo.fait[m.id[1]] && memo.fait[m.id[1]][m.id] === 1, ou + ' ' + m.id, 'la mission n’est pas gardée en mémoire');
      await fermerFin(J, age, m, async () => { await J.photo('e' + age + '-' + m.id + '-saison'); await J.mesure('étape ' + age + ' fin de saison ' + m.saison); });
      verifie(await J.ecran() === 'jardin', ou + ' ' + m.id, 'on ne revient pas au jardin');
      dit('  ✓ ' + ou + ' ' + m.id + ' (' + m.type + ') — ' + s + ' s');
    }
    if (faites === missions.length) {               // l'étape finie, on est passé à la suivante : on revient voir le jardin complet
      verifie(await J.page.evaluate(() => +document.querySelector('.marche.ici').dataset.m) === Math.min(5, age + 1), ou, 'l’étape suivante ne s’ouvre pas'); verifie((await J.memoire()).etapes[age] === 1, ou, 'l’étape finie n’est pas gardée');
      await J.clic('.marche[data-m="' + age + '"]'); await J.attendre(500);
    }
    await J.photo('e' + age + '-jardin-fin'); await J.mesure('étape ' + age + ' jardin fin');
    if (!MISSIONS) verifie(await J.page.evaluate(() => document.querySelectorAll('.carre.fait').length === document.querySelectorAll('.carre').length && document.querySelectorAll('.saison.finie').length === 4), ou, 'le jardin n’est pas complet à la fin');
    await J.clic('#btn-panier'); await J.attendre(700); await J.photo('e' + age + '-panier'); await J.mesure('étape ' + age + ' panier');
    if (faites) { await J.clic('.vignette-panier.trouvee'); await J.attendre(600); await J.photo('e' + age + '-panier-fiche'); await J.mesure('étape ' + age + ' fiche du panier'); await J.clic('#retour-panier'); await J.attendre(300); }
    await J.clic('#fermer-panier'); await J.attendre(200); verifie(await J.page.evaluate(() => document.querySelector('#panier').hidden), ou, 'le panier ne se ferme pas');
    await J.ctx.close();
  }
}

/* ───────── les bêtises : tout ce qu'un enfant fait sans le vouloir ───────── */
async function betises(nav, URL) {
  dit('Bêtises…');
  for (const [L, H] of [TAILLES[0], TAILLES[TAILLES.length - 1]]) {
    const J = await ouvrir(nav, L, H, URL), ou = J.ou + ' bêtises';
    // 1. le double toucher sur l'âge ne lance pas une mission
    const a = await J.point('.age[data-age="4"]'); await J.toucher(a.x, a.y); await J.toucher(a.x, a.y); await J.attendre(100);
    const c = await J.point('.carre'); await J.toucher(c.x, c.y); await J.attendre(500);
    verifie(await J.ecran() === 'jardin', ou, 'un toucher en rafale après le choix de l’âge lance une mission');
    // 2. marteler une mauvaise réponse ne fait pas gagner, et rien ne casse
    await J.clic('.marche[data-m="1"]'); await J.attendre(500); await J.clic('.carre[data-id="e4-ou"]'); await J.attendre(800);
    for (let k = 0; k < 14; k++) { const b = await J.point('.bac-tri:nth-child(' + (1 + k % 3) + ')'); await J.toucher(b.x, b.y); await J.page.waitForTimeout(60); }
    await J.attendre(400);
    verifie(await J.page.evaluate(() => document.querySelectorAll('.table .file i.fait').length <= 1), ou, 'en martelant les paniers, on range plusieurs objets d’un coup');
    // 3. quitter au milieu : plus rien ne parle, plus rien ne bouge, et la mission suivante démarre propre
    await J.clic('#btn-jardin'); await J.attendre(800); verifie(await J.ecran() === 'jardin', ou, 'le bouton Jardin ne ramène pas au jardin');
    await J.clic('.marche[data-m="0"]'); await J.attendre(500); await J.clic('.carre[data-id="p4-radis"]'); await J.attendre(500); await J.clic('#bac-action'); await J.attendre(200); await J.clic('.outil[data-o="graine"]'); await J.attendre(200);
    await J.page.keyboard.press('Escape'); await J.attendre(2500);
    verifie(await J.ecran() === 'jardin', ou, 'Échap ne ramène pas au jardin'); verifie(await J.page.evaluate(() => document.querySelector('#fin').hidden), ou, 'une fin de mission surgit après avoir quitté');
    if (VOIX === 'fausse') verifie(await J.page.evaluate(() => !speechSynthesis.speaking), ou, 'la voix continue après avoir quitté la mission');
    // 4. tourner l'écran pendant une mission
    await J.clic('.marche[data-m="1"]'); await J.attendre(500); await J.clic('.carre[data-id="p4-haricot"]'); await J.attendre(600); await J.page.setViewportSize({ width: H, height: L }); await J.attendre(500); J.ou = H + 'x' + L + ' (tourné)'; await J.mesure('bêtises ordre tourné'); await J.photo('betises-tourne');
    await J.page.setViewportSize({ width: L, height: H }); J.ou = L + 'x' + H; await J.attendre(300);
    // 5. le son coupé : la mission se joue quand même, la suite arrive sans la voix
    await J.clic('#btn-son'); verifie((await J.memoire()).muet === true, ou, 'le son coupé n’est pas gardé');
    for (let k = 0; k < 4; k++) { await J.clic('.carte-ordre[data-i="' + k + '"]'); await J.attendre(500); }
    await J.page.waitForSelector('#fin:not([hidden])', { timeout: 15000 }).catch(() => defaut(ou, 'son coupé : la mission ne se termine pas'));
    // 6. le toucher qui traîne sur la fiche de fin ne passe pas à la suite
    const s = await J.point('#fin-suite'); await J.attendre(900); await J.clic('#fin-jardin'); await J.attendre(500); verifie(await J.ecran() === 'jardin', ou, '« Le jardin » ne ramène pas au jardin');
    await J.clic('#btn-son'); await J.clic('#btn-jardin'); await J.attendre(400); verifie(await J.ecran() === 'accueil', ou, 'le bouton Âge ne ramène pas à l’accueil');
    verifie(await J.page.evaluate(() => { const l = document.querySelector('#lien-jeux'); return l && l.getAttribute('href') === '../jeux/'; }), ou, 'le lien de retour aux jeux a changé');
    await J.ctx.close();
  }
}

/* ───────── la sauvegarde : celle de la première version du jeu, une sauvegarde abîmée, pas de sauvegarde du tout ───────── */
async function sauvegarde(nav, URL) {
  dit('Sauvegarde…');
  const [L, H] = TAILLES[TAILLES.length - 1];
  // la première version : huit missions par âge, 1 à 3 graines d'or chacune
  const vieille = { muet: true, fait: { 4: { semer: 3, soif: 3, grandit: 3, quiestce: 3, ouca: 3, fruitlegume: 3, abeilles: 3, recolte: 3 }, 7: { germer: 2, parties: 1 } } };
  const faits = J => J.page.evaluate(() => [...document.querySelectorAll('.carre.fait')].map(b => b.dataset.id).sort().join(' ')), aller = async (J, e) => { await J.clic('.marche[data-m="' + e + '"]'); await J.attendre(500); };
  const attendu = { 0: 'a4-quiestce e4-recolte e4-tomate p4-abeille p4-radis', 1: 'a4-fruits e4-ou p4-haricot', 2: 'h7-chaleur p7-germe', 3: 'a7-planche', 4: '', 5: '' };
  let J = await ouvrir(nav, L, H, URL, JSON.stringify(vieille));
  await J.clic('.age[data-age="4"]'); await J.attendre(500);
  for (const e in attendu) { await aller(J, e); const f = await faits(J); verifie(f === attendu[e], 'sauvegarde', 'étape ' + e + ' : l’ancienne progression n’est pas reprise (' + f + ')'); if (e === '0') await J.photo('sauvegarde-ancienne-0'); }
  verifie(await J.page.evaluate(() => document.querySelector('#btn-son').getAttribute('aria-pressed') === 'true'), 'sauvegarde', 'le son coupé de l’ancienne version est oublié');
  // une mission de plus : la sauvegarde est réécrite sans rien perdre, et relue telle quelle
  await aller(J, 3); const m = await J.page.evaluate(() => window.Potager.parId['h7-bilan']); await jouerMission(J, 3, m, true); await fermerFin(J, 3, m);
  const memo = await J.memoire();
  verifie(memo.fait[7]['h7-bilan'] === 1 && memo.fait[7]['p7-germe'] === 1 && memo.fait[4]['p4-radis'] === 1, 'sauvegarde', 'la sauvegarde réécrite a perdu des missions');
  await J.page.reload(); await J.attendre(400); await entrerEtape(J, 3);
  verifie(await faits(J) === 'a7-planche h7-bilan', 'sauvegarde', 'la progression n’est pas relue après rechargement');
  await J.ctx.close();
  // la version d'avant les étapes, série 4 entière (ses quatre paquets déjà donnés) : tout reste fait, l'étoile n'est pas fêtée une deuxième fois, on entre à l'étape 1
  const P4 = require('../grands.js').MISSIONS[4].filter(z => ['p4-semer', 'e4-arroser'].indexOf(z.id) < 0), serie4 = { muet: false, fait: { 4: P4.reduce((o, z) => { o[z.id] = 1; return o; }, {}), 7: {}, 9: {} }, saisons: { 4: { printemps: 1, ete: 1, automne: 1, hiver: 1 }, 7: {}, 9: {} } };
  J = await ouvrir(nav, L, H, URL, JSON.stringify(serie4)); await J.clic('.age[data-age="4"]'); await J.attendre(600);
  verifie(await J.page.evaluate(() => document.querySelector('.marche.ici').dataset.m === '1' && document.querySelector('.marche[data-m="0"]').classList.contains('faite')), 'sauvegarde', 'série 4 finie : on n’entre pas à l’étape 1'); verifie((await faits(J)).split(' ').length === 8, 'sauvegarde', 'série 4 finie : il manque des missions à l’étape 1');
  await aller(J, 0); await jouerMission(J, 0, P4.find(z => z.id === 'h4-recolte'), true); await J.clic('#fin-suite'); await J.attendre(600); verifie(!await J.page.locator('.finale').count(), 'sauvegarde', 'une étape déjà récompensée est fêtée deux fois');
  const m4 = await J.memoire(); verifie(m4.saisons[4].hiver === 1 && m4.etapes[0] === 1, 'sauvegarde', 'les anciennes saisons sont perdues'); await J.ctx.close();
  // des sauvegardes abîmées : le jeu démarre quand même, à zéro
  for (const abimee of ['{', 'null', '[]', '"x"', '{"fait":7}', '{"fait":{"4":null,"7":[1,2]},"saisons":"x","etapes":3}', '{"fait":{"4":{"__proto__":1,"constructor":1,"toString":1}},"etapes":null}']) {
    J = await ouvrir(nav, L, H, URL, abimee); await J.clic('.age[data-age="4"]'); await J.attendre(400);
    verifie(await J.ecran() === 'jardin' && await J.page.evaluate(() => document.querySelectorAll('.carre').length === 8 && !document.querySelector('.carre.fait')), 'sauvegarde', 'sauvegarde abîmée mal digérée : ' + abimee);
    await J.ctx.close();
  }
  // au retour de l'album de cartes, on retrouve son jardin
  J = await ouvrir(nav, L, H, URL); await J.page.evaluate(c => sessionStorage.setItem(c + '-retour', '3'), CLE); await J.page.reload(); await J.attendre(500);
  verifie(await J.ecran() === 'jardin' && await J.page.evaluate(() => document.querySelector('.marche.ici').dataset.m === '3'), 'sauvegarde', 'au retour de l’album, on ne retrouve pas son jardin');
  await J.ctx.close();
}

(async () => {
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  const serveur = await servir(), URL = 'http://127.0.0.1:' + serveur.address().port + '/jeu-potager/', nav = await chromium.launch(), t0 = Date.now();
  const veut = p => !SEUL || SEUL.indexOf(p) >= 0;
  try {
    if (veut('parcours')) await parcours(nav, URL);
    if (veut('betises') && !MISSIONS) await betises(nav, URL);
    if (veut('sauvegarde') && !MISSIONS) await sauvegarde(nav, URL);
  } finally { await nav.close(); serveur.close(); }
  dit('\n' + controles + ' contrôles en ' + Math.round((Date.now() - t0) / 1000) + ' s' + (CAPTURES ? ', captures dans ' + CAPTURES : ''));
  if (defauts.length) { dit(defauts.length + ' défaut(s) :\n - ' + defauts.join('\n - ')); process.exit(1); }
  dit('Aucun défaut.');
})().catch(e => { console.error(e); process.exit(1); });
