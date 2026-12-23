#!/usr/bin/env node
/* Joue « La machine à remonter le temps » de bout en bout, comme un enfant sur une tablette, et relève les défauts.
 *
 * Usage :
 *   node jeu-histoire/outils/jouer.js [dossier-des-captures] [options]
 *
 *   dossier-des-captures   où ranger les PNG (par défaut : un dossier temporaire hors du dépôt, affiché à la fin)
 *   --url URL              jouer sur un site déjà servi (ex. http://127.0.0.1:8000/jeu-histoire/) ;
 *                          sans cette option, le script sert lui-même le dépôt sur un port libre, puis l'arrête
 *   --tailles 1180x820,…   tailles d'écran (par défaut : 1180x820,820x1180,1024x768,844x390,390x844)
 *   --ages 4,7             âges à jouer (par défaut : les deux)
 *   --lent                 attentes réelles du jeu (par défaut « ?vite » : les attentes du jeu sont raccourcies,
 *                          mais les touchers restent de vrais touchers)
 *   --sans-epreuves        ne joue que les parties (pas les épreuves de robustesse)
 *   --sans-captures        ne prend aucune capture
 *
 * Ce qui est fait : les deux âges à toutes les tailles, toutes les missions jusqu'au bout, avec de vrais touchers
 * (écran tactile émulé, glisser au doigt pour les frises), une erreur volontaire à chaque étape pour lire l'aide.
 * À chaque écran : erreurs de console, débordement de page, éléments hors écran, cibles de moins de 44 px,
 * textes coupés, contenus qui obligent à faire défiler. Puis les épreuves : sauvegarde abîmée, localStorage interdit,
 * pas de voix, paquet.js absent, prefers-reduced-motion, son coupé, rechargement et retour en cours de partie,
 * double toucher, deux doigts, toucher au hasard, variété des tirages.
 * Sortie : 0 si tout va bien, 1 s'il y a au moins un défaut (la liste est affichée).
 */
'use strict';
const path = require('path'), http = require('http'), fs = require('fs'), os = require('os');
const { chromium } = require('playwright');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf('--' + n); return i >= 0 ? args[i + 1] : d; };
const drapeau = n => args.indexOf('--' + n) >= 0;
const AVEC_VALEUR = ['url', 'tailles', 'ages'];
const libres = args.filter((a, i) => !a.startsWith('--') && !(i > 0 && AVEC_VALEUR.indexOf(args[i - 1].slice(2)) >= 0 && args[i - 1].startsWith('--')));
const LENT = drapeau('lent'), CAPTURES = !drapeau('sans-captures');
const DOSSIER = libres[0] ? path.resolve(libres[0]) : fs.mkdtempSync(path.join(os.tmpdir(), 'jeu-histoire-captures-'));
const TAILLES = opt('tailles', '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
const AGES = opt('ages', '4,7').split(',');
const RACINE = path.resolve(__dirname, '..', '..');
const TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml', '.json': 'application/json' };
const CLE = 'jeu-histoire-v1';

function servir() {
  return new Promise(ok => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.endsWith('/')) p += 'index.html';
      const f = path.join(RACINE, p); if (!f.startsWith(RACINE)) { r.writeHead(403); return r.end(); }
      fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); return r.end('404'); } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', () => ok(s));
  });
}

/* ---------- Le relevé des défauts ---------- */
const defauts = new Map(), notes = new Map();
const defaut = (ou, quoi) => { const k = quoi; if (!defauts.has(k)) defauts.set(k, []); if (defauts.get(k).indexOf(ou) < 0) defauts.get(k).push(ou); };
const note = (ou, quoi) => { if (!notes.has(quoi)) notes.set(quoi, []); if (notes.get(quoi).indexOf(ou) < 0) notes.get(quoi).push(ou); };
const norm = s => String(s == null ? '' : s).replace(/<[^>]+>/g, '').replace(/[\u00a0\u202f]/g, ' ').replace(/’/g, '\'').replace(/\s+/g, ' ').trim();

/* Ce script tourne dans la page avant le jeu : il note les aides affichées et les erreurs. */
function espion() {
  window.__aides = []; window.__erreurs = [];
  addEventListener('error', e => window.__erreurs.push(String(e.message)));
  addEventListener('unhandledrejection', e => window.__erreurs.push('promesse : ' + String(e.reason)));
  document.addEventListener('DOMContentLoaded', () => {
    let dernier = '';
    new MutationObserver(() => {
      document.querySelectorAll('.aide').forEach(a => { const p = a.querySelector('p'); if (!p || a.hidden) return; const t = a.className.replace(/\s*visible\s*/, ' ').trim() + '|' + p.textContent; if (t !== dernier) { dernier = t; window.__aides.push({ classe: a.className, texte: p.textContent, tout: a.textContent }); } });
      const r = document.querySelector('#reponse'); if (r && r.textContent && r.textContent !== window.__reponse) { window.__reponse = r.textContent; window.__aides.push({ classe: 'reponse', texte: r.textContent, tout: r.textContent }); }
    }).observe(document.documentElement, { subtree: true, childList: true, characterData: true });
  });
}

/* Le contrôle d'un écran, dans la page. */
function controleDansLaPage() {
  const pb = [], W = innerWidth, H = innerHeight;
  const nom = el => { let s = el.tagName.toLowerCase(); if (el.id) s += '#' + el.id; const c = typeof el.className === 'string' ? el.className : (el.className && el.className.baseVal) || ''; if (c) s += '.' + c.trim().split(/\s+/).filter(z => !/^(visible|arrive|nouvelle|ouvert|oui|non|indice|pop|choisie|attend)$/.test(z)).join('.'); if (el.dataset && el.dataset.id) s += '[' + el.dataset.id + ']'; return s; };
  const visible = el => { for (let p = el; p && p.nodeType === 1; p = p.parentElement) { if (p.hidden) return false; const s = getComputedStyle(p); if (s.display === 'none' || s.visibility === 'hidden' || (p === el && +s.opacity === 0)) return false; } const r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0; };
  const defile = el => { for (let p = el.parentElement; p; p = p.parentElement) { const s = getComputedStyle(p); if (/(auto|scroll)/.test(s.overflowY) && p.scrollHeight > p.clientHeight + 2) return p; } return null; };
  const vu = s => { const e = document.querySelector(s); return e && visible(e) ? e : null; };
  if (vu('#voyage') && !document.querySelector('#voyage').classList.contains('arrive')) return pb;
  const racine = vu('#carnet') || vu('#fin') || document.body;
  const de = document.documentElement;
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1 || document.body.scrollWidth > W + 1) pb.push('la page déborde (' + de.scrollWidth + 'x' + de.scrollHeight + ' pour ' + W + 'x' + H + ')');
  // cibles
  racine.querySelectorAll('button, a[href], .objet .touche').forEach(el => {
    if (el.disabled || !visible(el)) return;
    if (el.closest('.objet') && (el.closest('.objet').classList.contains('pris') || el.closest('.objet').classList.contains('repart'))) return;
    const r = el.getBoundingClientRect(), d = defile(el);
    if (Math.min(r.width, r.height) < 43.5) pb.push('cible de moins de 44 px : ' + nom(el.closest('.objet') || el) + ' (' + Math.round(r.width) + 'x' + Math.round(r.height) + ')');
    if (!d && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) pb.push('hors écran : ' + nom(el.closest('.objet') || el) + ' (' + [r.left, r.top, r.right, r.bottom].map(Math.round).join(',') + ')');
    if (el.closest('#hublot') && el.closest('.objet')) { const h = document.querySelector('#hublot').getBoundingClientRect(), cx = r.left + r.width / 2, cy = r.top + r.height / 2; if (cx < h.left + 8 || cx > h.right - 8 || cy < h.top + 8 || cy > h.bottom - 8) pb.push('objet hors du hublot : ' + nom(el.closest('.objet'))); }
  });
  // contenus qui obligent à faire défiler (sauf le carnet, fait pour ça)
  ['#machine', '.tableau', '#fin', '#aide-scene', '#aide-tableau'].forEach(s => { const e = vu(s); if (e && racine.contains(e) || e && e === racine) { if (e.scrollHeight > e.clientHeight + 2) pb.push('il faut faire défiler : ' + s + ' (' + e.scrollHeight + ' pour ' + e.clientHeight + ')'); if (e.scrollWidth > e.clientWidth + 2) pb.push('débordement horizontal : ' + s + ' (' + e.scrollWidth + ' pour ' + e.clientWidth + ')'); } });
  // textes coupés ou qui sortent de leur boîte
  racine.querySelectorAll('*').forEach(el => {
    if (el.closest('svg') || !visible(el)) return;
    const texte = Array.from(el.childNodes).some(n => n.nodeType === 3 && n.textContent.trim());
    if (!texte) return;
    const s = getComputedStyle(el);
    if ((s.overflowX !== 'visible' || s.textOverflow === 'ellipsis') && el.scrollWidth > el.clientWidth + 1) pb.push('texte coupé : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 40) + ' »');
    const boite = el.closest('.carte, .case, .aide, .consigne, .carte-fin, .bouton-rond, .epoque, .page, .raison, .gros, .petit, .age, .tampon, .cahier header');
    const g = document.createRange(); g.selectNodeContents(el); const r = g.getBoundingClientRect(), e = el.getBoundingClientRect();
    if (r.width && boite && boite !== el) { const b = boite.getBoundingClientRect(); if (r.left < b.left - 2 || r.right > b.right + 2 || e.top < b.top - 2 || e.bottom > b.bottom + 3) pb.push('texte qui sort de sa boîte : ' + nom(el) + ' dans ' + nom(boite) + ' « ' + el.textContent.trim().slice(0, 40) + ' »'); }
    if (r.width && !defile(el) && (r.left < -1 || r.right > W + 1 || r.top < -1 || r.bottom > H + 1)) pb.push('texte hors écran : ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 40) + ' »');
  });
  // le hublot et le tableau tiennent dans l'écran
  ['#hublot', '#tableau', '.carte-fin', '.cahier', '.consigne', '.barre'].forEach(s => { const e = vu(s); if (!e || !racine.contains(e) && racine !== document.body) return; const r = e.getBoundingClientRect(); if (r.left < -1 || r.right > W + 1 || r.top < -1 || r.bottom > H + 1) pb.push('hors écran : ' + s + ' (' + [r.left, r.top, r.right, r.bottom].map(Math.round).join(',') + ')'); });
  return pb;
}

/* ---------- Une partie ---------- */
function Joueur(page, ou, age, vite) {
  let n = 0;
  const J = {
    page, ou, age, vite,
    async capture(nom) { if (!CAPTURES) return; n++; await page.screenshot({ path: path.join(DOSSIER, ou.replace(/[^\w]+/g, '_') + '_' + String(n).padStart(3, '0') + '_' + nom + '.png') }).catch(() => {}); },
    async controle(ecran, capture) {
      await page.waitForTimeout(vite ? 120 : 350);
      const pb = await page.evaluate(controleDansLaPage).catch(e => ['contrôle impossible : ' + e.message]);
      pb.forEach(p => defaut(ou + ' ' + ecran, p));
      const err = await page.evaluate(() => window.__erreurs.splice(0)).catch(() => []);
      err.forEach(e => defaut(ou + ' ' + ecran, 'erreur JavaScript : ' + e));
      if (capture !== false) await J.capture(ecran);
    },
    async attendre(f, a, quoi, ms) {
      try { await page.waitForFunction(f, a, { timeout: ms || 20000, polling: 50 }); return true; }
      catch (e) { defaut(ou, 'BLOCAGE : ' + quoi); await J.capture('BLOCAGE'); throw new Error('blocage : ' + quoi + ' (' + ou + ')'); }
    },
    async point(sel) {
      return page.evaluate(sel => {
        const el = document.querySelector(sel); if (!el) return null;
        const r = el.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, hit = document.elementFromPoint(x, y);
        const o = el.closest('.objet');
        return { x, y, ok: !!hit && (el.contains(hit) || (o && hit.closest('.objet') === o)), par: hit ? (hit.id ? '#' + hit.id : hit.tagName + '.' + (hit.className.baseVal != null ? hit.className.baseVal : hit.className)) + (hit.closest('.aide') ? ' (bulle d\'aide)' : '') : 'rien', aide: !!(hit && hit.closest('.aide')), dans: x >= 0 && y >= 0 && x <= innerWidth && y <= innerHeight };
      }, sel);
    },
    async toucher(sel, o) {
      o = o || {};
      let p = await J.point(sel); if (!p) { defaut(ou, 'introuvable : ' + sel); throw new Error('introuvable : ' + sel + ' (' + ou + ')'); }
      if (!p.dans) defaut(ou, 'cible hors écran : ' + sel);
      if (!p.ok && p.aide) {   // la bulle d'aide cache la cible : un enfant devrait d'abord la fermer
        note(ou, 'la bulle d\'aide recouvre ' + sel.replace(/\[data-id="[^"]+"\]/, '[…]'));
        if (await page.locator('.aide.visible .fermer').count()) { const f = await J.point('.aide.visible .fermer'); await page.touchscreen.tap(f.x, f.y); await page.waitForTimeout(120); }
        else await page.waitForTimeout(vite ? 200 : 6000);
        p = await J.point(sel);
      }
      if (!p.ok) { defaut(ou, 'cible masquée : ' + sel.replace(/\[data-id="[^"]+"\]/, '[…]') + ' par ' + p.par); await page.evaluate(sel => { const e = document.querySelector(sel); (e.closest('.objet') || e).dispatchEvent(new MouseEvent('click', { bubbles: true })); }, sel); return; }
      await page.touchscreen.tap(p.x, p.y);
      if (!o.sansPause) await page.waitForTimeout(vite ? 40 : 250);
    },
    aides() { return page.evaluate(() => window.__aides.slice()); },
    async derniereAide(depuis) { const a = await J.aides(); return a.length > depuis ? a[a.length - 1] : null; },
    async attendreAide(depuis, quoi) { await J.attendre(d => window.__aides.length > d, depuis, 'une aide après ' + quoi, 6000); return (await J.aides()).slice(depuis); },
    async suite() {
      if (vite && age === '4') return;   // à 4 ans la bulle passe toute seule ; en mode « vite », presque aussitôt
      await J.attendre(() => !!document.querySelector('#aide-suite'), null, 'le bouton « Continuer »', 8000);
      await page.waitForTimeout(vite ? 60 : 300);
      if (await page.locator('#aide-suite').count()) await J.toucher('#aide-suite').catch(() => {});
    }
  };
  return J;
}

// L'aide attendue contient-elle bien une explication (et pas seulement « essaie encore ») ?
function jugerAide(J, a, quoi, attendu) {
  if (!a) { defaut(J.ou, 'pas d\'aide après une erreur : ' + quoi); return; }
  const t = norm(a.texte);
  if (t.length < 30) defaut(J.ou, 'aide trop courte pour expliquer : « ' + t + ' » (' + quoi + ')');
  if (attendu && t.indexOf(norm(attendu)) < 0) defaut(J.ou, 'aide inattendue : « ' + t + ' » au lieu de « ' + norm(attendu) + ' » (' + quoi + ')');
}

const OBJ = id => '#hublot .objet[data-id="' + id + '"] .touche';

const JOUER = {
  async intrus(J, m, H) {
    const { page, age } = J;
    for (let i = 0; i < m.manches.length; i++) {
      await J.attendre(a => { const o = Array.from(document.querySelectorAll('#hublot .objet')).filter(z => a.ids.indexOf(z.dataset.id) >= 0); const p = document.querySelector('.pions'); return o.length === 1 && !o[0].classList.contains('trouve') && document.querySelectorAll('#hublot .objet').length === a.n + 1 && p && p.getAttribute('aria-label').indexOf('Étape ' + (a.i + 1) + ' ') === 0; }, { ids: m.manches.map(z => z.intrus), n: m.manches[i].n, i }, 'la manche ' + (i + 1) + ' de ' + m.id);
      const idIntrus = await page.evaluate(ids => Array.from(document.querySelectorAll('#hublot .objet')).map(z => z.dataset.id).find(id => ids.indexOf(id) >= 0), m.manches.map(z => z.intrus));
      if (i === 0) J.vus = []; if (J.vus.indexOf(idIntrus) >= 0) defaut(J.ou, 'le même intrus revient deux fois dans la mission ' + m.id); J.vus.push(idIntrus);
      const mm = m.manches.find(z => z.intrus === idIntrus);
      await page.waitForTimeout(J.vite ? 150 : 700);
      if (i === 0) await J.controle(m.id + '-intrus');
      const ids = await page.evaluate(() => Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id));
      const faux = ids.filter(id => id !== mm.intrus);
      if (i < 2) {
        let d = (await J.aides()).length;
        await J.toucher(OBJ(faux[0])); let a = (await J.attendreAide(d, 'un mauvais objet')).pop();
        jugerAide(J, a, m.id + ' mauvais objet ' + faux[0], H.OBJETS[faux[0]][age === '4' ? 'dit' : 'fait']);
        if (i === 0) await J.capture(m.id + '-intrus-aide');
        if (await page.evaluate(() => !document.querySelector('#fin').hidden)) defaut(J.ou, 'mission gagnée après une erreur (' + m.id + ')');
        d = (await J.aides()).length; await J.toucher(OBJ(faux[1])); await J.attendreAide(d, 'un deuxième mauvais objet').catch(() => {});
        if (!await page.evaluate(id => document.querySelector('#hublot .objet[data-id="' + id + '"]').classList.contains('indice'), mm.intrus)) defaut(J.ou, 'pas de coup de pouce après deux erreurs (' + m.id + ')');
      }
      const d = (await J.aides()).length;
      await J.toucher(OBJ(mm.intrus));
      if (age === '4') { const a = (await J.attendreAide(d, 'l\'intrus')).pop(); if (!a || !/bon/.test(a.classe)) defaut(J.ou, 'pas de bravo après l\'intrus (' + m.id + ')'); if (i === 0) await J.capture(m.id + '-intrus-bravo'); await J.suite(); }
      else {
        await J.attendre(() => document.querySelectorAll('.raison').length === 3, null, 'les trois raisons de ' + m.id);
        if (i === 0) await J.controle(m.id + '-raisons');
        const textes = await page.evaluate(() => Array.from(document.querySelectorAll('.raison')).map(b => b.textContent));
        const kOk = textes.findIndex(t => norm(t) === norm(mm.raisons.find(r => r.ok).t)), kNon = textes.findIndex((t, k) => k !== kOk);
        const mauvaise = mm.raisons.find(r => norm(r.t) === norm(textes[kNon]));
        let dd = (await J.aides()).length;
        await J.toucher('.raison:nth-child(' + (kNon + 1) + ')');
        const a = (await J.attendreAide(dd, 'une mauvaise raison')).pop(); jugerAide(J, a, m.id + ' mauvaise raison', mauvaise && mauvaise.non);
        if (i === 0) await J.controle(m.id + '-raison-fausse');
        dd = (await J.aides()).length;
        await J.toucher('.raison:nth-child(' + (kOk + 1) + ')');
        const b = (await J.attendreAide(dd, 'la bonne raison')).pop(); if (!b || norm(b.texte) !== norm(mm.bravo)) defaut(J.ou, 'bravo inattendu après la bonne raison (' + m.id + ') : ' + (b && b.texte));
        if (i === 0) await J.controle(m.id + '-raison-juste');
        await J.suite();
      }
    }
  },
  async cache(J, m, H) {
    const { page } = J;
    await J.attendre(n => document.querySelectorAll('#hublot .objet').length >= n, m.chercher.length, 'les objets de ' + m.id);
    await page.waitForTimeout(J.vite ? 150 : 700);
    await J.controle(m.id + '-cache');
    const etat = () => page.evaluate(() => ({ tous: Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id), reste: Array.from(document.querySelectorAll('.a-trouver span')).map((s, k) => s.classList.contains('trouve') ? null : s.title) }));
    let e = await etat();
    const cherches = await page.evaluate(() => Array.from(document.querySelectorAll('.a-trouver span')).map(s => s.title));
    if (cherches.length !== m.chercher.length) defaut(J.ou, 'la liste à trouver n\'a pas ' + m.chercher.length + ' objets (' + m.id + ')');
    const idDe = un => Object.keys(H.OBJETS).find(id => norm(H.OBJETS[id].un) === norm(un));
    const aTrouver = cherches.map(idDe), leurres = e.tous.filter(id => aTrouver.indexOf(id) < 0);
    if (leurres.length) {
      const d = (await J.aides()).length; await J.toucher(OBJ(leurres[0])); const a = (await J.attendreAide(d, 'un leurre')).pop();
      jugerAide(J, a, m.id + ' leurre', H.OBJETS[leurres[0]].dit); await J.capture(m.id + '-cache-aide');
    }
    for (let k = 0; k < aTrouver.length; k++) {
      const d = (await J.aides()).length;
      await J.toucher(OBJ(aTrouver[k]));
      await J.attendre(id => document.querySelector('#hublot .objet[data-id="' + id + '"]').classList.contains('pris'), aTrouver[k], 'l\'objet trouvé ' + aTrouver[k]);
      const a = (await J.attendreAide(d, 'un objet trouvé')).pop(); if (!a || !/bon/.test(a.classe) || norm(a.texte).length < 25) defaut(J.ou, 'rien à retenir après un objet trouvé (' + m.id + ')');
      if (k === 0) await J.capture(m.id + '-cache-bravo');
    }
    await J.suite();
  },
  async habille(J, m) {
    const { page } = J;
    for (let k = 0; k < m.etapes.length; k++) {
      const e = m.etapes[k];
      await J.attendre(a => { const q = document.querySelector('#q-habille'); return q && q.textContent.replace(/\u00a0/g, ' ') === a.q.replace(/\u00a0/g, ' ') && document.querySelectorAll('#choix .carte:not(:disabled)').length === a.n; }, { q: e.q, n: e.choix.length }, 'l\'étape ' + (k + 1) + ' de ' + m.id);
      if (k === 0) await J.controle(m.id + '-habille');
      const ordre = await page.evaluate(() => Array.from(document.querySelectorAll('#choix .carte')).map(b => b.dataset.id));
      const faux = ordre.find(id => id !== e.bon);
      let d = (await J.aides()).length; await J.toucher('#choix .carte[data-id="' + faux + '"]');
      jugerAide(J, (await J.attendreAide(d, 'un mauvais habit')).pop(), m.id + ' ' + faux, e.non[faux]);
      if (k === 0) await J.capture(m.id + '-habille-aide');
      d = (await J.aides()).length; await J.toucher('#choix .carte[data-id="' + e.bon + '"]');
      const a = (await J.attendreAide(d, 'le bon habit')).pop(); if (!a || norm(a.texte) !== norm(e.oui)) defaut(J.ou, 'bravo inattendu (' + m.id + ') : ' + (a && a.texte));
      if (k === 1) await J.controle(m.id + '-habille-2');
      await J.suite();
    }
  },
  async ordre(J, m) {
    const { page } = J;
    for (let i = 0; i < m.manches.length; i++) {
      await J.attendre(a => { const c = Array.from(document.querySelectorAll('#pioche .carte')), p = document.querySelector('.pions'); return c.length > 1 && c.every(b => !b.disabled) && !document.querySelector('.case.pleine') && p && p.getAttribute('aria-label').indexOf('Étape ' + (a + 1) + ' ') === 0; }, i, 'la manche ' + (i + 1) + ' de ' + m.id);
      const pioche = await page.evaluate(() => Array.from(document.querySelectorAll('#pioche .carte')).map(b => b.dataset.id));
      const mm = m.manches.find(z => z.cartes.slice().sort().join() === pioche.slice().sort().join());
      if (!mm) { defaut(J.ou, 'manche inconnue dans ' + m.id + ' : ' + pioche.join()); throw new Error('manche inconnue'); }
      if (pioche.join() === mm.cartes.join()) defaut(J.ou, 'les images à ranger sont déjà dans l\'ordre (' + m.id + ')');
      if (i === 0) await J.controle(m.id + '-ordre');
      let d = (await J.aides()).length; await J.toucher('#pioche .carte[data-id="' + mm.cartes[mm.cartes.length - 1] + '"]');
      jugerAide(J, (await J.attendreAide(d, 'une carte dans le désordre')).pop(), m.id + ' désordre', mm.aide);
      if (i === 0) await J.capture(m.id + '-ordre-aide');
      for (const id of mm.cartes) await J.toucher('#pioche .carte[data-id="' + id + '"]');
      await J.attendre(n => document.querySelectorAll('.case.pleine').length === n, mm.cartes.length, 'les cases pleines de ' + m.id);
      if (i === 0) await J.controle(m.id + '-ordre-fin');
      await J.suite();
    }
  },
  async vie(J, m) {
    const { page } = J;
    for (let i = 0; i < m.questions.length; i++) {
      await J.attendre(a => { const h = document.querySelector('.question-vie'), p = document.querySelector('.pions'); return h && document.querySelectorAll('.reponses .reponse:not(:disabled)').length === 3 && p && p.getAttribute('aria-label').indexOf('Étape ' + (a + 1) + ' ') === 0; }, i, 'la question ' + (i + 1) + ' de ' + m.id);
      const titre = await page.evaluate(() => document.querySelector('.question-vie').textContent), q = m.questions.find(z => norm(z.q) === norm(titre));
      if (!q) { defaut(J.ou, 'question inconnue dans ' + m.id + ' : ' + titre); throw new Error('question inconnue'); }
      if (J.questions && i > 0 && J.questions.indexOf(q.q) >= 0) defaut(J.ou, 'la même question revient deux fois dans ' + m.id); (J.questions = i === 0 ? [] : J.questions).push(q.q);
      await J.controle(m.id + '-vie' + (i + 1), i === 0);
      const textes = await page.evaluate(() => Array.from(document.querySelectorAll('.reponses .reponse')).map(b => b.textContent));
      const kOk = textes.findIndex(t => norm(t) === norm(q.choix.find(c => c.ok).t)), kNon = textes.findIndex((t, k) => k !== kOk), faux = q.choix.find(c => norm(c.t) === norm(textes[kNon]));
      let d = (await J.aides()).length; await J.toucher('.reponses .reponse:nth-child(' + (kNon + 1) + ')');
      jugerAide(J, (await J.attendreAide(d, 'une mauvaise réponse')).pop(), m.id + ' q' + (i + 1), faux && faux.non);
      await J.controle(m.id + '-vie' + (i + 1) + '-aide', i === 0);
      d = (await J.aides()).length; await J.toucher('.reponses .reponse:nth-child(' + (kOk + 1) + ')');
      const a = (await J.attendreAide(d, 'la bonne réponse')).pop(); if (!a || norm(a.texte) !== norm(q.choix[kOk >= 0 ? q.choix.findIndex(c => c.ok) : 0].plus)) defaut(J.ou, 'explication inattendue (' + m.id + ' q' + (i + 1) + ') : ' + (a && a.texte));
      await J.controle(m.id + '-vie' + (i + 1) + '-bravo', i === 0);
      await J.suite();
    }
  },
  async ranger(J, m, H) {
    const { page } = J, n = m.cartes.length;
    J.noms = {}; m.cartes.forEach(id => { J.noms[id] = m.type === 'frise' ? H.EPOQUES.find(e => e.id === id).court : H.INVENTIONS[id].nom; });
    await J.attendre(n => document.querySelectorAll('#pioche .carte').length === n && document.querySelectorAll('.cases .case').length === n, n, 'les cartes de ' + m.id);
    await J.controle(m.id + '-frise');
    const C = id => '#pioche .carte[data-id="' + id + '"]', K = j => '.cases .case[data-j="' + j + '"]';
    // une case touchée sans carte : le jeu explique comment faire
    let d = (await J.aides()).length; await J.toucher(K(0)); jugerAide(J, (await J.attendreAide(d, 'une case sans carte')).pop(), m.id + ' case sans carte');
    // une carte au mauvais endroit
    d = (await J.aides()).length; await J.toucher(C(m.cartes[n - 1])); await J.toucher(K(0));
    const a = (await J.attendreAide(d, 'une carte mal placée')).pop(); jugerAide(J, a, m.id + ' mal placée'); if (a && !/trop tôt sur la frise/.test(norm(a.texte))) defaut(J.ou, 'aide inattendue pour une carte posée trop tôt sur la frise : ' + a.texte);
    await J.capture(m.id + '-frise-aide');
    if (await page.evaluate(() => document.querySelectorAll('.case.pleine').length)) defaut(J.ou, 'une carte mal placée a été acceptée (' + m.id + ')');
    await J.toucher(C(m.cartes[n - 1]));   // on la repose
    // les cartes « de même âge » peuvent s'échanger
    // (le jeu les accepte dans l'une ou l'autre case, puis les range à leur vraie place : la frise finie est toujours juste)
    const ordre = m.cartes.map((id, j) => ({ id, j, vrai: j }));
    (m.egaux || []).forEach(g => { const a = ordre.find(z => z.id === g[0]), b = ordre.find(z => z.id === g[1]); a.j = b.vrai; });
    const cdp = await page.context().newCDPSession(page);
    for (let k = 0; k < ordre.length; k++) {
      const z = ordre[k];
      if (k % 2 === 0) { await J.toucher(C(z.id)); await J.toucher(K(z.j)); }
      else {   // on glisse avec le doigt
        const a = await J.point(C(z.id)), b = await J.point(K(z.j));
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
        for (let s = 1; s <= 6; s++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (b.x - a.x) * s / 6, y: a.y + (b.y - a.y) * s / 6, id: 1 }] }); await page.waitForTimeout(16); }
        if (k === 1) await J.capture(m.id + '-frise-glisse');
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
        await page.waitForTimeout(350);   // un enfant ne retouche pas l'écran dans le dixième de seconde qui suit un glisser
      }
      await J.attendre(a => { const c = document.querySelector('.cases .case[data-j="' + a.vrai + '"]'); return c.classList.contains('pleine') && !document.querySelector('#pioche .carte[data-id="' + a.id + '"]'); }, z, 'la carte ' + z.id + ' posée (' + (k % 2 ? 'glissée' : 'touchée') + ') dans ' + m.id, 5000);
    }
    await cdp.detach();
    const fini = await page.evaluate(() => Array.from(document.querySelectorAll('.cases .case.pleine')).map(z => z.querySelector(':scope > span:not(.vignette)').textContent));
    if (fini.length !== n || m.cartes.some((id, j) => norm(fini[j]).indexOf(norm(J.noms[id])) !== 0)) defaut(J.ou, 'frise incomplète à la fin de ' + m.id);
    await J.controle(m.id + '-frise-fin');
    await J.suite();
  }
};
JOUER.frise = JOUER.ranger; JOUER.inventions = JOUER.ranger;

async function ouvrir(navigateur, url, taille, o) {
  o = o || {};
  const ctx = await navigateur.newContext(Object.assign({ viewport: { width: taille[0], height: taille[1] }, deviceScaleFactor: 1, hasTouch: true, isMobile: true, locale: 'fr-FR' }, o.contexte || {}));
  const page = await ctx.newPage();
  const journal = { erreurs: [], rates: [] };
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) journal.erreurs.push('console : ' + m.text()); });
  page.on('pageerror', e => journal.erreurs.push('exception : ' + e.message));
  page.on('response', r => { if (r.status() >= 400 && !/fonts\.(googleapis|gstatic)/.test(r.url())) journal.rates.push(r.status() + ' ' + r.url().replace(/^https?:\/\/[^/]+/, '')); });
  page.on('requestfailed', r => { if (!/fonts\.(googleapis|gstatic)/.test(r.url())) journal.rates.push('échec ' + r.url().replace(/^https?:\/\/[^/]+/, '')); else note('réseau', 'les polices de Google n\'ont pas pu être chargées ici : le jeu est vu avec la police de secours'); });
  await page.addInitScript(espion);
  if (o.avant) await page.addInitScript(o.avant, o.avantArg);
  if (o.routes) await o.routes(page);
  await page.goto(url + (o.vite === false ? '' : '?vite'), { waitUntil: 'load' });
  await page.evaluate(() => document.fonts && document.fonts.ready).catch(() => {});
  return { ctx, page, journal };
}
const rendre = (ou, journal, tolere) => { journal.erreurs.forEach(e => defaut(ou, e)); journal.rates.filter(r => !(tolere && tolere.test(r))).forEach(r => defaut(ou, 'ressource en échec : ' + r)); };

async function choisirAge(J) {
  await J.attendre(() => !document.querySelector('#accueil').hidden, null, 'l\'accueil');
  await J.toucher('.age[data-age="' + J.age + '"]');
  await J.attendre(() => !document.querySelector('#machine').hidden && document.querySelectorAll('.epoque').length === 6, null, 'le tableau de bord');
}
async function versMission(J, m) {
  // depuis le tableau de bord : on touche l'époque (elle lance sa première mission non faite)
  await J.toucher('.epoque-bouton[data-ep="' + m.ep + '"]');
}
async function attendreMission(J, m) {
  await J.attendre(c => !document.querySelector('#jeu').hidden && document.querySelector('#voyage').hidden && document.querySelector('#fin').hidden && !document.querySelector('#jeu').classList.contains('depart') && document.querySelector('#consigne-txt').textContent.replace(/[\u00a0’]/g, z => z === '’' ? '\'' : ' ') === c.replace(/[\u00a0’]/g, z => z === '’' ? '\'' : ' '), m.consigne, 'le début de la mission ' + m.id + ' (« ' + norm(m.consigne) + ' »)');
}
async function finMission(J, m, o) {
  const { page } = J; o = o || {};
  await J.attendre(() => !document.querySelector('#fin').hidden && !!document.querySelector('#fin-suite'), null, 'l\'écran de fin de ' + m.id, 25000);
  await page.waitForTimeout(J.vite ? 700 : 1500);
  await J.controle(m.id + '-fin');
  const f = await page.evaluate(() => ({ note: document.querySelector('.note-fin').textContent, titre: document.querySelector('.carte-fin h3').textContent, tampon: !!document.querySelector('.tampon-fin'), paquet: (document.querySelector('a.paquet') || {}).href || '' }));
  if (norm(f.note) !== norm(m.note)) defaut(J.ou, 'la phrase à retenir de ' + m.id + ' n\'est pas affichée');
  return f;
}

async function partie(navigateur, url, taille, age, o) {
  o = o || {};
  const ou = (o.nom || '') + taille.join('x') + ' ' + age + ' ans';
  const { ctx, page, journal } = await ouvrir(navigateur, url, taille, o);
  const J = Joueur(page, ou, age, o.vite !== false);
  try {
    await J.controle('accueil');
    const H = await page.evaluate(() => JSON.parse(JSON.stringify(window.Histoire)));
    const missions = H.MISSIONS[age];
    await choisirAge(J);
    await J.controle('machine');
    // une époque fermée : la machine explique pourquoi
    let d = (await J.aides()).length; await J.toucher('.epoque-bouton[data-ep="m"]');
    jugerAide(J, (await J.attendreAide(d, 'une époque fermée')).pop(), 'époque fermée'); await J.controle('machine-fermee');
    if (await page.evaluate(() => document.querySelector('#machine').hidden)) defaut(ou, 'une époque fermée s\'est ouverte');
    await page.waitForTimeout(J.vite ? 150 : 300);
    let tampons = 0, paquets = 0, surMachine = true;
    for (let i = 0; i < missions.length; i++) {
      const m = missions[i];
      if (surMachine) { await versMission(J, m); surMachine = false; }
      if (i === 0 && !J.vite) { await page.waitForTimeout(900); await J.capture('voyage'); }
      await attendreMission(J, m);
      await JOUER[m.type](J, m, H);
      const f = await finMission(J, m);
      if (f.tampon) tampons++; if (f.paquet) paquets++;
      const dernier = i === missions.length - 1, epFinie = dernier || missions[i + 1].ep !== m.ep;
      if (epFinie !== f.tampon) defaut(ou, 'tampon ' + (f.tampon ? 'inattendu' : 'manquant') + ' à la fin de ' + m.id);
      if (i === 1 && age === '7') { await J.toucher('#fin-carnet'); await J.attendre(() => !document.querySelector('#carnet').hidden, null, 'le carnet'); await J.controle('carnet-depuis-fin'); await J.toucher('#carnet-fermer'); await J.attendre(() => document.querySelector('#carnet').hidden, null, 'la fermeture du carnet'); }
      if (i === 2) { await J.toucher('#fin-machine'); await J.attendre(() => !document.querySelector('#machine').hidden && document.querySelector('#fin').hidden, null, 'le retour à la machine'); await J.controle('machine-en-cours'); surMachine = true; }
      else { await J.toucher('#fin-suite'); if (dernier) { await J.attendre(() => !document.querySelector('#machine').hidden && document.querySelector('#fin').hidden, null, 'le retour final à la machine'); surMachine = true; } }
    }
    if (tampons !== 6) defaut(ou, tampons + ' tampons au lieu de 6');
    if (paquets !== 6 && !o.sansPaquet) defaut(ou, paquets + ' paquets de cartes annoncés au lieu de 6');
    await J.controle('machine-finie');
    const bilan = await page.evaluate(a => { let m = null; try { m = JSON.parse(localStorage.getItem(a.cle)); } catch (e) { /* rien */ } let alb = null; try { alb = JSON.parse(localStorage.getItem('cartes-album-' + a.age)); } catch (e) { /* rien */ } return { m, alb, titre: document.querySelector('#titre-machine').textContent, finies: document.querySelectorAll('.epoque.finie').length, compte: document.querySelector('#compte-carnet').textContent }; }, { cle: CLE, age });
    if (!o.sansMemoire) {
      if (!bilan.m || Object.keys(bilan.m.fait[age]).length !== missions.length || Object.keys(bilan.m.tampons[age]).length !== 6) defaut(ou, 'sauvegarde incomplète à la fin : ' + JSON.stringify(bilan.m));
      if (!o.sansPaquet && (!bilan.alb || bilan.alb.paquets !== 6)) defaut(ou, 'album de cartes : ' + JSON.stringify(bilan.alb) + ' au lieu de 6 paquets');
    }
    if (bilan.finies !== 6 || !/toutes les époques/.test(bilan.titre) || +bilan.compte !== missions.length) defaut(ou, 'tableau de bord final incohérent : ' + JSON.stringify({ finies: bilan.finies, titre: bilan.titre, compte: bilan.compte }));
    // le carnet complet
    await J.toucher('#btn-carnet'); await J.attendre(() => !document.querySelector('#carnet').hidden, null, 'le carnet'); await J.controle('carnet');
    const carnet = await page.evaluate(() => ({ notes: document.querySelectorAll('.notes li').length, tampons: document.querySelectorAll('.page .tampon').length }));
    if (carnet.notes !== missions.length || carnet.tampons !== 6) defaut(ou, 'carnet incomplet : ' + JSON.stringify(carnet));
    await J.toucher('#carnet-fermer');
    // rejouer une mission déjà faite, puis revenir par le bouton « Machine »
    await J.toucher('.pastille[data-mission="' + missions[0].id + '"]'); await attendreMission(J, missions[0]);
    await J.toucher('#btn-machine'); await J.attendre(() => !document.querySelector('#machine').hidden, null, 'le retour par le bouton Machine');
    // changer d'âge ramène à l'accueil
    await J.toucher('#btn-age'); await J.attendre(() => !document.querySelector('#accueil').hidden, null, 'le retour à l\'accueil'); await J.controle('accueil-retour', false);
  } catch (e) { console.error('   ! ' + e.message.split('\n')[0]); defaut(ou, 'partie interrompue : ' + e.message.split('\n')[0]); }
  rendre(ou, journal, o.tolere);
  await ctx.close();
}

/* ---------- Les épreuves ---------- */
async function debutRapide(navigateur, url, age, o, suite) {
  // ouvre le jeu, choisit l'âge, joue la première mission jusqu'à l'écran de fin
  const taille = (o && o.taille) || [1024, 768], ou = 'épreuve « ' + o.nom + ' »';
  const { ctx, page, journal } = await ouvrir(navigateur, url, taille, o);
  const J = Joueur(page, ou, age, o.vite !== false);
  try {
    const H = await page.evaluate(() => JSON.parse(JSON.stringify(window.Histoire)));
    await choisirAge(J);
    if (suite) await suite(J, H, page);
    else { const m = H.MISSIONS[age][0]; await versMission(J, m); await attendreMission(J, m); await JOUER[m.type](J, m, H); await finMission(J, m); await J.controle(o.nom.replace(/[^\w]+/g, '-'), !!o.capture); }
  } catch (e) { console.error('   ! ' + e.message.split('\n')[0]); defaut(ou, 'épreuve interrompue : ' + e.message.split('\n')[0]); }
  rendre(ou, journal, o.tolere);
  await ctx.close();
}

async function epreuves(navigateur, url) {
  const poser = v => { try { localStorage.setItem('jeu-histoire-v1', v); } catch (e) { /* rien */ } };
  // 1. sauvegardes abîmées
  const abimees = ['pas du json', 'null', '[]', '42', '"texte"', '{"fait":null,"tampons":5}', '{"fait":{"4":null,"7":"x"},"tampons":{"4":[],"7":7},"muet":"oui"}', '{"fait":{"4":{"p1":"abc","zz":999,"p2":-3},"7":[1,2]},"tampons":{"4":{"p":"x","zz":1}}}', '{"fait":{"4":12,"7":true},"tampons":{"4":"abc","7":null}}', '{"muet":true,"fait":{"4":{"__proto__":1}},"tampons":[]}'];
  for (const v of abimees) for (const age of ['4', '7']) {
    await debutRapide(navigateur, url, age, { nom: 'sauvegarde abîmée ' + v + ' (' + age + ' ans)', avant: poser, avantArg: v }, async (J, H, page) => {
      const m = H.MISSIONS[age][0]; await J.controle('machine-abimee', false);
      await versMission(J, m); await attendreMission(J, m); await JOUER[m.type](J, m, H); await finMission(J, m);
      const s = await page.evaluate(c => localStorage.getItem(c), CLE); let ok = false;
      try { const z = JSON.parse(s); ok = z && typeof z.fait === 'object' && z.fait[age] && z.fait[age][m.id] === 1 && typeof z.tampons === 'object' && !Array.isArray(z.fait[age]) && typeof z.muet === 'boolean'; } catch (e) { /* rien */ }
      if (!ok) defaut(J.ou, 'la sauvegarde n\'est pas réparée après une mission : ' + s);
      await J.toucher('#fin-machine'); await J.attendre(() => !document.querySelector('#machine').hidden, null, 'la machine après une sauvegarde abîmée');
      const f = await page.evaluate(() => ({ faites: document.querySelectorAll('.pastille.faite').length, compte: document.querySelector('#compte-carnet').textContent }));
      if (f.faites < 1 || !/^\d+$/.test(f.compte)) defaut(J.ou, 'progression incohérente après une sauvegarde abîmée : ' + JSON.stringify(f));
      await J.toucher('#btn-carnet'); await J.attendre(() => !document.querySelector('#carnet').hidden, null, 'le carnet après une sauvegarde abîmée'); await J.controle('carnet-abime', false);
    });
  }
  // 2. localStorage interdit (il lève une exception dès qu'on le touche)
  for (const age of ['4', '7']) await debutRapide(navigateur, url, age, { nom: 'localStorage interdit (' + age + ' ans)', avant: () => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('interdit', 'SecurityError'); } }); } });
  await debutRapide(navigateur, url, '4', { nom: 'localStorage plein (setItem lève)', avant: () => { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } });
  // 3. pas de voix
  await debutRapide(navigateur, url, '4', { nom: 'speechSynthesis absent', vite: false, avant: () => { try { delete window.speechSynthesis; } catch (e) { /* rien */ } try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) { /* rien */ } try { delete window.SpeechSynthesisUtterance; window.SpeechSynthesisUtterance = undefined; } catch (e) { /* rien */ } } });
  await debutRapide(navigateur, url, '4', { nom: 'speechSynthesis sans voix française', avant: () => { const dit = []; window.__dit = dit; const faux = { getVoices: () => [{ lang: 'en-US', name: 'Anglaise' }], speak: u => dit.push(u.text), cancel() {}, addEventListener() {}, pause() {}, resume() {} }; try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* rien */ } } }, async (J, H, page) => {
    const m = H.MISSIONS['4'][0]; await versMission(J, m); await attendreMission(J, m); await page.waitForTimeout(500);
    const dit = await page.evaluate(() => window.__dit || []);
    if (!dit.length) note(J.ou, 'la voix n\'a pas été sollicitée dans le navigateur d\'essai');
    dit.forEach(t => { if (/<|&nbsp;|\bundefined\b/.test(t)) defaut(J.ou, 'texte dit avec des balises ou « undefined » : ' + t); });
    await JOUER[m.type](J, m, H); await finMission(J, m);
  });
  await debutRapide(navigateur, url, '4', { nom: 'speechSynthesis qui lève des exceptions', avant: () => { const faux = { getVoices() { throw new Error('non'); }, speak() { throw new Error('non'); }, cancel() { throw new Error('non'); }, addEventListener() { throw new Error('non'); } }; try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* rien */ } } });
  await debutRapide(navigateur, url, '4', { nom: 'pas de Web Audio', avant: () => { window.AudioContext = undefined; window.webkitAudioContext = undefined; } });
  // 4. paquet.js absent : l'époque se termine quand même, sans annonce de paquet
  await debutRapide(navigateur, url, '4', { nom: 'paquet.js absent (404)', tolere: /paquet\.js/, avant: poser, avantArg: JSON.stringify({ fait: { 4: { p2: 1 }, 7: {} }, tampons: { 4: {}, 7: {} } }), routes: p => p.route(/cartes\/paquet\.js/, r => r.fulfill({ status: 404, body: 'absent' })) }, async (J, H, page) => {
    const m = H.MISSIONS['4'][0]; await versMission(J, m); await attendreMission(J, m); await JOUER[m.type](J, m, H); const f = await finMission(J, m);
    if (!f.tampon) defaut(J.ou, 'pas de tampon sans paquet.js'); if (f.paquet) defaut(J.ou, 'un paquet est annoncé alors que paquet.js est absent');
  });
  await debutRapide(navigateur, url, '4', { nom: 'Paquet.donner qui lève une exception', avant: v => { try { localStorage.setItem('jeu-histoire-v1', v); } catch (e) { /* rien */ } const faux = { donner() { throw new Error('non'); } }; Object.defineProperty(window, 'Paquet', { get: () => faux, set() {}, configurable: true }); }, avantArg: JSON.stringify({ fait: { 4: { p2: 1 }, 7: {} }, tampons: { 4: {}, 7: {} } }) });
  // 5. son coupé : gardé après rechargement, et rien n'est dit
  await debutRapide(navigateur, url, '4', { nom: 'son coupé', avant: () => { const dit = []; window.__dit = dit; const faux = { getVoices: () => [{ lang: 'fr-FR', name: 'Française' }], speak: u => dit.push(u.text), cancel() {}, addEventListener() {} }; try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* rien */ } } }, async (J, H, page) => {
    await J.toucher('#btn-son');
    if (await page.evaluate(() => document.querySelector('#btn-son').getAttribute('aria-pressed')) !== 'true') defaut(J.ou, 'le bouton du son ne passe pas à « coupé »');
    await page.reload({ waitUntil: 'load' });
    if (await page.evaluate(() => document.querySelector('#btn-son').getAttribute('aria-pressed')) !== 'true') defaut(J.ou, 'le son coupé n\'est pas gardé après rechargement');
    await page.evaluate(() => { window.__dit.length = 0; });
    await choisirAge(J); const m = H.MISSIONS['4'][0]; await versMission(J, m); await attendreMission(J, m); await JOUER[m.type](J, m, H); await finMission(J, m);
    const dit = await page.evaluate(() => window.__dit.slice()); if (dit.length) defaut(J.ou, 'la voix parle alors que le son est coupé : ' + dit[0]);
  });
  // 6. rechargement et retour en cours de partie
  await debutRapide(navigateur, url, '7', { nom: 'rechargement en cours de partie' }, async (J, H, page) => {
    const ms = H.MISSIONS['7']; await versMission(J, ms[0]); await attendreMission(J, ms[0]); await JOUER[ms[0].type](J, ms[0], H); await finMission(J, ms[0]);
    await J.toucher('#fin-suite'); await attendreMission(J, ms[1]);
    await J.toucher('.reponses .reponse:nth-child(1)');
    await page.reload({ waitUntil: 'load' });
    await choisirAge(J); await J.controle('apres-rechargement', false);
    const e = await page.evaluate(() => ({ faites: Array.from(document.querySelectorAll('.pastille.faite')).map(p => p.dataset.mission), prochaine: (document.querySelector('.pastille.prochaine') || { dataset: {} }).dataset.mission }));
    if (e.faites.join() !== ms[0].id || e.prochaine !== ms[1].id) defaut(J.ou, 'progression perdue ou fausse après rechargement : ' + JSON.stringify(e));
    await versMission(J, ms[1]); await attendreMission(J, ms[1]);
    // retour du navigateur, puis « suivant » : le jeu reste jouable
    await page.goto(page.url().replace(/jeu-histoire\/.*$/, 'jeux/'), { waitUntil: 'load' }).catch(() => {});
    await page.goBack({ waitUntil: 'load' }).catch(() => {});
    await page.waitForTimeout(300);
    await J.attendre(() => !!document.querySelector('.age') && !!window.Histoire, null, 'le jeu après un retour du navigateur');
    const visible = await page.evaluate(() => ['accueil', 'machine', 'jeu'].filter(e => !document.querySelector('#' + e).hidden));
    if (visible.length !== 1) defaut(J.ou, 'écrans visibles après retour : ' + visible.join('+'));
    if (visible[0] === 'accueil') await choisirAge(J); else if (visible[0] === 'jeu') { await J.toucher('#btn-machine'); await J.attendre(() => !document.querySelector('#machine').hidden, null, 'la machine après un retour'); }
    await versMission(J, ms[1]); await attendreMission(J, ms[1]); await JOUER[ms[1].type](J, ms[1], H); await finMission(J, ms[1]);
  });
  // 7. le lien de retour vers les jeux
  await debutRapide(navigateur, url, '4', { nom: 'lien retour' }, async (J, H, page) => {
    const href = await page.evaluate(() => document.querySelector('#lien-jeux').getAttribute('href')); if (href !== '../jeux/') defaut(J.ou, 'le lien retour a changé : ' + href);
    await J.toucher('#lien-jeux'); await page.waitForURL(/\/jeux\/$/, { timeout: 8000 }).catch(() => defaut(J.ou, 'le lien retour ne mène pas à ../jeux/'));
  });
  // 8. double toucher partout où il pourrait faire avancer deux fois
  const doubleSur = async (J, sel) => { const p = await J.point(sel); if (!p) return; await J.page.touchscreen.tap(p.x, p.y); await J.page.touchscreen.tap(p.x, p.y); await J.page.waitForTimeout(150); };
  for (const age of ['4', '7']) await debutRapide(navigateur, url, age, { nom: 'double toucher (' + age + ' ans)', vite: false, avant: poser, avantArg: JSON.stringify({ muet: true, fait: { 4: {}, 7: {} }, tampons: { 4: {}, 7: {} } }) }, async (J, H, page) => {
    const ms = H.MISSIONS[age], m = ms[0];
    await doubleSur(J, '.epoque-bouton[data-ep="p"]'); await attendreMission(J, m); await page.waitForTimeout(800);
    if (age === '7') {
      const intrusIci = () => page.evaluate(ids => Array.from(document.querySelectorAll('#hublot .objet')).map(z => z.dataset.id).find(id => ids.indexOf(id) >= 0), m.manches.map(z => z.intrus));
      const bonne = mm => page.evaluate(t => Array.from(document.querySelectorAll('.raison')).findIndex(b => b.textContent.replace(/\u00a0/g, ' ').replace(/’/g, '\'') === t), norm(mm.raisons.find(r => r.ok).t));
      const id1 = await intrusIci(), m1 = m.manches.find(z => z.intrus === id1);
      await doubleSur(J, OBJ(id1)); await J.attendre(() => document.querySelectorAll('.raison').length === 3, null, 'les raisons après un double toucher');
      await doubleSur(J, '.raison:nth-child(' + (await bonne(m1) + 1) + ')'); await J.attendre(() => !!document.querySelector('#aide-suite'), null, 'le bravo après un double toucher');
      await page.waitForTimeout(350); await doubleSur(J, '#aide-suite');
      await J.attendre(() => (document.querySelector('.pions') || { getAttribute: () => '' }).getAttribute('aria-label').indexOf('Étape 2 ') === 0, null, 'la manche 2 après un double toucher sur Continuer', 6000);
      await page.waitForTimeout(700);
      const e = await page.evaluate(() => ({ n: document.querySelectorAll('#hublot .objet').length, fin: !document.querySelector('#fin').hidden }));
      if (e.fin || e.n !== m.manches[1].n + 1) defaut(J.ou, 'un double toucher sur « Continuer » a fait sauter une manche : ' + JSON.stringify(e));
      const id2 = await intrusIci(), m2 = m.manches.find(z => z.intrus === id2);
      if (id2 === id1) defaut(J.ou, 'le même intrus revient à la manche 2');
      await doubleSur(J, OBJ(id2)); await J.attendre(() => document.querySelectorAll('.raison').length === 3, null, 'les raisons (manche 2)');
      await J.toucher('.raison:nth-child(' + (await bonne(m2) + 1) + ')'); await J.suite();
    } else {
      const ids = await page.evaluate(() => Array.from(document.querySelectorAll('.a-trouver span')).map(s => s.title));
      for (const un of ids) { const id = Object.keys(H.OBJETS).find(z => norm(H.OBJETS[z].un) === norm(un)); await doubleSur(J, OBJ(id)); }
      await J.attendre(() => !!document.querySelector('#aide-suite') || !document.querySelector('#fin').hidden, null, 'la fin de la recherche après des doubles touchers');
      if (await page.locator('#aide-suite').count()) await doubleSur(J, '#aide-suite');
    }
    await finMission(J, m);
    await doubleSur(J, '#fin-suite'); await attendreMission(J, ms[1]); await page.waitForTimeout(600);
    const e = await page.evaluate(() => ({ ecrans: ['accueil', 'machine', 'jeu'].filter(z => !document.querySelector('#' + z).hidden), voyage: !document.querySelector('#voyage').hidden, fin: !document.querySelector('#fin').hidden }));
    if (e.ecrans.join() !== 'jeu' || e.voyage || e.fin) defaut(J.ou, 'état incohérent après un double toucher sur « Mission suivante » : ' + JSON.stringify(e));
    const s = await page.evaluate(c => JSON.parse(localStorage.getItem(c)), CLE); if (Object.keys(s.fait[age]).join() !== m.id) defaut(J.ou, 'le double toucher a validé autre chose : ' + JSON.stringify(s.fait));
  });
  // 9. deux doigts en même temps
  await debutRapide(navigateur, url, '4', { nom: 'deux doigts', avant: poser, avantArg: JSON.stringify({ muet: true, fait: { 4: { p1: 1 }, 7: {} }, tampons: { 4: {}, 7: {} } }) }, async (J, H, page) => {
    const m = H.MISSIONS['4'][1]; await versMission(J, m); await attendreMission(J, m); await page.waitForTimeout(300);
    const cdp = await page.context().newCDPSession(page);
    const ids = await page.evaluate(() => Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id));
    const intrus = ids.find(id => m.manches.some(z => z.intrus === id));
    const a = await J.point(OBJ(intrus)), b = await J.point(OBJ(ids.find(id => id !== intrus)));
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await page.waitForTimeout(500);
    await cdp.detach();
    // quoi qu'il arrive, pas de victoire volée, et la manche reste jouable
    const e = await page.evaluate(id => { const o = document.querySelector('#hublot .objet[data-id="' + id + '"]'); return { trouve: !!o && o.classList.contains('trouve'), fin: !document.querySelector('#fin').hidden, etape: document.querySelector('.pions').getAttribute('aria-label') }; }, intrus);
    if (e.fin) defaut(J.ou, 'deux doigts ont suffi à terminer la mission');
    if (!e.trouve) { await J.toucher(OBJ(intrus)); await J.attendre(id => document.querySelector('#hublot .objet[data-id="' + id + '"]').classList.contains('trouve'), intrus, 'l\'intrus trouvé après un toucher à deux doigts'); }
    await J.attendre(() => document.querySelector('.pions').getAttribute('aria-label').indexOf('Étape 2 ') === 0, null, 'la manche 2 après un toucher à deux doigts', 12000);
  });
  await debutRapide(navigateur, url, '7', { nom: 'deux doigts sur la frise', avant: poser, avantArg: JSON.stringify({ muet: true, fait: { 4: {}, 7: { p1: 1, p2: 1, e1: 1, e2: 1, g1: 1 } }, tampons: { 4: {}, 7: { p: 1, e: 1 } } }) }, async (J, H, page) => {
    const m = H.MISSIONS['7'].find(z => z.id === 'g2'); await versMission(J, m); await attendreMission(J, m); await page.waitForTimeout(300);
    const cdp = await page.context().newCDPSession(page);
    const a = await J.point('#pioche .carte[data-id="p"]'), b = await J.point('#pioche .carte[data-id="e"]'), k0 = await J.point('.cases .case[data-j="0"]'), k2 = await J.point('.cases .case[data-j="2"]');
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
    for (let s = 1; s <= 5; s++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (k0.x - a.x) * s / 5, y: a.y + (k0.y - a.y) * s / 5, id: 1 }, { x: b.x + (k2.x - b.x) * s / 5, y: b.y + (k2.y - b.y) * s / 5, id: 2 }] }); await page.waitForTimeout(16); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await page.waitForTimeout(300);
    // un glisser interrompu (touchCancel) ne laisse pas de carte en l'air
    const reste = await page.evaluate(() => Array.from(document.querySelectorAll('#pioche .carte')).map(c => c.dataset.id));
    if (reste.length) { const c = await J.point('#pioche .carte[data-id="' + reste[0] + '"]'); await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: c.x, y: c.y, id: 1 }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: c.x + 40, y: c.y - 60, id: 1 }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchCancel', touchPoints: [] }); await page.waitForTimeout(200); }
    const etat = await page.evaluate(() => ({ vole: document.querySelectorAll('.carte.vole').length, deplacees: Array.from(document.querySelectorAll('#pioche .carte')).filter(c => c.style.transform).length, pleines: document.querySelectorAll('.case.pleine').length, pioche: document.querySelectorAll('#pioche .carte').length }));
    if (etat.vole || etat.deplacees) defaut(J.ou, 'une carte reste en l\'air après un glisser à deux doigts ou interrompu : ' + JSON.stringify(etat));
    if (etat.pleines + etat.pioche !== 3) defaut(J.ou, 'des cartes ont disparu : ' + JSON.stringify(etat));
    await cdp.detach();
    // on termine normalement
    for (let j = 0; j < 3; j++) { const id = m.cartes[j]; if (await page.locator('#pioche .carte[data-id="' + id + '"]').count()) { await J.toucher('#pioche .carte[data-id="' + id + '"]'); await J.toucher('.cases .case[data-j="' + j + '"]'); } }
    await J.suite(); await finMission(J, m);
  });
  // 10. taper au hasard ne fait pas gagner
  for (const cas of [['4', 'p1'], ['4', 'e2'], ['7', 'p1'], ['7', 'p2'], ['7', 'g2']]) {
    const age = cas[0], fait = {}; let tamp = {};
    await debutRapide(navigateur, url, age, { nom: 'toucher au hasard (' + cas.join(' ') + ')', avant: v => { try { localStorage.setItem('jeu-histoire-v1', v); } catch (e) { /* rien */ } }, avantArg: JSON.stringify({ muet: true, fait: { 4: { p1: 1, p2: 1, e1: 1 }, 7: { p1: 1, p2: 1, e1: 1, e2: 1, g1: 1 } }, tampons: { 4: { p: 1 }, 7: { p: 1, e: 1 } } }) }, async (J, H, page) => {
      void fait; void tamp;
      const m = H.MISSIONS[age].find(z => z.id === cas[1]);
      await J.toucher('.pastille[data-mission="' + m.id + '"]'); await attendreMission(J, m); await page.waitForTimeout(1000);   // les cartes ont fini d'arriver
      const boite = await page.evaluate(() => { const r = document.querySelector('#cadre').getBoundingClientRect(); return { x: r.left, y: r.top, w: r.width, h: r.height }; });
      // 1) des touchers sur le décor seulement (ni objet, ni bouton) : rien ne doit avancer
      let graine = 7; const alea = () => (graine = (graine * 16807) % 2147483647) / 2147483647; let n = 0;
      for (let k = 0; k < 400 && n < 40; k++) {
        const x = boite.x + alea() * boite.w, y = boite.y + alea() * boite.h;
        // (le navigateur attribue au bouton voisin un toucher posé à moins d'un demi-doigt de lui : ces points-là ne sont pas « du décor »)
        const vide = await page.evaluate(p => [[0, 0], [-26, 0], [26, 0], [0, -26], [0, 26], [-19, -19], [19, -19], [-19, 19], [19, 19]].every(d => { const e = document.elementFromPoint(p.x + d[0], p.y + d[1]); return !e || !e.closest('.objet, button, a'); }) && !!document.elementFromPoint(p.x, p.y), { x, y });
        if (!vide) continue; n++; await page.touchscreen.tap(x, y);
      }
      await page.waitForTimeout(200);
      const e = await page.evaluate(() => ({ fin: !document.querySelector('#fin').hidden, etape: (document.querySelector('.pions') || { getAttribute: () => 'Étape 1 ' }).getAttribute('aria-label'), pris: document.querySelectorAll('.objet.pris, .objet.trouve, .case.pleine, .carte.oui').length }));
      if (e.fin || e.pris || e.etape.indexOf('Étape 1 ') !== 0) defaut(J.ou, 'des touchers sur le décor ont fait avancer la mission : ' + JSON.stringify(e));
      if (n < 10) note(J.ou, 'peu de décor libre à toucher (' + n + ' points)');
    });
  }
  // 11. variété : d'une partie à l'autre, l'ordre des réponses change
  await debutRapide(navigateur, url, '7', { nom: 'variété des tirages', avant: v => { try { localStorage.setItem('jeu-histoire-v1', v); } catch (e) { /* rien */ } }, avantArg: (() => { const f = { 4: {}, 7: {} }; ['p1', 'p2', 'e1', 'e2', 'g1', 'g2', 'g3', 'm1', 'm2', 'm3', 'd1', 'd2', 'd3', 't1', 't2', 't3'].forEach(i => { f[4][i] = 1; f[7][i] = 1; }); return JSON.stringify({ muet: true, fait: f, tampons: { 4: {}, 7: {} } }); })() }, async (J, H, page) => {
    const essais = 8;
    const releve = async (age, id, lire) => {
      const vus = new Set();
      for (let k = 0; k < essais; k++) {
        if (await page.evaluate(() => document.querySelector('#machine').hidden)) { await J.toucher('#btn-machine'); await J.attendre(() => !document.querySelector('#machine').hidden, null, 'la machine'); }
        const m = H.MISSIONS[age].find(z => z.id === id);
        await J.toucher('.pastille[data-mission="' + id + '"]'); await attendreMission(J, m); await page.waitForTimeout(250);
        vus.add(await lire(m));
      }
      return vus;
    };
    const tester = async (age, id, quoi, lire, mini) => { const v = await releve(age, id, lire); if (v.size < (mini || 2)) defaut(J.ou, 'toujours pareil d\'une partie à l\'autre : ' + quoi + ' (' + id + ', ' + age + ' ans) : ' + Array.from(v).join(' | ')); };
    await tester('7', 'p2', 'place de la bonne réponse (vie)', async m => { const ok = m.questions.map(q => norm(q.choix.find(c => c.ok).t)); return page.evaluate(ok => Array.from(document.querySelectorAll('.reponses .reponse')).findIndex(b => ok.indexOf(b.textContent.replace(/\u00a0/g, ' ').replace(/’/g, '\'')) >= 0), ok); }, 3);
    await tester('7', 'p2', 'ordre des questions (vie)', async () => page.evaluate(() => document.querySelector('.question-vie').textContent));
    await tester('7', 'p1', 'place de la bonne raison (intrus)', async m => {
      const intrus = await page.evaluate(ms => { const ids = Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id); return ms.find(i => ids.indexOf(i) >= 0); }, m.manches.map(z => z.intrus));
      const mm = m.manches.find(z => z.intrus === intrus); await J.toucher(OBJ(intrus)); await J.attendre(() => document.querySelectorAll('.raison').length === 3, null, 'les raisons');
      const ok = norm(mm.raisons.find(r => r.ok).t); return intrus + ':' + await page.evaluate(ok => Array.from(document.querySelectorAll('.raison')).findIndex(b => b.textContent.replace(/\u00a0/g, ' ').replace(/’/g, '\'') === ok), ok);
    }, 3);
    await tester('7', 'g2', 'ordre des cartes de la frise', async () => page.evaluate(() => Array.from(document.querySelectorAll('#pioche .carte')).map(c => c.dataset.id).join()));
    await J.toucher('#btn-machine'); await J.toucher('#btn-age'); J.age = '4'; await choisirAge(J);
    await tester('4', 'e2', 'place du bon habit', async () => page.evaluate(() => Array.from(document.querySelectorAll('#choix .carte')).map(c => c.dataset.id).join()));
    await tester('4', 'p1', 'objets à chercher', async () => page.evaluate(() => Array.from(document.querySelectorAll('.a-trouver span')).map(c => c.title).sort().join()));
    await tester('4', 'p2', 'place de l\'intrus dans la scène', async m => page.evaluate(ids => { const o = Array.from(document.querySelectorAll('#hublot .objet')).find(z => ids.indexOf(z.dataset.id) >= 0); return o.dataset.id + '@' + o.getAttribute('transform'); }, m.manches.map(z => z.intrus)), 3);
    await tester('4', 'g2', 'ordre des images à ranger', async () => page.evaluate(() => Array.from(document.querySelectorAll('#pioche .carte')).map(c => c.dataset.id).join()));
  });
  // 12. prefers-reduced-motion : une partie entière à chaque âge
  for (const age of AGES) await partie(navigateur, url, [1024, 768], age, { nom: 'calme ', contexte: { reducedMotion: 'reduce' } });
  await debutRapide(navigateur, url, '4', { nom: 'prefers-reduced-motion : rien ne bouge en boucle', contexte: { reducedMotion: 'reduce' }, vite: false }, async (J, H, page) => {
    const m = H.MISSIONS['4'][0]; await versMission(J, m); await page.waitForTimeout(600);
    await attendreMission(J, m); await page.waitForTimeout(600);
    const anim = await page.evaluate(() => document.getAnimations().filter(a => a.playState === 'running' && a.effect && a.effect.getComputedTiming().iterations === Infinity).length);
    if (anim) defaut(J.ou, anim + ' animation(s) en boucle malgré prefers-reduced-motion');
  });
}

(async () => {
  let serveur = null, url = opt('url', '');
  if (!url) { serveur = await servir(); url = 'http://127.0.0.1:' + serveur.address().port + '/jeu-histoire/'; }
  if (!/\/$/.test(url)) url += '/';
  if (CAPTURES) fs.mkdirSync(DOSSIER, { recursive: true });
  const navigateur = await chromium.launch();
  const t0 = Date.now();
  try {
    for (const taille of TAILLES) for (const age of AGES) { console.log('· partie ' + taille.join('x') + ' à ' + age + ' ans' + (LENT ? ' (attentes réelles)' : '')); await partie(navigateur, url, taille, age, { vite: !LENT }); }
    if (!drapeau('sans-epreuves')) { console.log('· épreuves de robustesse'); await epreuves(navigateur, url); }
  } finally { await navigateur.close(); if (serveur) serveur.close(); }
  console.log('\nDurée : ' + Math.round((Date.now() - t0) / 1000) + ' s' + (CAPTURES ? ' — captures : ' + DOSSIER : ''));
  if (notes.size) { console.log('\nRemarques (' + notes.size + ') :'); notes.forEach((ou, q) => console.log('  - ' + q + '  [' + ou.slice(0, 4).join(' ; ') + (ou.length > 4 ? ' ; … ' + ou.length + ' fois' : '') + ']')); }
  if (defauts.size) { console.log('\nDÉFAUTS (' + defauts.size + ') :'); defauts.forEach((ou, q) => console.log('  ✗ ' + q + '\n      ' + ou.slice(0, 6).join(' ; ') + (ou.length > 6 ? ' ; … ' + ou.length + ' fois' : ''))); process.exit(1); }
  console.log('\nAucun défaut relevé.');
})().catch(e => { console.error(e); process.exit(2); });
