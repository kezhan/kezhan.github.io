#!/usr/bin/env node
// node jeu-engrenages/outils/jouer.js [--tailles 390x844,1024x768] [--ages 4,7] [--souris] [--doigt] [--captures dossier] [--sans-scenes] [--scenes-seules]
// Joue vraiment à L'atelier des engrenages dans Chromium (Playwright) : tous les défis de tous les établis, dans les trois séries (--ages 4,7,9),
// à chaque taille d'écran, au doigt (glisser-déposer et toucher-toucher en alternance) puis à la souris, l'établi libre,
// puis quelques scènes « comme un enfant » : mauvaises réponses, ancienne sauvegarde, sauvegarde abîmée, mémoire interdite,
// pas de paquet de cartes, clavier seul, animations réduites, rechargement en cours de partie.
// À chaque écran : aucune erreur JavaScript, rien hors de l'écran, pas de défilement, cibles tactiles assez grandes.
// Lance son propre serveur statique et verifier.js. Code de sortie 1 au moindre échec.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), cp = require('child_process');
const { chromium } = require('playwright');
const ARG = process.argv.slice(2);
const opt = n => { const i = ARG.indexOf('--' + n); return i < 0 ? null : (ARG[i + 1] && !ARG[i + 1].startsWith('--') ? ARG[i + 1] : true); };
const RACINE = path.resolve(__dirname, '..', '..'), JEU = '/jeu-engrenages/', CLE = 'engrenages-atelier', MIN = 44;
const TAILLES = opt('scenes-seules') ? [] : (opt('tailles') || '390x844,844x390,1024x768,1366x768').split(',').map(s => s.split('x').map(Number));
const AGES = (opt('ages') || '4,7,9').split(','), CAP = opt('captures');
const MODES = opt('souris') && !opt('doigt') ? [false] : opt('doigt') && !opt('souris') ? [true] : [true, false];
const soucis = [], vus = {}; let faits = 0;
const dort = ms => new Promise(r => setTimeout(r, ms));
const note = s => { if (soucis.indexOf(s) < 0) { soucis.push(s); console.log('  ✗ ' + s); } };
const ok = (vrai, quoi) => { faits++; if (!vrai) note(quoi); return !!vrai; };

const TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml', json: 'application/json' };
function serveur(sansPaquet) {
  return new Promise(res => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.endsWith('/')) p += 'index.html';
      const f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0 || (sansPaquet && /paquet\.js$/.test(p))) { r.writeHead(404); r.end(); return; }
      fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); return; } r.writeHead(200, { 'Content-Type': TYPES[f.split('.').pop()] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    }).listen(0, '127.0.0.1', () => res(s));
  });
}

// une page et ses gestes, au doigt ou à la souris
async function ouvre(nav, url, W, H, doigt, plus) {
  const ctx = await nav.newContext(Object.assign({ viewport: { width: W, height: H }, hasTouch: doigt, isMobile: doigt && Math.min(W, H) < 600, deviceScaleFactor: 1 }, plus || {}));
  const page = await ctx.newPage(), cdp = await ctx.newCDPSession(page), tag = W + 'x' + H + (doigt ? ' doigt' : ' souris');
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, r => r.abort());
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource|ERR_FAILED/.test(m.text())) note(tag + ' — console : ' + m.text()); });
  page.on('pageerror', e => note(tag + ' — erreur JavaScript : ' + e.message));
  const J = { page, ctx, tag, doigt };
  J.cap = async nom => { if (CAP) { fs.mkdirSync(CAP, { recursive: true }); await page.screenshot({ path: path.join(CAP, (W + 'x' + H + (doigt ? 'd' : 's') + '-' + nom).replace(/[^\w.-]+/g, '_') + '.png') }); } };
  J.centre = sel => page.evaluate(s => { const e = document.querySelector(s); if (!e) return null; const r = e.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }, sel);
  J.tape = async (x, y) => { if (doigt) await page.touchscreen.tap(x, y); else await page.mouse.click(x, y); };
  J.clic = async sel => { const c = await J.centre(sel); if (!c) throw new Error('introuvable : ' + sel); await J.tape(c[0], c[1]); };
  J.glisse = async (x1, y1, x2, y2) => {
    if (doigt) {
      const pt = (x, y) => [{ x: Math.round(x), y: Math.round(y), id: 1 }];
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(x1, y1) });
      for (let k = 1; k <= 8; k++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(x1 + (x2 - x1) * k / 8, y1 + (y2 - y1) * k / 8) }); await dort(16); }
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    } else { await page.mouse.move(x1, y1); await page.mouse.down(); await page.mouse.move((x1 + x2) / 2, (y1 + y2) / 2, { steps: 4 }); await page.mouse.move(x2, y2, { steps: 4 }); await page.mouse.up(); }
  };
  // rien hors de l'écran, pas de défilement, cibles assez grandes, textes entiers
  J.controle = async ou => {
    const l = await page.evaluate(MIN => {
      const l = [], w = innerWidth, h = innerHeight, de = document.documentElement, vu = el => { const c = getComputedStyle(el); return c.display !== 'none' && c.visibility !== 'hidden' && !el.closest('[hidden]'); };
      if (de.scrollWidth > w + 1) l.push('défilement horizontal (' + de.scrollWidth + ' px)');
      ['#accueil', '#ateliers', '.voile:not([hidden])'].forEach(s => { const e = document.querySelector(s); if (e && vu(e) && (e.scrollHeight > e.clientHeight + 1 || e.scrollWidth > e.clientWidth + 1)) l.push(s + ' déborde : il faut faire défiler'); });
      document.querySelectorAll('button, a, #fiche, #tiroir, #commandes, #objectif, #bandeau, .carte, h1, h2, #zone, .but').forEach(el => {
        if (!vu(el)) return;
        const r = el.getBoundingClientRect(), nom = el.id || el.className || el.textContent.trim().slice(0, 14); if (!r.width || !r.height) return;
        if (r.left < -1 || r.top < -1 || r.right > w + 1 || r.bottom > h + 1) l.push(nom + ' sort de l’écran (' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ')');
        if ((el.tagName === 'BUTTON' || el.tagName === 'A') && !el.classList.contains('pas') && (r.width < MIN - 0.5 || r.height < MIN - 0.5)) l.push(nom + ' : cible trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ')');
        if (el.classList.contains('pas') && (r.width < 24 || r.height < MIN - 0.5)) l.push('pastille du fil trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ')');
      });
      const bas = document.querySelector('#bas'), jeu = document.querySelector('#jeu');
      if (bas && vu(bas)) {
        const rb = bas.getBoundingClientRect();
        bas.querySelectorAll('#tiroir .piece, #commandes button, #objectif .but').forEach(el => { if (!vu(el)) return; const r = el.getBoundingClientRect(); if (r.left < rb.left - 1 || r.right > rb.right + 1 || r.top < rb.top - 12 || r.bottom > rb.bottom + 2) l.push((el.className || 'pièce') + ' déborde du tiroir'); });
        const bd = document.querySelector('#bandeau');
        if (bd && vu(bd)) { const r = bd.getBoundingClientRect(), rj = jeu.getBoundingClientRect(); if (r.top < rj.top || r.bottom > rj.bottom + 1) l.push('le bandeau sort du cadre'); if (bd.scrollHeight > bd.clientHeight + 2) l.push('le bandeau est coupé'); }
      }
      ['#titre', '#consigne', '#bandeau p'].forEach(s => { const e = document.querySelector(s); if (e && vu(e) && e.scrollHeight > e.clientHeight + 8) l.push(s + ' : texte coupé'); });
      const z = document.querySelector('#zone'); if (z && vu(z)) { const r = z.getBoundingClientRect(); if (r.height < 150 || r.width < 200) l.push('établi trop petit (' + Math.round(r.width) + '×' + Math.round(r.height) + ')'); }
      return l;
    }, MIN);
    faits++;
    l.forEach(x => {                                      // un même défaut n'est noté qu'une fois par taille d'écran, avec le premier endroit où il apparaît
      const cle = tag + '|' + x.replace(/\(.*\)/, '');
      if (vus[cle]) { vus[cle]++; return; }
      vus[cle] = 1; note(tag + ' — ' + ou + ' : ' + x);
    });
  };
  J.defi = (age, i, n) => page.evaluate(([a, i, n]) => {
    const pl = document.querySelector('#plateau'), def = Defis.ATELIERS[a][i].defis[n];
    const d = Defis.presente(def, { miroir: pl.getAttribute('data-miroir') === '1', sens: +pl.getAttribute('data-sens') || 1 });
    return { d: JSON.parse(JSON.stringify(d)), rep: d.type === 'quiz' ? String(Defis.reponse(d)) : null, bons: d.type === 'pente' ? [1, 2, 3, 4, 5].filter(c => Defis.roule(d, c) === 'gagne') : null };
  }, [age, i, n]);
  // résout le défi affiché, comme un enfant qui sait
  J.resout = async (age, i, n, nom) => {
    const { d: D, rep, bons } = await J.defi(age, i, n), alterne = (i + n) % 2;
    const pose = async (de, vers, k) => {
      if ((k + alterne) % 2 === 0) await J.glisse(de[0], de[1], vers[0], vers[1] + (doigt ? 30 : 0)); else { await J.tape(de[0], de[1]); await dort(120); await J.tape(vers[0], vers[1]); }
      await dort(260);
    };
    if (D.type === 'roues') {
      let nd = 0; const dep = D.axes.map(a => a.depart ? nd++ : -1);
      for (let k = 0; k < D.axes.length; k++) if (D.axes[k].depart && !D.solution[k]) { await J.clic('.roue[data-piece="' + dep[k] + '"] .prise'); await dort(220); }
      for (let k = 0; k < D.axes.length; k++) {
        if (!D.solution[k] || D.axes[k].depart) continue;
        const de = await J.centre('#tiroir .piece[data-z="' + D.solution[k] + '"]:not(.partie)'), vers = await J.centre('.axe[data-cible="' + k + '"] .trou');
        if (!de || !vers) throw new Error('pièce de ' + D.solution[k] + ' dents ou axe ' + k + ' introuvable');
        await pose(de, vers, k);
      }
    } else if (D.type === 'quiz') {
      if (D.question === 'rapide' || D.question === 'lente') await J.clic('.roue[data-touche="' + rep + '"] .prise'); else await J.clic('#commandes [data-cmd="' + rep + '"]');
    } else if (D.type === 'lourd') await J.clic('[data-touche="' + D.reponse + '"] .touche');
    else if (D.type === 'bascule') {
      for (let k = 0; k < (D.pieces || []).length; k++) { if (!D.solution[k]) continue; await pose(await J.centre('#tiroir .piece[data-n="' + k + '"]'), await J.centre('[data-cible="' + D.solution[k] + '"] .creux'), k); }
      if (D.mode === 'inconnu') {                         // une erreur d'abord : le levier penche, puis revient
        const faux = D.choix.find(c => c !== D.reponse); await J.clic('#commandes [data-cmd="' + faux + '"]');
        await page.waitForSelector('#commandes .faux', { timeout: 9000 }); await J.clic('#commandes [data-cmd="' + D.reponse + '"]');
      }
    } else if (D.type === 'pente') {
      let cran = D.depart; const but = bons[0];
      while (cran !== but) { await J.clic('[data-cmd="' + (but > cran ? 'plus' : 'moins') + '"]'); cran += but > cran ? 1 : -1; await dort(120); }
      await J.cap(nom + '-b'); await J.clic('[data-cmd="lache"]');
    } else if (D.type === 'poulie' || D.type === 'plan') {
      if (D.mode === 'tirer' || D.mode === 'pousser') {
        if (alterne) {                                    // en glissant la poignée ou le chariot
          const c = await J.centre(D.type === 'poulie' ? '#poignee .touche' : '#charge .touche'), z = await page.evaluate(() => { const r = document.querySelector('#plateau').getBoundingClientRect(); return [r.right, r.bottom]; });
          if (D.type === 'poulie') await J.glisse(c[0], c[1], c[0], Math.min(z[1] + 200, c[1] + 400)); else await J.glisse(c[0], c[1], z[0] - 4, c[1] - 30);
          await dort(300);
        }
        for (let k = 0; k < 30; k++) { if (await page.evaluate(() => !document.querySelector('#bandeau').hidden)) break; if (await page.evaluate(() => { const b = document.querySelector('#commandes [data-cmd]'), r = b && b.getBoundingClientRect(), c = r && document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); return !!(c && c.closest('#commandes [data-cmd]')); })) await J.clic('#commandes [data-cmd]'); await dort(140); }
        await page.waitForSelector('#bandeau:not([hidden]) .rep', { timeout: 6000 }); await dort(650);
        await J.cap(nom + '-question'); await J.controle(nom + ' question'); await J.clic('#bandeau .rep[data-v="' + D.question.reponse + '"]');
      } else await J.clic('#commandes [data-cmd="' + D.reponse + '"]');
    }
    await page.waitForSelector('#suite', { timeout: 15000 }).catch(() => { throw new Error('« ' + D.titre + ' » : la solution jouée ne réussit pas le défi (' + D.type + ')'); }); await dort(650);
    return D;
  };
  return J;
}

async function parcours(nav, base, W, H, doigt) {
  const J = await ouvre(nav, base, W, H, doigt), page = J.page;
  await page.goto(base + JEU); await dort(400);
  await J.cap('accueil'); await J.controle('accueil');
  for (const age of AGES) {
    await J.clic('.age[data-age="' + (age === '9' ? '7' : age) + '"]'); await dort(300);
    if (age === '9') { if (!AGES.includes('7')) { await page.evaluate(c => { const f = {}; Defis.ATELIERS['7'].forEach(at => { f[at.cle] = at.defis.length; }); localStorage.setItem(c, JSON.stringify({ fait: { '4': {}, '7': f, '9': {} } })); }, CLE); await page.reload(); await dort(400); await J.clic('.age[data-age="7"]'); await dort(300); } await J.clic('#plusDifficile'); await dort(300); }
    await J.cap(age + '-etablis'); await J.controle(age + ' ans, les établis');
    const ateliers = await page.evaluate(a => Defis.ATELIERS[a].map(x => x.defis.length), age);
    for (let i = 0; i < ateliers.length; i++) {
      if (i === 0) await J.clic('.atelier[data-i="0"]');
      for (let n = 0; n < ateliers[i]; n++) {
        await dort(350); const nom = age + '-' + (i + 1) + '-' + (n + 1);
        await J.cap(nom + '-a'); await J.controle(nom + ' au départ');
        try { const D = await J.resout(age, i, n, nom); faits++; await J.cap(nom + '-c'); await J.controle(nom + ' « ' + D.titre + ' » réussi'); }
        catch (e) { note(J.tag + ' — ' + nom + ' : ' + e.message.split('\n')[0]); await J.cap(nom + '-ECHEC'); throw e; }
        await J.clic('#suite');
      }
      await dort(500); await J.cap(age + '-' + (i + 1) + '-gagne'); await J.controle(age + ' ans, établi ' + (i + 1) + ' terminé');
      await J.clic('#gagne-suite');
    }
    await dort(600); await J.cap(age + '-final'); await J.controle(age + ' ans, écran final');
    ok(await page.evaluate(() => !document.querySelector('#paquet').hidden), J.tag + ' — ' + age + ' ans : le paquet de cartes n’est pas offert');
    const m = await page.evaluate(c => JSON.parse(localStorage.getItem(c)), CLE);
    ok(m && m.final && m.final[age] === true && Object.keys(m.fait[age]).length === ateliers.length, J.tag + ' — ' + age + ' ans : sauvegarde incomplète');
    // l'établi libre : poser deux roues, en enlever une, inverser le moteur
    await J.clic('#vers-libre'); await dort(500); await J.controle(age + ' ans, établi libre');
    const z = await page.evaluate(() => { const r = document.querySelector('#plateau').getBoundingClientRect(); return [r.left, r.top, r.width, r.height]; });
    let de = await J.centre('#tiroir .piece[data-n="2"]'); await J.glisse(de[0], de[1], z[0] + z[2] * 0.75, z[1] + z[3] * 0.3); await dort(200);
    de = await J.centre('#tiroir .piece[data-n="5"]'); await J.tape(de[0], de[1]); await dort(120); await J.tape(z[0] + z[2] * 0.25, z[1] + z[3] * 0.8); await dort(250);
    ok(await page.evaluate(() => document.querySelectorAll('#plateau .roue').length) === 5, J.tag + ' — établi libre : les roues posées n’y sont pas');
    await J.clic('.roue.moteur .prise'); await dort(200); await J.cap(age + '-libre'); await J.controle(age + ' ans, établi libre garni');
    await J.clic('#maison'); await dort(250);
    ok(await page.evaluate(() => document.querySelectorAll('.atelier.fini').length) === ateliers.length, J.tag + ' — ' + age + ' ans : tous les établis devraient porter leur roue d’or');
    await J.cap(age + '-etablis-finis'); await J.controle(age + ' ans, établis terminés');
    await J.clic('#maison'); await dort(250);
  }
  await J.ctx.close();
  console.log('✓ ' + J.tag + ' : tout le jeu joué');
}

/* ───────── comme un enfant : erreurs, pannes, clavier ───────── */
async function scenes(nav, base, baseSansPaquet) {
  const W = 1024, H = 768;
  const SEULE = opt('scene');
  const scene = async (nom, f) => { if (SEULE && nom.indexOf(SEULE) < 0) return; try { await f(); console.log('✓ scène ' + nom); } catch (e) { note('scène ' + nom + ' : ' + e.message.split('\n')[0]); } };
  const va = async (J, age, i) => { await J.page.goto(base + JEU); await dort(300); await J.clic('.age[data-age="' + age + '"]'); await dort(250); await J.clic('.atelier[data-i="' + i + '"]'); await dort(400); };
  const consigne = J => J.page.evaluate(() => document.querySelector('#consigne').textContent), ton = J => J.page.evaluate(() => document.querySelector('#consigne').className);

  await scene('erreurs expliquées (4 ans)', async () => {
    const J = await ouvre(nav, base, W, H, true), page = J.page; await va(J, '4', 0);
    await J.resout('4', 0, 0, 'x'); await J.clic('#suite'); await dort(400);
    // défi 2 : la roue trop grande est refusée, avec une explication dite
    let de = await J.centre('#tiroir .piece[data-z="30"]'), vers = await J.centre('.axe[data-cible="0"] .trou');
    await J.glisse(de[0], de[1], vers[0], vers[1] + 30); await dort(300);
    ok(/trop grande/.test(await consigne(J)) && await ton(J) === 'dit', 'roue trop grande : pas d’explication');
    ok(await page.evaluate(() => !document.querySelector('.roue.mienne')), 'la roue trop grande a été posée');
    await J.resout('4', 0, 1, 'x'); await J.clic('#suite'); await dort(400);
    // défi 3 : la roue trop petite se pose mais ne touche pas
    de = await J.centre('#tiroir .piece[data-z="10"]'); vers = await J.centre('.axe[data-cible="0"] .trou');
    await J.tape(de[0], de[1]); await dort(100); await J.tape(vers[0], vers[1]); await dort(300);
    ok(/ne touche pas/.test(await consigne(J)), 'roue trop petite : pas d’explication');
    await J.clic('.roue.mienne .prise'); await dort(200);
    ok(await page.evaluate(() => !document.querySelector('.roue.mienne')), 'toucher une roue posée devrait l’enlever');
    await J.clic('#coup-de-pouce'); await dort(200);
    ok(await page.evaluate(() => !!document.querySelector('#aides .anneau') && !document.querySelector('.piece.clin')) && /touche ses voisines/.test(await consigne(J)), 'le premier coup de pouce doit expliquer sans donner la roue');
    await J.clic('#coup-de-pouce'); await dort(200);
    ok(await page.evaluate(() => !!document.querySelector('#aides .anneau') && !!document.querySelector('.piece.clin')), 'le deuxième coup de pouce ne montre rien');
    await J.resout('4', 0, 2, 'x'); await J.clic('#suite'); await dort(400);
    // défi 4 : mauvais sens → démonstration puis nouvelle chance, étoiles en moins
    const d = await J.defi('4', 0, 3); await J.clic('#commandes [data-cmd="' + (-d.rep) + '"]'); await dort(4200);
    ok(/Essaie encore/.test(await consigne(J)), 'mauvais sens : pas d’explication');
    await J.resout('4', 0, 3, 'x');
    ok(await page.evaluate(() => document.querySelectorAll('#bandeau .etoiles i.vide').length) === 1, 'une erreur devrait coûter une étoile');
    ok(/\u202f!/.test(await page.evaluate(() => document.querySelector('#bandeau p').textContent)), 'espace insécable absente devant « ! »');
    await J.ctx.close();
  });
  await scene('voix à 4 ans : choix de l’établi, consigne, conseil, bravo, réécoute, silence', async () => {
    const J = await ouvre(nav, base, W, H, true), page = J.page;
    await page.addInitScript(() => {
      window.__dit = []; window.__tu = 0;
      Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: () => [{ lang: 'fr-FR', localService: true }], cancel() { window.__tu++; }, speak(u) { window.__dit.push(u.text); }, addEventListener() {} } });
      window.SpeechSynthesisUtterance = function (t) { this.text = t; };
    });
    const dit = () => page.evaluate(() => window.__dit[window.__dit.length - 1] || '');
    await page.goto(base + JEU); await dort(300); await J.clic('.age[data-age="4"]'); await dort(250);
    ok(/^Choisis un établi.*bascule/.test(await dit()), 'le choix de l’établi n’est pas dit');
    let n = await page.evaluate(() => window.__dit.length); await J.clic('#ateliers .ecoute'); await dort(60);
    ok(await page.evaluate(() => window.__dit.length) === n + 1, 'le choix de l’établi ne se réécoute pas');
    await J.clic('.atelier[data-i="0"]'); await dort(400); ok(/manège/.test(await dit()), 'la consigne n’est pas dite');
    await J.resout('4', 0, 0, 'x'); ok(/Bravo.*bouton vert/.test(await dit()), 'le bravo ne dit pas quel bouton toucher');
    await J.clic('#suite'); await dort(400); await J.clic('#coup-de-pouce'); await dort(100);
    ok(/touche ses voisines/.test(await dit()), 'le conseil n’est pas dit');
    n = await page.evaluate(() => window.__tu); await J.clic('#maison'); await dort(100); ok(await page.evaluate(() => window.__tu) > n, 'la voix ne se tait pas en quittant l’établi');
    await J.clic('#son'); n = await page.evaluate(() => window.__dit.length); await J.clic('.atelier[data-i="1"]'); await dort(300);
    ok(await page.evaluate(() => window.__dit.length) === n, 'la voix parle alors que le son est coupé');
    // la bonne roue posée avant ses voisines n’est pas critiquée
    await J.clic('#maison'); await dort(100);
    await J.ctx.close();
  });
  await scene('la bonne roue posée en premier n’est pas critiquée (4 ans)', async () => {
    const J = await ouvre(nav, base, W, H, true), page = J.page;
    await page.goto(base + JEU); await page.evaluate(c => localStorage.setItem(c, JSON.stringify({ fait: { '4': { machines: 2 }, '7': {} } })), CLE); await va(J, '4', 3);
    const de = await J.centre('#tiroir .piece[data-z="20"]'), vers = await J.centre('.axe[data-cible="1"] .trou');
    await J.tape(de[0], de[1]); await dort(100); await J.tape(vers[0], vers[1]); await dort(300);
    ok(await page.evaluate(() => !!document.querySelector('.roue.mienne')), 'la roue du milieu n’a pas été posée');
    ok(!/ne touche pas/.test(await consigne(J)), 'une bonne roue est critiquée'); await J.ctx.close();
  });
  await scene('la roue la plus rapide (4 ans)', async () => {
    const J = await ouvre(nav, base, W, H, true), page = J.page;
    await page.goto(base + JEU); await page.evaluate(c => localStorage.setItem(c, JSON.stringify({ fait: { '4': { roues: 6 }, '7': {} } })), CLE); await va(J, '4', 0);
    ok(await page.evaluate(() => document.querySelector('#titre').textContent) === 'La plus rapide', 'on devrait reprendre au défi 7');
    const d = await J.defi('4', 0, 6), faux = d.d.roues.findIndex(r => r.z === 30);
    await J.clic('.roue[data-touche="' + faux + '"] .prise'); await dort(250);
    ok(/moins vite/.test(await consigne(J)), 'mauvaise roue : pas d’explication');
    await J.resout('4', 0, 6, 'x'); await J.ctx.close();
  });
  await scene('bascule, bille et plan incliné : les erreurs', async () => {
    const J = await ouvre(nav, base, W, H, false), page = J.page;
    await page.goto(base + JEU); await page.evaluate(c => localStorage.setItem(c, JSON.stringify({ fait: { '4': { bascule: 3, pente: 2 }, '7': { plan: 1, poulies: 1 } } })), CLE);
    await va(J, '4', 1);
    let de = await J.centre('#tiroir .piece[data-n="0"]'), vers = await J.centre('[data-cible="3"] .creux'); await J.glisse(de[0], de[1], vers[0], vers[1]); await dort(2600);
    ok(/Trop lourd/.test(await consigne(J)), 'bascule : pas de conseil après une mauvaise place');
    de = await J.centre('.mienne[data-piece="0"] .touche'); vers = await J.centre('[data-cible="2"] .creux'); await J.glisse(de[0], de[1], vers[0], vers[1]);      // le robot déjà assis se déplace en le glissant
    await page.waitForSelector('#suite', { timeout: 8000 });
    await va(J, '4', 2); await J.clic('[data-cmd="lache"]');
    await page.waitForFunction(() => /Trop loin/.test(document.querySelector('#consigne').textContent), null, { timeout: 8000 }).catch(() => note('bille : pas de conseil après un mauvais lancer'));
    await page.waitForFunction(() => !document.querySelector('[data-cmd="lache"]').disabled, null, { timeout: 5000 });      // la bille revient en haut de la planche
    await J.resout('4', 2, 2, 'x');
    await va(J, '7', 4); await J.clic('#commandes [data-cmd="6"]'); await dort(2000);
    ok(/égalité/.test(await consigne(J)), 'plan incliné : l’égalité n’est pas expliquée');
    await dort(1700); await J.clic('#commandes [data-cmd="4"]'); await dort(1800);
    ok(/trop pour le robot/.test(await consigne(J)), 'plan incliné : robot trop faible pas expliqué'); await dort(1700);
    ok(await page.evaluate(() => document.querySelectorAll('#commandes .faux').length) === 2, 'les mauvais robots devraient être barrés');
    await J.resout('7', 4, 1, 'x');
    await va(J, '7', 3); await J.clic('#commandes [data-cmd="6"]'); await dort(2000);
    ok(/égalité/.test(await consigne(J)), 'poulie : l’égalité n’est pas expliquée'); await dort(1700);
    await J.resout('7', 3, 1, 'x'); await J.ctx.close();
  });
  await scene('ancienne sauvegarde reprise', async () => {
    const J = await ouvre(nav, base, W, H, false), page = J.page;
    await page.goto(base + JEU); await page.evaluate(c => localStorage.setItem(c, JSON.stringify({ muet: true, fait: { '4': [1, 1, 1, 0, 0, 0, 1, 1, 0, 0], '7': [1, 1, 1, 1, 1, 1, 1, 1, 1, 1] } })), CLE);
    await page.reload(); await dort(300);
    ok(await page.evaluate(() => document.querySelector('#son').getAttribute('aria-pressed')) === 'true', 'le son coupé n’est pas repris');
    await J.clic('.age[data-age="4"]'); await dort(250);
    ok((await page.evaluate(() => [].map.call(document.querySelectorAll('.atelier'), a => a.querySelectorAll('.points .on').length))).join() === '3,2,0,0', 'progression des 4 ans mal reprise');
    await J.clic('#maison'); await dort(200); await J.clic('.age[data-age="7"]'); await dort(250);
    ok((await page.evaluate(() => [].map.call(document.querySelectorAll('.atelier'), a => a.querySelectorAll('.points .on').length))).join() === '3,2,1,1,1,2', 'progression des 7 ans mal reprise');
    await J.ctx.close();
  });
  await scene('sauvegarde abîmée, mémoire interdite', async () => {
    for (const mal of ['{', '"zut"', '{"fait":7,"final":3}', '{"fait":{"4":{"roues":"beaucoup","bascule":-4},"7":null}}', '[]']) {
      const J = await ouvre(nav, base, W, H, false); await J.page.goto(base + JEU); await J.page.evaluate(([c, v]) => localStorage.setItem(c, v), [CLE, mal]);
      await va(J, '4', 0); await J.resout('4', 0, 0, 'x'); await J.ctx.close();
    }
    const J = await ouvre(nav, base, W, H, false);
    await J.page.addInitScript(() => { Object.defineProperty(window, 'localStorage', { get() { throw new Error('interdit'); } }); });
    await va(J, '7', 0); await J.resout('7', 0, 0, 'x'); await J.ctx.close();
  });
  await scene('sans paquet de cartes ni voix', async () => {
    const J = await ouvre(nav, baseSansPaquet, W, H, false), page = J.page;
    await page.addInitScript(() => { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (x) { /* tant pis */ } });
    await page.goto(baseSansPaquet + JEU);
    await page.evaluate(c => { const f = { '4': {}, '7': {} }; ['4', '7'].forEach(a => Defis.ATELIERS[a].forEach(at => { f[a][at.cle] = at.defis.length; })); f['4'].machines = 3; localStorage.setItem(c, JSON.stringify({ fait: f })); }, CLE);
    await page.reload(); await dort(300); await J.clic('.age[data-age="4"]'); await dort(250); await J.clic('.atelier[data-i="3"]'); await dort(400);
    await J.resout('4', 3, 3, 'x'); await J.clic('#suite'); await dort(400); await J.clic('#gagne-suite'); await dort(500);
    ok(await page.evaluate(() => document.body.getAttribute('data-ecran') === 'final' && document.querySelector('#paquet').hidden), 'sans paquet.js, le lien du paquet devrait rester caché');
    await J.clic('#redire').catch(() => {}); await J.ctx.close();
  });
  await scene('clavier seul', async () => {
    const J = await ouvre(nav, base, W, H, false), page = J.page; await page.goto(base + JEU); await dort(300);
    await page.focus('.age[data-age="4"]'); await page.keyboard.press('Enter'); await dort(250);
    await page.focus('.atelier[data-i="0"]'); await page.keyboard.press('Enter'); await dort(400);
    await page.focus('#tiroir .piece'); await page.keyboard.press('Enter'); await page.focus('.axe'); await page.keyboard.press('Enter');
    await page.waitForSelector('#suite', { timeout: 8000 }); await dort(650);
    ok(await page.evaluate(() => document.activeElement && document.activeElement.id === 'suite'), 'après une réussite au clavier, le bouton « Défi suivant » devrait avoir le focus');
    await page.keyboard.press('Enter'); await dort(400);
    ok(await page.evaluate(() => document.querySelector('#num').textContent) === '2', 'Entrée sur « Défi suivant » ne passe pas au défi 2');
    await J.ctx.close();
  });
  await scene('animations réduites', async () => {
    const J = await ouvre(nav, base, W, H, true, { reducedMotion: 'reduce' }); await va(J, '4', 2);
    await J.resout('4', 2, 0, 'x'); await J.clic('#suite'); await dort(300); await va(J, '7', 3); await J.resout('7', 3, 0, 'x'); await J.ctx.close();
  });
  await scene('recommencer garde la présentation, rechargement garde la progression', async () => {
    const J = await ouvre(nav, base, W, H, false), page = J.page; await va(J, '7', 1);
    for (let n = 0; n < 5; n++) { await J.resout('7', 1, n, 'x'); await J.clic('#suite'); await dort(400); }
    const avant = await page.evaluate(() => [].map.call(document.querySelectorAll('#tiroir .piece'), p => p.getAttribute('data-z')).join() + document.querySelector('#plateau').getAttribute('data-miroir') + document.querySelector('#plateau').getAttribute('data-sens'));
    for (let k = 0; k < 3; k++) { await J.clic('#refaire'); await dort(250); ok(avant === await page.evaluate(() => [].map.call(document.querySelectorAll('#tiroir .piece'), p => p.getAttribute('data-z')).join() + document.querySelector('#plateau').getAttribute('data-miroir') + document.querySelector('#plateau').getAttribute('data-sens')), '« Recommencer » a changé la présentation du défi'); }
    await page.reload(); await dort(300); await J.clic('.age[data-age="7"]'); await dort(250);
    ok(await page.evaluate(() => document.querySelectorAll('.atelier[data-i="1"] .points .on').length) === 5, 'la progression n’a pas survécu au rechargement');
    await J.clic('.atelier[data-i="1"]'); await dort(300);
    ok(await page.evaluate(() => document.querySelector('#num').textContent) === '6/7', 'on devrait reprendre au premier défi non réussi');
    await J.ctx.close();
  });
}

(async () => {
  const v = cp.spawnSync(process.execPath, [path.join(__dirname, '..', 'verifier.js')], { encoding: 'utf8' });
  ok(v.status === 0, 'verifier.js échoue'); console.log(v.stdout.trim().split('\n').pop());
  const s1 = await serveur(false), s2 = await serveur(true), base = 'http://127.0.0.1:' + s1.address().port, base2 = 'http://127.0.0.1:' + s2.address().port;
  const nav = await chromium.launch();
  try {
    for (const [W, H] of TAILLES) for (const doigt of MODES) { try { await parcours(nav, base, W, H, doigt); } catch (e) { note(W + 'x' + H + (doigt ? ' doigt' : ' souris') + ' — parcours interrompu : ' + e.message.split('\n')[0]); } }
    if (!opt('sans-scenes')) await scenes(nav, base, base2);
  } finally { await nav.close(); s1.close(); s2.close(); }
  console.log('\n' + faits + ' vérifications — ' + (soucis.length ? soucis.length + ' ÉCHEC(S)\n ✗ ' + soucis.join('\n ✗ ') : 'tout est bon.'));
  process.exit(soucis.length ? 1 : 0);
})();
