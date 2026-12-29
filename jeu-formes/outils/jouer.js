/* Rejoue « L'atelier des formes » en entier, aux deux âges et à plusieurs tailles d'écran, au doigt
 * (vrais événements tactiles : on glisse chaque pièce, on la touche pour la tourner).
 *   python3 -m http.server 8123 &      (depuis la racine du site)
 *   node jeu-formes/outils/jouer.js [--captures dossier] [--tailles 1180x820,390x844] [--ages 4,7] [--erreurs]
 * --erreurs : le joueur se trompe exprès une fois par défi et vérifie qu'une explication apparaît.
 * Code de sortie 1 au moindre souci. */
const { chromium } = require('playwright');
const fs = require('fs');
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : (process.argv[i + 1] && !/^--/.test(process.argv[i + 1]) ? process.argv[i + 1] : true); };
const URL0 = arg('url', 'http://localhost:8123/jeu-formes/');
const TAILLES = String(arg('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const AGES = String(arg('ages', '4,7,9')).split(',');
const CAPT = arg('captures', '');
const ERREURS = !!arg('erreurs', false);
const SEUL = arg('seul', '');          // --seul 7:21 : ne joue que le défi 21 des 7 ans
const soucis = [];
const note = (ou, quoi) => { const s = ou + ' : ' + quoi; if (soucis.indexOf(s) < 0) { soucis.push(s); console.log('  ! ' + s); } };

const AUDIT = () => {
  const W = innerWidth, H = innerHeight, r = [];
  const vu = el => { for (let e = el; e && e.nodeType === 1; e = e.parentElement) { const s = getComputedStyle(e); if (e.hidden || s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; } const b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  const nom = el => el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.getAttribute('data-n') ? '[' + el.getAttribute('data-n') + ']' : '');
  const defile = el => { let sc = el.parentElement; while (sc && !(sc.scrollHeight > sc.clientHeight + 1 && /auto|scroll/.test(getComputedStyle(sc).overflowY))) sc = sc.parentElement; return sc; };
  if (document.documentElement.scrollWidth > W + 1) r.push('page plus large que l’écran');
  const bs = [].filter.call(document.querySelectorAll('button, a'), el => vu(el) && !el.disabled);
  bs.forEach(el => {
    const b = el.getBoundingClientRect();
    if ((b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1) && !defile(el)) r.push('hors écran ' + nom(el) + ' ' + [b.left, b.top, b.right, b.bottom].map(Math.round));
    if (b.width < 43.5 || b.height < 43.5) r.push('cible ' + Math.round(b.width) + '×' + Math.round(b.height) + ' ' + nom(el));
  });
  for (let i = 0; i < bs.length; i++) for (let j = i + 1; j < bs.length; j++) {
    const a = bs[i].getBoundingClientRect(), b = bs[j].getBoundingClientRect();
    if (defile(bs[i]) !== defile(bs[j])) continue;
    if (bs[i].closest('#bravo') !== bs[j].closest('#bravo') && !bs[i].closest('#actions') && !bs[j].closest('#actions')) continue;     // le carton de réussite recouvre le plateau, c'est voulu ; pas les boutons du bas
    const ox = Math.min(a.right, b.right) - Math.max(a.left, b.left), oy = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
    if (ox > 6 && oy > 6) r.push('chevauchement ' + nom(bs[i]) + ' / ' + nom(bs[j]));
  }
  document.querySelectorAll('p, b, h1, h2, h3, span, #consigne').forEach(el => {
    if (!vu(el) || !el.textContent.trim() || el.closest('svg')) return;
    const s = getComputedStyle(el), b = el.getBoundingClientRect();
    if (s.overflow !== 'visible' && (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + 5)) r.push('texte coupé ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    if ((b.right > W + 2 || b.left < -2 || b.bottom > H + 2 || b.top < -2) && !defile(el)) r.push('texte hors écran ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    if (/\b(undefined|null|NaN)\b/.test(el.textContent)) r.push('texte cassé « ' + el.textContent.trim().slice(0, 40) + ' »');
    if (/[^\u00a0\u202f?!][?!;:»]|« /.test(el.textContent)) r.push('typographie « ' + el.textContent.trim().slice(0, 50) + ' »');
  });
  // en jeu : les plateaux ne passent pas sous la barre ni sous les boutons, la bulle ne couvre pas la planche
  if (document.body.getAttribute('data-ecran') === 'jeu') {
    const bas = id => { const e = document.getElementById(id); return e && vu(e) ? e.getBoundingClientRect() : null; };
    const c = bas('consigne'), p = bas('planche') || bas('quiz'), a = bas('indice');
    if (c && p && c.bottom > p.top + 2) r.push('la consigne recouvre le plateau de ' + Math.round(c.bottom - p.top) + ' px');
    const q = bas('quiz');
    if (q && a && a.top < q.bottom - 2 && a.left < q.right) r.push('les boutons recouvrent le quiz');
    const f = document.getElementById('figure');
    if (q && f && f.getBoundingClientRect().height < 150) r.push('figure du quiz trop petite : ' + Math.round(f.getBoundingClientRect().height) + ' px');
    // les cibles à toucher dans les figures
    if (q) document.querySelectorAll('#figure .cible').forEach(ci => { const b = ci.getBoundingClientRect(); if (b.width < 43.5) r.push('cible de figure ' + Math.round(b.width) + ' px'); });
    // les pièces : toutes à l'écran, aucune ne chevauche sa voisine sur l'étagère
    const A = window.Atelier, E = A && A.etat, G = window.Geo;
    if (E && E.defi && !E.defi.quiz) {
      const monde = pc => pc.parts.map(m => G.poser(m, pc.tours, pc.envers, pc.x, pc.y));
      const res = E.pieces.filter(pc => pc.reserve && !pc.fige);
      for (let i = 0; i < res.length; i++) for (let j = i + 1; j < res.length; j++) if (G.aireCommune(monde(res[i]), monde(res[j])) > 0.02) r.push('deux pièces se chevauchent sur l’étagère : ' + res[i].nom + ' / ' + res[j].nom);
      const et = A.zones().etagere;
      res.forEach(pc => monde(pc).forEach(m => m.forEach(v => { const x = E.O.x + v[0] * E.u, y = E.O.y + v[1] * E.u; if (x < et.x - 1 || x > et.x + et.l + 1 || y < et.y - 1 || y > et.y + et.h + 1) r.push('pièce hors de l’étagère : ' + pc.nom); })));
      if (E.u < 22) r.push('pièces minuscules : 1 carreau = ' + Math.round(E.u) + ' px');
    }
  }
  return r.filter((s, i, t) => t.indexOf(s) === i);
};

async function jouerTaille(nav, [w, h]) {
  const ctx = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, isMobile: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  const page = await ctx.newPage(); page.setDefaultTimeout(12000);
  const cdp = await ctx.newCDPSession(page);
  const ou = w + 'x' + h;
  page.on('console', m => { if (m.type() === 'error' || m.type() === 'warning') note(ou, 'console ' + m.type() + ' : ' + m.text()); });
  page.on('pageerror', e => note(ou, 'erreur JS : ' + e.message + ' ' + String(e.stack).split('\n').slice(1, 3).join(' | ')));
  page.on('requestfailed', r => { if (!/googletagmanager|fonts\.g/.test(r.url())) note(ou, 'ressource manquante : ' + r.url()); });
  let nCapt = 0;
  const audit = async nomEcran => {
    await page.waitForTimeout(350);
    (await page.evaluate(AUDIT)).forEach(s => note(ou + ' ' + nomEcran, s));
    if (CAPT) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: CAPT + '/' + ou + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png' }); }
  };
  const tapXY = (x, y) => page.touchscreen.tap(x, y);
  const tap = async sel => { const el = page.locator(sel).first(); await el.evaluate(n => { const b = n.getBoundingClientRect(); if (b.top < 0 || b.bottom > innerHeight) n.scrollIntoView({ block: 'nearest' }); }); const b = await el.boundingBox(); if (!b) throw new Error('introuvable : ' + sel); await tapXY(b.x + b.width / 2, b.y + b.height / 2); };
  const glisser = async (x0, y0, x1, y1) => {
    const pt = (x, y) => [{ x: Math.round(x), y: Math.round(y), id: 1 }];
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(x0, y0) });
    for (let i = 1; i <= 8; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(x0 + (x1 - x0) * i / 8, y0 + (y1 - y0) * i / 8) }); await page.waitForTimeout(12); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  };
  const etat = f => page.evaluate(f);
  const libre = () => page.waitForFunction(() => !Atelier.etat.bloque, null, { timeout: 15000 });
  // où toucher la pièce i : son point d'attache (le centre de gravité, toujours dans une pièce convexe ; sinon le centre d'un morceau)
  const ouPiece = i => page.evaluate(i => { const E = Atelier.etat, p = E.pieces[i], G = Geo; let c = [p.x, p.y]; if (p.parts.length > 1) c = G.centre(G.poser(p.parts[0], p.tours, p.envers, p.x, p.y)); return [E.O.x + c[0] * E.u, E.O.y + c[1] * E.u, E.O.x + p.x * E.u, E.O.y + p.y * E.u]; }, i);

  async function poserPiece(i, k, lieu) {
    // k : numéro du logement visé ; on tourne (et retourne) la pièce sur l'étagère, puis on la glisse
    const plan = await page.evaluate(([i, k]) => {
      const E = Atelier.etat, G = Geo, p = E.pieces[i], s = E.slots[k], c = G.recentrer(s.pts, s.c), pas = E.defi.pas;
      for (const env of [p.envers, !p.envers]) for (let t = 0; t < 8; t += pas) if (G.memesSommets(G.poser(p.pts, p.tours + t, env), c, 0.02)) return { tours: t / pas, envers: env !== p.envers, x: E.O.x + s.c[0] * E.u, y: E.O.y + s.c[1] * E.u };
      return null;
    }, [i, k]);
    if (process.env.BAVARD) console.log('    pièce', i, 'logement', k, JSON.stringify(plan));
    if (!plan) { note(lieu, 'aucune façon de poser ' + i + ' dans ' + k); return; }
    if (plan.envers) {
      const a = await ouPiece(i); await tapXY(a[0], a[1]); await page.waitForTimeout(270);     // choisit la pièce (et la tourne d'un cran)
      await tap("#retourner"); await page.waitForTimeout(270);
      return poserPiece(i, k, lieu);
    }
    for (let t = 0; t < plan.tours; t++) { const a = await ouPiece(i); await tapXY(a[0], a[1]); await page.waitForTimeout(270); }
    const a = await ouPiece(i);
    await glisser(a[0], a[1], plan.x + (a[0] - a[2]), plan.y + (a[1] - a[3]));
    await page.waitForTimeout(260);
  }

  async function jouerPieces(lieu) {
    await page.waitForFunction(() => Atelier.etat.pret && Atelier.etat.pieces.length);
    // --erreurs : une pièce posée au mauvais endroit — sur un logement qui n'est pas le sien (plan), ou à cheval sur une pièce déjà posée (silhouette)
    const seTromper = async () => {
      const faux = await page.evaluate(() => {
        const E = Atelier.etat, i = E.pieces.findIndex(p => !p.fige && p.reserve);
        if (i < 0) return null;
        if (E.defi.guide) { const p = E.pieces[i], s = E.slots.find(s => !s.occupe && s.cle !== p.cle); return s ? { i, x: E.O.x + s.c[0] * E.u, y: E.O.y + s.c[1] * E.u } : null; }
        const q = E.pieces.find(p => !p.reserve); if (!q) return null;
        const c = Geo.centre(Geo.poser(q.parts[0], q.tours, q.envers, q.x, q.y)); return { i, x: E.O.x + c[0] * E.u, y: E.O.y + c[1] * E.u };
      });
      if (!faux) return false;
      const a = await ouPiece(faux.i); await glisser(a[0], a[1], faux.x + a[0] - a[2], faux.y + a[1] - a[3]); await page.waitForTimeout(500);
      const err = await etat(() => Atelier.etat.erreurs), txt = await page.evaluate(() => document.querySelector('#texte').textContent);
      if (!err) note(lieu, 'une pièce mal posée ne compte pas comme une erreur');
      else if (!/Ici, il faut|Cette place est pour|ne va pas ici|trop grande|trop petite|dépasse|chevauchent|Presque|bonne place/.test(txt)) note(lieu, 'pas d’explication après une erreur (« ' + txt + ' »)');
      await audit(lieu + '-erreur');
      // on la ramène sur l'étagère
      if (await page.evaluate(i => !Atelier.etat.pieces[i].reserve && !Atelier.etat.pieces[i].fige, faux.i)) { const b = await ouPiece(faux.i), et = await etat(() => Atelier.zones().etagere); await glisser(b[0], b[1], et.x + et.l / 2 + b[0] - b[2], et.y + et.h / 2 + b[1] - b[3]); await page.waitForTimeout(600); }
      return true;
    };
    let trompe = !ERREURS || await seTromper();
    // chaque pièce libre va dans un logement libre de sa forme
    const ordre = await page.evaluate(() => { const E = Atelier.etat, pris = []; return E.pieces.map((p, i) => { if (p.fige) return null; const k = E.slots.findIndex((s, k) => !s.occupe && s.cle === p.cle && pris.indexOf(k) < 0); pris.push(k); return [i, k]; }).filter(Boolean); });
    for (const [i, k] of ordre) { await libre(); if (await etat(() => Atelier.etat.fini)) break; if (await page.evaluate(i => Atelier.etat.pieces[i].fige, i)) continue; await poserPiece(i, k, lieu); if (!trompe) trompe = await seTromper(); }
  }

  async function jouerQuiz(lieu, type) {
    const n = await etat(() => (Atelier.etat.defi.etapes || Atelier.etat.defi.figures).length);
    for (let q = 0; q < n; q++) {
      await page.waitForFunction(q => Atelier.etat.q === q && !Atelier.etat.bloque, q, { timeout: 30000 });
      await page.waitForTimeout(300); await audit(lieu + '-q' + (q + 1));
      const e = await etat(() => Atelier.etat.defi.miroir ? Atelier.etat.but : Atelier.etat.etape);
      if (!e) { note(lieu, 'question introuvable'); return; }
      if (type === 'compte' || type === 'mesure' || type === 'triangles' || type === 'question') {
        const bonne = await page.evaluate(([type, e]) => String(type === 'question' ? e.bonne : type === 'compte' ? e.pts.length : type === 'triangles' ? Geo.triangles(e.segs).length : e.quoi === 'aire' ? Mesures.aire(e.dessin) : Mesures.bord(e.dessin).length), [type, e]);
        const vals = await page.$$eval('#reponses button', bs => bs.map(b => b.getAttribute('data-v')));
        if (vals.indexOf(bonne) < 0) { note(lieu, 'la bonne réponse (' + bonne + ') n’est pas proposée : ' + vals); return; }
        if (ERREURS && q === 0) {
          await tap('#reponses button[data-v="' + vals.find(v => v !== bonne) + '"]'); await page.waitForTimeout(250);
          if (!/Pas tout à fait/.test(await page.evaluate(() => document.querySelector('#message').textContent))) note(lieu, 'pas de réaction à une mauvaise réponse');
          await page.waitForTimeout(1500); await audit(lieu + '-q' + (q + 1) + '-explication');
          await libre();
          if (!(await page.evaluate(() => document.querySelector('#message').textContent)).trim()) note(lieu, 'pas d’explication après une mauvaise réponse');
        }
        await tap('#reponses button[data-v="' + bonne + '"]');
      } else if (type === 'angles') {
        const info = await page.evaluate(e => ({ droits: Mesures.droits(e), n: e.length }), e);
        if (ERREURS && q === 0 && info.droits.length < info.n) {
          const faux = [...Array(info.n).keys()].find(i => info.droits.indexOf(i) < 0);
          await tap('#figure .cible[data-sommet="' + faux + '"]'); await page.waitForTimeout(300);
          if (!/équerre/.test(await page.evaluate(() => document.querySelector('#message').textContent))) note(lieu, 'pas d’explication après un mauvais angle');
          await audit(lieu + '-q' + (q + 1) + '-explication');
        }
        for (const i of info.droits) { await tap('#figure .cible[data-sommet="' + i + '"]'); await page.waitForTimeout(160); }
      } else {
        const pas = await page.evaluate(e => Object.values(Mesures.pas(e.segs)), e);
        if (ERREURS && q === 0) {
          const faux = await page.evaluate(e => { const m = Mesures.pas(e.segs); for (let x = 0; x < e.taille[0] - 1; x++) for (let y = 0; y < e.taille[1]; y++) { const k = x + ',' + y + ' ' + (x + 1) + ',' + y; if (!m[k]) return [x, y, x + 1, y]; } return null; }, e);
          if (faux) {
            await tap('#figure .cible[data-p="' + faux[0] + ',' + faux[1] + '"]'); await tap('#figure .cible[data-p="' + faux[2] + ',' + faux[3] + '"]'); await page.waitForTimeout(250);
            if (!/pas (sur le modèle|dans le reflet)/.test(await page.evaluate(() => document.querySelector('#message').textContent))) note(lieu, 'pas d’explication après un mauvais trait');
            await audit(lieu + '-q' + (q + 1) + '-explication');
            await page.waitForTimeout(700);
          }
        }
        for (const s of pas) {
          const choisi = await page.evaluate(() => { const c = document.querySelector('#figure .cible.choisi'); return c ? c.getAttribute('data-p') : null; });
          const a = s[0] + ',' + s[1], b = s[2] + ',' + s[3];
          if (choisi === a) await tap('#figure .cible[data-p="' + b + '"]');
          else if (choisi === b) await tap('#figure .cible[data-p="' + a + '"]');
          else { if (choisi) await tap('#figure .cible[data-p="' + choisi + '"]'); await tap('#figure .cible[data-p="' + a + '"]'); await tap('#figure .cible[data-p="' + b + '"]'); }
          await page.waitForTimeout(90);
        }
      }
    }
  }

  await page.goto(URL0); await page.evaluate(() => localStorage.clear()); await page.reload();
  await page.waitForSelector('#accueil:not([hidden])'); await page.waitForTimeout(700); await audit('accueil');
  for (const age of SEUL ? [SEUL.split(':')[0]] : AGES) {
    const premier = SEUL ? SEUL.split(':')[1] - 1 : 0;
    if (SEUL) await page.evaluate(a => { for (let i = 0; i < Defis[a].length; i++) Atelier.memo[a].etoiles[i] = 3; }, age);
    await tap('.age[data-age="' + Math.min(age, 7) + '"]'); await page.waitForSelector('#carte:not([hidden])');
    if (+age === 9) { await page.waitForTimeout(550); if (!await page.isVisible('#plusDifficile')) { await tap('#changer'); await page.evaluate(() => { Defis[7].forEach((_, i) => { Atelier.memo[7].etoiles[i] = Atelier.memo[7].etoiles[i] || 1; }); }); await tap('.age[data-age="7"]'); await page.waitForTimeout(550); } await tap('#plusDifficile'); await page.waitForTimeout(100); } await audit(age + '-carte');
    const defs = await page.evaluate(a => Defis[a].map(d => ({ type: d.type, figure: d.figure || '' })), age);
    await page.waitForTimeout(520); await tap('#etapes button[data-n="' + premier + '"]');
    for (let n = premier; n < defs.length; n++) {
      const d = defs[n], lieu = age + '-' + String(n + 1).padStart(2, '0') + '-' + d.type + (d.figure ? '-' + d.figure : '');
      await page.waitForFunction(n => document.body.getAttribute('data-ecran') === 'jeu' && Atelier.etat.n === n && Atelier.etat.pret, n);
      await page.waitForTimeout(450); await audit(lieu);
      const quiz = !/^(puzzle|tangram|pavage)$/.test(d.type);
      try { if (quiz) await jouerQuiz(lieu, d.type); else await jouerPieces(lieu); } catch (e) { note(lieu, 'le joueur est bloqué : ' + e.message.split('\n')[0]); }
      try { await page.waitForSelector('#bravo:not([hidden])', { timeout: 20000 }); } catch (e) {
        note(lieu, 'défi non réussi'); await audit(lieu + '-bloque');
        await page.evaluate(([a, n]) => { Atelier.memo[a].etoiles[Defis[a][n].memo] = 1; }, [age, n]);
        if (n < defs.length - 1) { await tap('#plan'); await page.waitForTimeout(600); await tap('#etapes button[data-n="' + (n + 1) + '"]'); continue; } else break;
      }
      const et = await page.getAttribute('#bravo', 'data-etoiles');
      if (!ERREURS && et !== '3') note(lieu, 'sans erreur, ' + et + ' étoile(s) au lieu de 3 (erreurs ' + (await etat(() => Atelier.etat.erreurs)) + ', aides ' + (await etat(() => Atelier.etat.aides)) + ')');
      await page.waitForTimeout(700); await audit(lieu + '-bravo');
      if (SEUL) { await ctx.close(); return; }
      await tap('#suivant');
    }
    await page.waitForSelector('#fin:not([hidden])'); await page.waitForTimeout(600); await audit(age + '-fin');
    await tap('#finCarte'); await page.waitForSelector('#carte:not([hidden])'); await audit(age + '-carte-finie');
    await tap('#changer'); await page.waitForSelector('#accueil:not([hidden])');
  }
  await ctx.close();
}

(async () => {
  const nav = await chromium.launch();
  for (const t of TAILLES) { console.log('— ' + t.join('x')); try { await jouerTaille(nav, t); } catch (e) { note(t.join('x'), 'arrêt : ' + e.message.split('\n')[0]); } }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s).' : '\nTout est joué jusqu’au bout, sans souci.');
  process.exit(soucis.length ? 1 : 0);
})();
