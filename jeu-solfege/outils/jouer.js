// Joue tout le jeu comme un enfant (vrais touchers sur l'écran), aux deux âges et aux cinq tailles, et vérifie les invariants.
//   node jouer.js <adresse de base> <dossier de captures> [--lent] [--tailles=1180x820,390x844] [--ages=4,7] [--etapes=3,4] [--sans-captures] [--tout]
//   ex. : node jouer.js http://127.0.0.1:8201/ /tmp/captures
// L'adresse de base est celle de la racine du site (le jeu est à <base>jeu-solfege/). Sort avec le code 1 au premier souci.
// Par défaut le jeu est ouvert avec ?essai (quatre fois plus vite, et la bonne réponse lisible dans window.__essai) ;
// --lent le joue à la vraie vitesse (?essai=lent). Chaque réponse est donnée en touchant l'interface, jamais en appelant le jeu.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');

const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
const opt = n => { const a = args.find(x => x.startsWith('--' + n)); return a ? (a.split('=')[1] || true) : null; };
if (libres.length < 2) { console.error('usage : node jouer.js <adresse de base> <dossier de captures> [--lent] [--tailles=LxH,…] [--ages=4,7] [--etapes=1,2] [--sans-captures]'); process.exit(2); }
const BASE = libres[0].replace(/\/?$/, '/'), DOSSIER = libres[1], LENT = !!opt('lent'), CAPTURES = !opt('sans-captures');
const TAILLES = (opt('tailles') || '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
const AGES = (opt('ages') || '4,7,9').split(',').map(Number);
const ETAPES = opt('etapes') ? String(opt('etapes')).split(',').map(Number) : null;      // numéros d'étapes (à partir de 1) ; les autres sont marquées réussies d'avance
const VIT = LENT ? 1 : 0.25, ATTENTE = LENT ? 60000 : 25000;
const pause = ms => new Promise(r => setTimeout(r, ms));
if (CAPTURES) fs.mkdirSync(DOSSIER, { recursive: true });

const TOUT = !!opt('tout'), vus = {}; let nbSoucis = 0;      // --tout : ne s'arrête pas au premier souci d'affichage, les liste tous
class Souci extends Error {}
function souci(ou, quoi) { throw new Souci(ou + ' : ' + quoi); }

async function partie(navigateur, L, H, age) {
  const nom = L + 'x' + H + '-a' + age, erreurs = [];
  const ctx = await navigateur.newContext({ viewport: { width: L, height: H }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  await ctx.route(u => !u.href.startsWith(BASE), r => r.abort());
  const page = await ctx.newPage(), cdp = await ctx.newCDPSession(page);
  page.on('console', m => { if (m.type() === 'error' && !/ERR_FAILED|Failed to load resource/.test(m.text())) erreurs.push('console : ' + m.text()); });
  page.on('pageerror', e => erreurs.push('exception : ' + e.message));
  page.on('response', r => { if (r.status() >= 400) erreurs.push('HTTP ' + r.status() + ' ' + r.url()); });
  let n = 0, ou = nom;
  const E = f => page.evaluate(f);
  const etat = () => E(() => { const e = window.__essai; return { ecran: e.ecran, i: e.i, acquis: e.acquis, verrou: e.verrou, aide: !!e.aide, fini: !!e.fini, sol: e.q && e.q.sol, type: document.querySelector('#jeu').dataset.type, bravo: !document.querySelector('#bravo').hidden }; });
  async function photo(quoi) { if (CAPTURES) await page.screenshot({ path: path.join(DOSSIER, nom + '-' + String(++n).padStart(3, '0') + '-' + quoi + '.png') }); }

  // les invariants : rien ne déborde, rien hors de l'écran, cibles d'au moins 44 px, pas de texte coupé, pas d'erreur
  async function verifier(quoi) {
    if (erreurs.length) souci(ou + ' ' + quoi, erreurs.join(' | '));
    const s = await E(() => {
      const W = innerWidth, Hh = innerHeight, pb = [], vu = e => { const r = e.getBoundingClientRect(), c = getComputedStyle(e); return r.width > 0 && r.height > 0 && c.visibility !== 'hidden' && !e.closest('[hidden]'); };
      const de = document.scrollingElement;
      if (de.scrollWidth > W + 1 || de.scrollHeight > Hh + 1) pb.push('la page déborde (' + de.scrollWidth + 'x' + de.scrollHeight + ' pour ' + W + 'x' + Hh + ')');
      const dit = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().replace(/\s+/g, '.') : '')) + (e.dataset && e.dataset.v ? '[' + e.dataset.v + ']' : '') + (e.dataset && e.dataset.k ? '[' + e.dataset.k + ']' : '');
      const liste = document.querySelector('#etapes');
      // ce qu'on touche
      document.querySelectorAll('button, a, #scene [data-k] > .hit, #heros [data-k], #scene .rang > .hit').forEach(e => {
        if (!vu(e) || e.disabled) return;
        const r = e.getBoundingClientRect(), dansListe = liste && liste.contains(e);
        if (r.width < 43.5 || r.height < 43.5) pb.push('cible trop petite ' + dit(e) + ' ' + r.width.toFixed(0) + 'x' + r.height.toFixed(0));
        if (!dansListe && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > Hh + 1)) pb.push('hors écran ' + dit(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round));
        if (/^(BUTTON|A)$/.test(e.tagName)) [].forEach.call(e.querySelectorAll('span, b, i'), t => {      // un texte qui dépasse de son bouton
          const q = t.getBoundingClientRect(); if (q.width && (q.left < r.left - 2 || q.right > r.right + 2 || q.top < r.top - 2 || q.bottom > r.bottom + 2 || t.scrollWidth > t.clientWidth + 2 && getComputedStyle(t).display !== 'inline')) pb.push('texte coupé dans ' + dit(e));
        });
      });
      // les textes
      ['#consigne', '#aide', '#annonce', '#ruban', '.carton', '#carteTitre', '.titre', '#outils', '#reponses', '#progres'].forEach(sel => {
        const e = document.querySelector(sel); if (!e || !vu(e)) return;
        const r = e.getBoundingClientRect();
        if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > Hh + 1) pb.push('hors écran ' + sel + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round));
        if (e.scrollHeight > e.clientHeight + 2 && sel !== '#progres') pb.push('contenu coupé (à faire défiler) dans ' + sel + ' : ' + e.scrollHeight + ' > ' + e.clientHeight);
      });
      // la consigne ne recouvre pas la barre, l'aide ne recouvre pas la consigne
      const c = document.querySelector('#consigne'), b = document.querySelector('#barre'), a = document.querySelector('#aide'), sc = document.querySelector('#scene svg');
      if (c && vu(c) && c.getBoundingClientRect().top < b.getBoundingClientRect().bottom - 1) pb.push('la consigne passe sous la barre');
      if (sc && vu(sc)) { const r = sc.getBoundingClientRect(); if (r.width < 150 || r.height < 110) pb.push('scène minuscule ' + Math.round(r.width) + 'x' + Math.round(r.height)); }
      if (a && vu(a) && c && vu(c)) { const ra = a.getBoundingClientRect(), rc = c.getBoundingClientRect(); if (ra.top < rc.bottom - 2 && ra.bottom > rc.top && !document.querySelector('#jeu').classList.contains('clavier-visible')) pb.push('l’aide recouvre la consigne'); }
      return pb;
    });
    if (s.length && TOUT) { const neufs = s.filter(x => !vus[nom + x.replace(/[0-9]+/g, '')]); neufs.forEach(x => { vus[nom + x.replace(/[0-9]+/g, '')] = 1; }); if (neufs.length) { nbSoucis += neufs.length; console.log('souci  ' + ou + ' ' + quoi + ' : ' + neufs.join(' | ')); await photo('SOUCI-' + quoi); } }
    else if (s.length) { await photo('SOUCI-' + quoi); souci(ou + ' ' + quoi, s.join(' | ')); }
  }

  // toucher le milieu d'un élément, après avoir vérifié que rien ne le cache
  async function boite(sel) {
    const b = await page.evaluate(sel => {
      const e = document.querySelector(sel); if (!e) return null;
      const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, dessus = document.elementFromPoint(x, y);
      return { x, y, l: r.width, h: r.height, libre: !!dessus && (e.contains(dessus) || (!!e.closest('[data-k], .rang, button, a') && e.closest('[data-k], .rang, button, a').contains(dessus))), dessus: dessus ? dessus.tagName + '#' + dessus.id + '.' + (dessus.className.baseVal !== undefined ? dessus.className.baseVal : dessus.className) : 'rien' };
    }, sel);
    if (!b) souci(ou, 'introuvable : ' + sel);
    return b;
  }
  async function toucher(sel, tolereCache) {
    const b = await boite(sel);
    if (!b.libre && !tolereCache) { await photo('SOUCI-cache'); souci(ou, sel + ' est caché par ' + b.dessus); }
    await page.touchscreen.tap(b.x, b.y);
  }
  async function attendre(f, quoi, arg) {
    try { await page.waitForFunction(f, arg, { timeout: ATTENTE, polling: 50 }); }
    catch (e) { await photo('SOUCI-attente'); souci(ou, 'blocage en attendant « ' + quoi + ' » ' + JSON.stringify(await etat())); }
  }
  const libre = () => attendre(() => { const e = window.__essai; return e.q && !e.verrou && !e.aide && !(performance.now() < e.calme); }, 'la question prête');   // comme un enfant : pas dans le tiers de seconde où le jeu ignore les doubles touchers
  // la place (sur l'écran) d'une position de la portée, au-dessus de la colonne x
  async function surPortee(pos, colonne) {
    return page.evaluate(([pos, colonne]) => {
      const svg = document.querySelector('#scene svg'), ys = [].map.call(svg.querySelectorAll(':scope > line.fil'), l => { const r = l.getBoundingClientRect(); return r.top + r.height / 2; }).sort((a, b) => b - a);
      const pas = (ys[0] - ys[1]) / 2, rangs = svg.querySelectorAll('.rang'), z = svg.querySelector('.zone').getBoundingClientRect();
      let x = z.left + z.width / 2; if (rangs.length) { const r = rangs[colonne].getBoundingClientRect(); x = r.left + r.width / 2; }
      return { x, y: ys[0] - pos * pas };
    }, [pos, colonne]);
  }
  async function poser(positions) { for (let i = 0; i < positions.length; i++) { const p = await surPortee(positions[i], i); await page.touchscreen.tap(p.x, p.y); await pause(60); } }
  async function frapper(ecarts) {     // des coups de tambour bien espacés : touchers envoyés tels quels, sans attente de Playwright
    const b = await boite('#tambour'), t0 = Date.now(); let t = 0;
    for (let i = 0; i <= ecarts.length; i++) {
      if (i) { t += ecarts[i - 1]; await pause(Math.max(0, t0 + t - Date.now())); }
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', timestamp: (t0 + t) / 1000, touchPoints: [{ x: b.x, y: b.y }] });   // l'instant voulu, même si la machine d'essai traîne
      cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    }
  }

  // une réponse à la question en cours ; juste = false : une vraie erreur d'enfant
  async function repondre(e, juste) {
    const s = e.sol, t = e.type;
    if (t === 'meme') {
      const k = juste ? s.k : (s.k + 1) % 3;
      await toucher('#cand' + k + ' > .hit'); await pause(80); await toucher('#reponses .carte');
    } else if (t === 'noms' || t === 'oreille') {
      const k = juste ? s.k : await page.evaluate(k => [].map.call(document.querySelectorAll('#scene [data-k]'), o => o.dataset.k).filter(x => x !== k)[0], s.k);
      await toucher('#scene [data-k="' + k + '"] > .hit');
    } else if (t === 'simon') {
      if (juste) for (const k of s.suite) { await toucher('#scene [data-k="' + k + '"] > .hit'); await pause(120); }
      else await toucher('#scene [data-k="' + ['do', 'ré', 'mi'].filter(x => x !== s.suite[0])[0] + '"] > .hit');
    } else if (t === 'echo') {
      await attendre(() => document.querySelector('#annonce').textContent.replace(/\u00a0/g, ' ') === 'À toi !' && !document.querySelector('#annonce').hidden, '« À toi ! »');
      const u = LENT ? s.battue * 1000 : 0.72 * VIT * Math.max(1500, s.battue * 2400);   // en accéléré on frappe plus lentement que le modèle (c'est le rythme qui compte), juste avant que le jeu ne juge
      await frapper(juste ? s.motif.map(x => x * u) : s.motif.slice(1).map(x => x * u));
    } else if (t === 'clavier') {
      return 'clavier';
    } else if (s.pos) {
      const p = juste ? s.pos : s.pos.map((x, i) => i ? x : (x + 1 > (t === 'dictee' ? (s.pos.length > 3 ? 6 : 5) : 8) ? x - 1 : x + 1));
      await poser(p); await toucher('#reponses .carte[data-v="ok"]');
    } else if (s.carte !== undefined) {
      const v = juste ? String(s.carte) : await page.evaluate(v => [].map.call(document.querySelectorAll('#reponses .carte'), c => c.dataset.v).filter(x => x !== v)[0], String(s.carte));
      await toucher('#reponses .carte[data-v="' + v + '"]');
    } else souci(ou, 'question sans solution connue : ' + JSON.stringify(e));
  }
  async function clavier(e, avecFautes) {
    const notes = e.sol.touches; let i = 0, fautes = avecFautes ? 2 : 0;
    while (i < notes.length) {
      if (fautes) {                                              // deux fausses notes de suite : l'aide allume la bonne touche
        const autre = notes[i] === 'la' ? 'si' : 'la';
        await toucher('.touche[data-t="' + autre + '"]'); await pause(120); await toucher('.touche[data-t="' + autre + '"]'); fautes = 0;
        await attendre(() => !!window.__essai.aide, 'l’aide du clavier');
        await pause(200); await photo(etapeNom + '-aide'); await verifier('aide du clavier');
        if (!(await E(() => !!document.querySelector('.touche.allumee')))) souci(ou, 'la bonne touche n’est pas allumée');
        await toucher('#aideOk'); await attendre(() => !window.__essai.aide, 'l’aide fermée'); await libre();
        continue;
      }
      await toucher('.touche[data-t="' + notes[i] + '"]'); i++; await pause(LENT ? 220 : 70);
    }
  }

  let etapeNom = '';
  try {
    await page.goto(BASE + 'jeu-solfege/index.html?essai' + (LENT ? '=lent' : ''), { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.__essai && document.querySelector('#heros svg'));
    const total = await page.evaluate(a => window.Solfege.ETAPES[a].length, age);
    if (ETAPES || age === 9) {      // pour ne rejouer que quelques étapes : les précédentes sont notées réussies, comme après une vraie partie
      await page.evaluate(([a, garde]) => { const m = { son: true, fait: { 4: {}, 7: {}, 9: {} } }; if (a === 9) window.Solfege.ETAPES[7].forEach(x => { m.fait[7][x.id] = 1; }); window.Solfege.ETAPES[a].forEach((x, i) => { if (garde && i < Math.min.apply(null, garde) - 1) m.fait[a][x.id] = 1; }); localStorage.setItem('oiseaux-sur-le-fil', JSON.stringify(m)); }, [age, ETAPES]);
      await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.__essai && document.querySelector('#heros svg'));
    }
    await pause(300); await photo('accueil'); await verifier('accueil');
    await toucher('#heros [data-k="sol"]');               // un oiseau de l'accueil chante quand on le touche
    await toucher('.age[data-age="' + (age === 4 ? 4 : 7) + '"]');
    await attendre(() => window.__essai.ecran === 'carte', 'le chemin des étapes');
    if (age === 9) { await pause(500); await toucher('#plusDifficile'); await attendre(() => window.__essai.age === 9, 'la troisième volière'); }
    await pause(250); await photo('chemin'); await verifier('chemin');
    const premiere = ETAPES ? Math.min.apply(null, ETAPES) - 1 : 0, derniere = ETAPES ? Math.max.apply(null, ETAPES) - 1 : total - 1;
    for (let i = premiere; i <= derniere; i++) {
      const info = await page.evaluate(([a, i]) => { const x = window.Solfege.ETAPES[a][i]; return { id: x.id, but: x.but, type: x.type }; }, [age, i]);
      etapeNom = String(i + 1).padStart(2, '0') + '-' + info.id; ou = nom + ' étape ' + (i + 1) + ' (' + info.id + ')';
      if (i === premiere) {
        await page.evaluate(i => document.querySelector('.etape[data-i="' + i + '"]').scrollIntoView({ block: 'center' }), i);
        if (await page.evaluate(i => document.querySelector('.etape[data-i="' + i + '"]').disabled, i)) souci(ou, 'étape fermée');
        await toucher('.etape[data-i="' + i + '"]');
      }
      await attendre(i => window.__essai.ecran === 'jeu' && window.__essai.i === i && !!window.__essai.aide, 'la leçon', i);
      await pause(LENT ? 600 : 350); await photo(etapeNom + '-lecon'); await verifier('leçon');
      await toucher('#aideOk');
      let questions = 0, erreurFaite = false, formes = {};
      for (;;) {
        await libre();
        let e = await etat();
        if (e.i !== i) souci(ou, 'le jeu a changé d’étape tout seul');
        if (++questions > info.but * 3 + 6) souci(ou, 'étape interminable : ' + questions + ' questions pour ' + info.but + ' réussites');
        const cle = await E(() => document.querySelector('#consigne').textContent.replace(/«.*»|[0-9]+|\b(do|ré|mi|fa|sol|la|si)\b.*/g, '').slice(0, 28));
        if (!formes[cle]) { formes[cle] = 1; await pause(LENT ? 300 : 120); await photo(etapeNom + '-jeu' + Object.keys(formes).length); }
        await verifier('question ' + questions);
        if (!erreurFaite) {                                      // une erreur, pour voir l'aide qui explique
          erreurFaite = true;
          if (e.type === 'clavier') { await clavier(e, true); }
          else {
            await repondre(e, false);
            await attendre(() => !!window.__essai.aide, 'l’aide après une erreur');
            const txt = await E(() => document.querySelector('#aideTexte').textContent);
            if (txt.length < 40) souci(ou, 'aide trop courte pour expliquer : « ' + txt + ' »');
            await pause(LENT ? 900 : 450); await photo(etapeNom + '-aide'); await verifier('aide');
            await toucher('#aideOk'); await attendre(() => !window.__essai.aide, 'l’aide fermée');
            await libre(); e = await etat();
          }
        } else if (e.type === 'clavier') await clavier(e, false);
        await E(() => { window.__essai.q.__vue = 1; });
        if (e.type !== 'clavier') await repondre(e, true);
        // la suite : une autre question, la même à refaire (clavier joué avec des fautes), ou l'étape réussie
        await attendre(() => { const s = window.__essai; return !document.querySelector('#bravo').hidden || !!s.aide || (s.q && !s.q.__vue); }, 'la suite après une bonne réponse');
        e = await etat();
        if (e.bravo) break;
        if (e.aide) {
          if (e.type === 'clavier') { await pause(200); await verifier('mélodie à rejouer'); await toucher('#aideOk'); await attendre(() => !window.__essai.aide, 'l’aide fermée'); await libre(); await clavier(await etat(), false);
            await attendre(() => { const s = window.__essai; return !document.querySelector('#bravo').hidden || (s.q && !s.q.__vue); }, 'la suite après la mélodie rejouée'); if ((await etat()).bravo) break; }
          else if (e.type === 'echo') { await pause(200); await toucher('#aideOk'); await attendre(() => !window.__essai.aide, 'l’aide fermée'); }   // un rythme mal frappé (machine chargée) : on le refait
          else { await photo('SOUCI-refus'); souci(ou, 'la bonne réponse a été refusée : ' + JSON.stringify(e.sol) + ' → « ' + await E(() => document.querySelector('#aideTexte').textContent) + ' »'); }
        }
      }
      await pause(LENT ? 900 : 700); await photo(etapeNom + '-bravo'); await verifier('bravo');
      const fait = await page.evaluate(([a, id]) => { try { return JSON.parse(localStorage.getItem('oiseaux-sur-le-fil')).fait[a][id]; } catch (e) { return 0; } }, [age, info.id]);
      if (!fait) souci(ou, 'réussite non gardée en mémoire');
      if (i < total - 1 && i < derniere) await toucher('#suivante');
      else if (i === total - 1) {
        if (!(await E(() => document.querySelector('#suivante').hidden))) souci(ou, '« Étape suivante » proposée après la dernière étape');
        if (!ETAPES && !/toutes les étapes/.test(await E(() => document.querySelector('#bravoTexte').textContent))) souci(ou, 'la fin n’est pas annoncée');
      }
    }
    ou = nom + ' fin';
    await toucher('#versCarte'); await attendre(() => window.__essai.ecran === 'carte', 'le retour au chemin');
    await pause(250); await photo('chemin-fin'); await verifier('chemin final');
    if (!ETAPES) { const r = await E(() => [document.querySelectorAll('.etape.faite').length, document.querySelectorAll('.etape').length]); if (r[0] !== r[1]) souci(ou, r[0] + ' étapes réussies sur ' + r[1]); }
    await toucher('#maison'); await attendre(() => window.__essai.ecran === 'accueil', 'le retour à l’accueil');
    await verifier('accueil final');
  } finally { await ctx.close(); }
  return n;
}

(async () => {
  const navigateur = await chromium.launch(), debut = Date.now();
  let code = 0;
  try {
    for (const [L, H] of TAILLES) for (const age of AGES) {
      const t = Date.now(), n = await partie(navigateur, L, H, age);
      console.log('ok  ' + L + 'x' + H + ' ' + age + ' ans : jeu joué jusqu’au bout' + (CAPTURES ? ', ' + n + ' captures' : '') + ' (' + ((Date.now() - t) / 1000).toFixed(0) + ' s)');
    }
    if (nbSoucis) { code = 1; console.log(nbSoucis + ' SOUCI(S)'); } else console.log('TOUT EST BON (' + ((Date.now() - debut) / 1000).toFixed(0) + ' s)');
  } catch (e) {
    code = 1; console.error(e instanceof Souci ? 'SOUCI  ' + e.message : e);
  }
  await navigateur.close(); process.exit(code);
})();
