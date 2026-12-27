// node outils-jeux/ouvert.js [jeu-X …] : ouvre chaque jeu avec un nouveau joueur, à trois niveaux, entre dans sa carte et liste ce qui est encore fermé
// (bouton désactivé, cadenas, « pas encore ouvert »). Tout doit être ouvert d'emblée. Il faut un serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '..');
const jeux = process.argv.slice(2).length ? process.argv.slice(2) : fs.readdirSync(R).filter(d => /^jeu-/.test(d) && fs.existsSync(path.join(R, d, 'index.html')));
const FERME = `(() => { const vu = e => { const q = e.getBoundingClientRect(); return q.width > 24 && q.height > 24 && getComputedStyle(e).visibility !== 'hidden'; }, l = new Set();
  document.querySelectorAll('button, [role=button], a, li').forEach(e => { if (!vu(e)) return; const n = ((e.getAttribute('aria-label') || '') + ' ' + e.textContent).replace(/\\s+/g, ' ').trim(), c = e.className && e.className.baseVal === undefined ? String(e.className) : '';
    const signe = /(^|[ -])(ferm[eé]e?|verrou(ille)?e?|bloque|cadenas|clos)( |$)/.test(c) || /pas encore ouvert|encore ferm|ferm[ée]e?\\b.*(d.abord|termine)|verrouill|à débloquer/i.test(n) || e.querySelector('.cadenas, .verrou, [class*=cadenas]') && vu(e.querySelector('.cadenas, .verrou, [class*=cadenas]').closest('button, a, li') || e);
    const mort = (e.disabled || e.getAttribute('aria-disabled') === 'true') && /mission|niveau|lecon|leçon|etape|ile|monde|carte|chapitre|histoire|station|defi|tuile|lieu|case/i.test(c);
    if (signe || mort) l.add(n.slice(0, 40) || c); }); return [...l]; })()`;
(async () => {
  const b = await chromium.launch(), bilan = {}, file = []; for (const j of jeux) for (const a of ['4', '7', '11']) file.push([j, a]);
  const un = async ([j, a]) => { const p = await (await b.newContext({ viewport: { width: 1180, height: 820 } })).newPage(); let max = [];
    try { await p.route(u => !/localhost/.test(u.host), r => r.abort()); await p.goto('http://localhost:8811/joueurs/'); await p.evaluate(a => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }).id), a);
      await p.goto('http://localhost:8811/' + j + '/', { waitUntil: 'load' }); await p.waitForTimeout(700); const lis = async () => { const l = await p.evaluate(FERME); if (l.length > max.length) max = l; }; await lis();
      for (let k = 0; k < 3; k++) { const ok = await p.evaluate(() => { const vu = e => e.offsetWidth > 0 && e.getBoundingClientRect().height > 0; const e = [...document.querySelectorAll('.age, .porte, .choixAge button, [data-age], #jouer, #commencer, #entrer, .jouer, #start, .demarrer, #passeportBouton, [id*=asseport], .versCarte, #versCarte, #menu, #carnet, #plan')].find(vu) || [...document.querySelectorAll('button')].find(e => vu(e) && /^(jouer|commencer|entrer|c’est parti|en route)/i.test(e.textContent.trim())); if (e) { e.click(); return 1; } return 0; }); if (!ok) break; await p.waitForTimeout(700); await lis(); }
    } catch (e) { max = ['ERREUR ' + e.message.split('\n')[0].slice(0, 80)]; } if (max.length) (bilan[j] = bilan[j] || []).push(a + ' : ' + max.length + ' (' + max.slice(0, 3).join(' | ') + ')'); await p.context().close(); };
  await Promise.all([0, 1, 2, 3, 4].map(async () => { while (file.length) await un(file.shift()); }));
  Object.keys(bilan).sort().forEach(j => console.log(j + '\n   ' + bilan[j].join('\n   '))); console.log(jeux.length + ' jeux, ' + Object.keys(bilan).length + ' avec quelque chose de fermé.'); await b.close(); process.exit(Object.keys(bilan).length ? 1 : 0);
})();
