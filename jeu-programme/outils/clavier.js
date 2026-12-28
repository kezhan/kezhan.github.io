#!/usr/bin/env node
/* node jeu-programme/outils/clavier.js
 * Au clavier : dans chaque geste du CM1 et du CM2 (et la droite du CE1), chaque commande reçoit le focus, on appuie sur Entrée, et l'on garde sa place.
 * Une part du dessin qu'on touche du doigt sans tabindex a toujours ses boutons − et + : ce sont eux qu'on essaie.
 * Un geste qui redessine ses boutons ne doit pas renvoyer l'enfant en haut de la page. Trois pages à la fois. */
'use strict';
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..');
const L = [['ce1', 'droite']].concat('egalfrac,fracde,decidroite,decivaleur,foisposee,divdeci,prop,pourcent,echelle,tourcercle,volume,rapporteur,tracerangle,triangles,hauteur,construire,symetrie,agrandir,courbe,moyenne,issues,condition,motif'.split(',').map(l => ['cm2', l]));
global.window = global; require('../programmes/fr-cm1-maths.js'); const O = {}; ['../exos', '../exos-ce1', '../exos-ce2', '../exos-gs', '../gestes', '../gestes-cm1', '../gestes-cm2', '../a-la-main', '../exos-cm1'].forEach(f => require(f + '.js'));
const lignes = []; (function v(x) { if (Array.isArray(x)) { if (typeof x[0] === 'string' && Exos.X[x[3]]) lignes.push(x); else x.forEach(v); } else if (x && typeof x === 'object') Object.values(x).forEach(v); })(Programmes);
require('../programmes/fr-cm1-francais.js'); require('../programmes/fr-cm2-francais.js'); ['mots-fr', 'exos-fr', 'gestes-fr'].forEach(f => ['', '-ce1', '-ce2', '-cm1', '-cm2'].forEach(c => { if (fs.existsSync(path.join(__dirname, '..', f + c + '.js'))) require('../' + f + c + '.js'); }));
lignes.forEach(l => { const t = Exos.X[l[3]](0).type; if (!O[t] && !/^(choix|nombre)$/.test(t)) { O[t] = 1; L.push(['cm1', l[0]]); } });
// le français du CM1 et du CM2 : ses gestes à lui, et ceux qu'il reprend
const F = {}; Programmes.filter(p => /^fr-cm[12]-francais$/.test(p.id)).forEach(p => p.parties.forEach(x => x.lignes.forEach(l => { const t = Exos.X[l[3]](0).type; if (!F[t] && !/^(choix|ecrire|lecture)$/.test(t)) { F[t] = 1; L.push([p.id.slice(3), l[0]]); } })));
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { if (e) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'content-type': { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css' }[path.extname(f)] || 'application/octet-stream' }); r.end(b); }); }).listen(0, async () => {
  const b = await chromium.launch(), U = 'http://127.0.0.1:' + srv.address().port + '/jeu-programme/'; let n = 0, ko = 0, i = 0;
  const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
  await Promise.all([0, 1, 2].map(async () => {
    const p = await b.newPage({ viewport: { width: 1024, height: 768 } }); p.on('pageerror', e => ok(false, e.message));
    while (i < L.length) {
      const [c, l] = L[i++], S = ['data-k', 'data-t', 'data-g'].map(a => '#scene button[' + a + '], #scene [tabindex][' + a + ']').join(); await p.goto(U + '?classe=fr-' + (/-/.test(c) ? c : c + '-maths') + '&ligne=' + l); await p.waitForSelector(S); await p.waitForTimeout(300); if (await p.isVisible('.main .auclavier')) await p.click('.main .auclavier');
      const total = await p.evaluate(s => document.querySelectorAll(s).length, S); ok(total, c + '/' + l + ' : aucune commande');
      for (let j = 0, vus = 0; j < total && vus < 6; j++) {
        const nom = await p.evaluate(([s, j]) => { const e = document.querySelectorAll(s)[j]; if (!e || e.disabled || !e.getClientRects().length || document.querySelector('#scene.finie')) return ''; e.focus(); window.NOM = (e.getAttribute('aria-label') || e.textContent).trim(); return (document.activeElement === e ? '' : '!') + (e.getAttribute('aria-label') || e.textContent).trim(); }, [S, j]); if (!nom) continue;
        vus++; ok(nom[0] !== '!', c + '/' + l + ' : « ' + nom.slice(1) + ' » ne se prend pas au clavier'); await p.keyboard.press('Enter'); await p.waitForTimeout(60);
        // un choix fait se referme : le bouton n'existe plus pour le clavier, mais la touche Tab doit repartir d'ici
        if (await p.evaluate(([s, j]) => { const e = document.querySelectorAll(s)[j]; return document.activeElement === document.body && (!e || e.disabled || (e.getAttribute('aria-label') || e.textContent).trim() !== window.NOM); }, [S, j])) await p.keyboard.press('Tab');
        const ou = await p.evaluate(() => { const e = document.activeElement; return document.querySelector('#scene.finie') || e.closest('#scene') || /^(Vérifier|Continuer|Partir|Zoomer)/.test(e.textContent.trim()) ? '' : e.tagName; }); ok(!ou, c + '/' + l + ' : la place est perdue après « ' + nom + ' »');
      }
    }
  }));
  await b.close(); srv.close(); console.log(L.length + ' gestes, ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exitCode = ko ? 1 : 0;
});
