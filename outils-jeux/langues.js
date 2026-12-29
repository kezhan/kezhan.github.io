#!/usr/bin/env node
// Les textes des langues (joueurs/textes/LANGUE/*.js), lus par joueurs/langues.js. Le mode d'emploi : outils-jeux/tickets/SAVOIR.md, « Traduire un jeu ».
//   node outils-jeux/langues.js [jeu-x…] [--langue=en]     le contrôle, sans navigateur : un texte du code sans traduction, une traduction dont le français n'existe plus, une balise ou un {nombre} perdu, du français resté dans l'anglais, la liste à jour
//   node outils-jeux/langues.js --ecrire                   refait joueurs/textes/liste.js (langues, pages traduites) ; sur un conflit dans ce fichier, la même commande
//   node outils-jeux/langues.js extraire jeu-x             un début de fichier : les phrases françaises du code qui n'ont pas encore leur traduction
//   node outils-jeux/langues.js jouer jeu-x/outils/jouer.js [options du robot…]     n'importe quel robot, en anglais (--langue=de pour une autre) : à la fin, les phrases rencontrées sans traduction (code 1 s'il y en a)
//   node outils-jeux/langues.js ecrans jeu-x… [--taille=390x844]     petits-ecrans.js en anglais, puis les mêmes signalements en français enlevés : ce qui reste vient de la traduction
'use strict';
const fs = require('fs'), path = require('path'), { spawn, spawnSync } = require('child_process'), R = path.join(__dirname, '..'), T = path.join(R, 'joueurs/textes');
const args = process.argv.slice(2), option = (n, d) => { const a = args.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : d; }, mots = args.filter(a => a[0] !== '-');
const FR = { nom: 'Français', bonjour: 'Bonjour ! On joue en français.', voix: 'fr-FR', locale: 'fr-FR', drapeau: '<svg viewBox="0 0 60 40" aria-hidden="true"><path fill="#23408f" d="M0 0h20v40H0z"/><path fill="#fff" d="M20 0h20v40H20z"/><path fill="#d8283c" d="M40 0h20v40H40z"/></svg>' };
const propre = t => String(t).replace(/[\s\u00a0\u202f\u2009]+/g, ' ').replace(/[\u2060\u200b\u00ad]/g, '').replace(/'/g, '’').trim();

/* ---------- lire les textes ---------- */
const langues = () => fs.readdirSync(T).filter(l => fs.existsSync(path.join(T, l, 'fiche.json'))).sort();
function lire(l, n) {
  let r = null; const src = fs.readFileSync(path.join(T, l, n + '.js'), 'utf8');
  new Function('Langues', src)({ textes: (x, y, m, plus) => { r = { langue: x, nom: y, mots: m, plus: plus || {}, src }; } });
  if (!r || r.langue !== l || r.nom !== n) throw new Error(l + '/' + n + '.js : la première ligne doit dire Langues.textes(\'' + l + '\', \'' + n + '\', {'); return r;
}
const fichiers = l => fs.readdirSync(path.join(T, l)).filter(f => /\.js$/.test(f)).map(f => f.slice(0, -3)).sort();
function liste() {      // une ligne par page : deux sessions qui ajoutent chacune un jeu ne se gênent pas
  const L = { fr: FR }, P = {}, F = {}; for (const l of langues()) {
    L[l] = JSON.parse(fs.readFileSync(path.join(T, l, 'fiche.json'), 'utf8')); P[l] = {}; F[l] = fichiers(l);
    for (const n of F[l]) { const x = lire(l, n), p = x.plus.pages || (/^jeu-/.test(n) ? [n + '/'] : []); for (const q of p) P[l][q] = [n].concat(x.plus.avec || []); }
  }
  const lignes = o => Object.keys(o).sort().map(k => '      ' + JSON.stringify(k) + ': ' + JSON.stringify(o[k])).join(',\n');
  return '/* Fabriqué par « node outils-jeux/langues.js --ecrire » : les langues, et les pages traduites. Ne pas corriger à la main. */\nwindow.LANGUES = {\n  langues: {\n' + Object.keys(L).map(l => '    ' + l + ': ' + JSON.stringify(L[l])).join(',\n') + '\n  },\n  pages: {\n' + Object.keys(P).map(l => '    ' + l + ': {\n' + lignes(P[l]) + '\n    }').join(',\n') + '\n  },\n  fichiers: {\n' + Object.keys(F).map(l => '    ' + l + ': [\n' + F[l].map(n => '      ' + JSON.stringify(n)).join(',\n') + '\n    ]').join(',\n') + '\n  }\n};\n';
}

/* ---------- lire le code : les textes entre guillemets, et ceux du HTML ---------- */
function chaines(s) {
  const out = []; let i = 0, avant = ''; const n = s.length;
  while (i < n) {
    const c = s[i];
    if (c === '/' && s[i + 1] === '/') { while (i < n && s[i] !== '\n') i++; continue; }
    if (c === '/' && s[i + 1] === '*') { const f = s.indexOf('*/', i); if (f < 0) break; i = f + 2; continue; }
    if (c === '/' && (!avant || /[(,=:[!&|?{};+\n]/.test(avant) || /\breturn\s*$/.test(s.slice(i - 8, i)))) { let k = i + 1, cl = false; while (k < n && (cl || s[k] !== '/') && s[k] !== '\n') { if (s[k] === '\\') k++; else if (s[k] === '[') cl = true; else if (s[k] === ']') cl = false; k++; } i = k + 1; avant = 'x'; continue; }
    if (c === '"' || c === "'" || c === '`') {
      let k = i + 1, t = ''; const morceaux = [];
      while (k < n && s[k] !== c) {
        if (s[k] === '\\') { const e = s[k + 1]; if (e === 'u') { t += String.fromCharCode(parseInt(s.substr(k + 2, 4), 16)); k += 6; } else { t += e === 'n' ? ' ' : e; k += 2; } continue; }
        if (c === '`' && s[k] === '$' && s[k + 1] === '{') { let p = 1, q = k + 2; const d = q; while (q < n && p) { if (s[q] === '{') p++; else if (s[q] === '}') p--; else if (s[q] === '`' || s[q] === "'" || s[q] === '"') { const g = s[q]; q++; let prof = 0; while (q < n && (s[q] !== g || prof)) { if (s[q] === '\\') q++; else if (g === '`' && s[q] === '$' && s[q + 1] === '{') { prof++; q++; } else if (g === '`' && prof && s[q] === '}') prof--; q++; } } q++; } out.push(...chaines(s.slice(d, q - 1))); morceaux.push(t); t = ''; k = q; continue; }
        t += s[k++];
      }
      morceaux.push(t); out.push(...morceaux); i = k + 1; avant = 'x'; continue;
    }
    if (!/\s/.test(c)) avant = c; i++;
  }
  return out;
}
const entites = t => t.replace(/&nbsp;/g, ' ').replace(/&amp;/g, '&').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#x27;|&#39;|&apos;/g, '’').replace(/&laquo;/g, '«').replace(/&raquo;/g, '»').replace(/&times;/g, '×').replace(/&hellip;/g, '…');
function duHtml(h) { const l = []; h.replace(/<!--[\s\S]*?-->/g, '').replace(/^"[^<>]*="([^"<>]*)$/, '$1').replace(/(?:aria-label|title|alt|placeholder)="([^"]*)"/g, (m, a) => { l.push(a); return m; }).split(/<[^>]*>/).forEach(t => l.push(t)); return l.map(entites); }
function code(noms) {      // { f, t } pour chaque texte trouvé
  const l = []; for (const f of noms) { const s = fs.readFileSync(path.join(R, f), 'utf8'); if (/\.html$/.test(f)) { const js = []; const h = s.replace(/<style[\s\S]*?<\/style>/g, '').replace(/<noscript[\s\S]*?<\/noscript>/g, '').replace(/<meta[^>]*>/g, '').replace(/<script[^>]*>([\s\S]*?)<\/script>/g, (m, a) => { js.push(a); return ''; }); duHtml(h).forEach(t => l.push({ f, t, vu: /^[A-ZÀ-Ý][a-zà-ÿ’]+([ ,]|$)/.test(t) })); js.flatMap(chaines).flatMap(t => /<\w/.test(t) ? duHtml(t) : [t]).forEach(t => l.push({ f, t })); } else chaines(s).flatMap(t => /<\w|>|="/.test(t) ? duHtml(t) : [t]).forEach(t => l.push({ f, t })); }
  // « titre: 'Deux convois' » : ce que porte une telle clé se montre, même sans accent ni petit mot
  for (const f of noms) if (!/\.html$/.test(f)) for (const m of fs.readFileSync(path.join(R, f), 'utf8').matchAll(/["']?\b(?:titre|phrase|texte|consigne|question|nom|dit)["']?\s*:\s*(["'])((?:\\.|(?!\1)[^\\\n])+)\1/g)) { const t = m[2].replace(/\\u([0-9a-f]{4})/gi, (z, h) => String.fromCharCode(parseInt(h, 16))).replace(/\\(.)/g, '$1'); if (/^[A-ZÀ-Ý][a-zà-ÿ’]+([ ,]|$)/.test(t)) duHtml(t).forEach(u => l.push({ f, t: u, vu: true })); }
  return l.map(x => ({ f: x.f, t: propre(entites(x.t)), vu: x.vu })).filter(x => x.t);
}
function fichiersDe(n, plus) {
  if (plus && plus.sources) return plus.sources; const l = [], d = path.join(R, n); if (!fs.existsSync(d)) return l;
  (function voir(p) { for (const f of fs.readdirSync(p)) { const g = path.join(p, f); if (fs.statSync(g).isDirectory()) { if (!/^(outils.*|lib|moteur|modeles|images|vendor|textes)$/.test(f)) voir(g); } else if (/\.(js|mjs|html)$/.test(f) && !/^(verif|chargeur)|\.min\.|\.essai\./.test(f)) l.push(path.relative(R, g)); } })(d); return l;
}
const MOTS = /(^|[^\wà-ÿ])(le|la|les|un|une|des|du|de|et|est|tu|ton|ta|tes|en|au|aux|pour|dans|sur|avec|il|elle|on|ce|cette|qui|que|se|sont|pas|plus|vers|par|son|sa|ses|je|mon|ma|mes|touche|bravo|encore|c’est|d’abord|voilà|deux|trois|quatre|cinq)(?=$|[^\wà-ÿ])/i;
const francais = t => /(^| )(?:[dlnsjm]|qu)’[a-zà-ÿ]{2}/i.test(t) || /^[A-ZÀ-Ý][a-zà-ÿ]{3,} ?!$/.test(t) || /[A-Za-zà-ÿ]{2}/.test(t) && !/^[\w-]+$|^[.#[:]|[{}]|^\.\.?\/|https?:|=>|;$/.test(t) && (/[éèêëàâçùûîïôœ]/i.test(t) || /[a-zà-ÿ’] [a-zà-ÿ]/i.test(t) && MOTS.test(t)) || /[éèêëàçùûîïôœ]/i.test(t) && /^[\wà-ÿœ-]+$/i.test(t);
const morceaux = k => k.split(/\{[^}]*\}|<[^>]*>/).map(propre).filter(Boolean);
const phrases = t => { const p = []; const re = /[.!?…:][»”)]* (?=\S)/g; let a = 0, m; while ((m = re.exec(t))) { p.push(t.slice(a, m.index + m[0].length - 1)); a = m.index + m[0].length; } p.push(t.slice(a)); return p; };
const nu = t => t.replace(/^[\s.,:;!?()«»–—-]+|[\s.,:;!?()«»–—-]+$/g, '');

function controler(l, n) {
  const x = lire(l, n), non = [], cles = Object.keys(x.mots).map(propre), P = x.plus, F = fichiersDe(n, P), sansGras = t => P.gras ? t.split(P.gras).join('') : t, tout = code(F).map(o => P.gras ? { f: o.f, t: propre(sansGras(o.t)), vu: o.vu } : o).filter(o => o.t), corps = tout.map(o => o.t).join('\n').toLowerCase() + '\n' + propre(sansGras(F.map(f => fs.readFileSync(path.join(R, f), 'utf8')).join('\n'))).toLowerCase().replace(/\\u00a0|\\u202f/g, ' ').replace(/ +/g, ' ').replace(/\\’/g, '’');
  // la voix : joueurs/langues.js ne traduit que ce qu'un jeu annonce en français ; « u.lang = en-GB » ferait lire le français par une voix anglaise
  for (const f of F) if (/\.lang\s*=\s*LG\b/.test(fs.readFileSync(path.join(R, f), 'utf8'))) non.push('la voix reçoit une phrase française et une langue étrangère (laisser u.lang à fr-FR) : ' + f);
  const dejaVu = {}; for (const m of x.src.matchAll(/^\s*("(?:[^"\\]|\\.)*")\s*:/gm)) { const k = propre(JSON.parse(m[1])); if (dejaVu[k]) non.push('écrit deux fois : « ' + k + ' »'); dejaVu[k] = 1; }
  const dites = new Set(cles.filter(k => /<\d/.test(k)).map(k => k.replace(/<\/?\d+\/?>/g, '')));      // la même phrase sans son gras, pour la voix
  for (const k0 of Object.keys(x.mots)) {
    const k = propre(k0), v = x.mots[k0], libre = (P.composes || []).some(c => new RegExp(c).test(k)); if (typeof v !== 'string' || !v.trim() && k.trim()) { non.push('traduction vide : « ' + k + ' »'); continue; }
    if (!libre && !dites.has(k)) for (const m of morceaux(k)) { if (nu(m).length < 2) continue; const seul = nu(m).toLowerCase(); if (!corps.includes(seul) && !seul.split(/(?:[.!?…:,;]| –)\s+|\s+(?=«)/).every(y => corps.includes(nu(y)))) { non.push('orpheline, ce français n’est plus dans le code : « ' + m + ' »' + (m === k ? '' : ' (dans « ' + k + ' »)')); break; } }
    const b = t => (t.match(/<\d+\/?>|<br>/g) || []).sort().join(' '); if (b(k) !== b(v)) non.push('balises différentes : « ' + k + ' » → « ' + v + ' »');
    const a = [...k.matchAll(/\{=?([a-z]\w*)\}/g)].map(m => m[1]), z = [...v.matchAll(/\{([a-z]\d*)[\^_]?(?:\?[^}]*)?\}/g)].map(m => m[1]); for (const y of z) if (!a.includes(y)) non.push('{' + y + '} n’existe pas dans le français : « ' + k + ' »'); for (const y of a) if (!z.includes(y) && !(P.composes || []).length) non.push('{' + y + '} perdu : « ' + k + ' » → « ' + v + ' »');
    const lu = P.citations ? v.replace(/“[^”]*”/g, '“”') : v;      // option « citations » : entre “ ”, c'est du français exprès
    if ((propre(v) === k && francais(k) || / [!?;:](\s|$)|[«»]/.test(lu) || (lu.match(/[A-Za-zÀ-ÿœ]+/g) || []).some(m => /^[a-zà-ÿ]/.test(m) && /[éèêàçùœ]/.test(m))) && !(P.pareil || []).map(propre).includes(k)) non.push('du français reste : « ' + k + ' » → « ' + v + ' »');
  }
  // un mot écrit par la feuille de style (content: "Pesée ") : la page ne le voit pas, il se redit dans l'option « css »
  if (fs.existsSync(path.join(R, n))) for (const f of fs.readdirSync(path.join(R, n))) if (/\.(css|html)$/.test(f)) for (const m of fs.readFileSync(path.join(R, n, f), 'utf8').matchAll(/([^{};]*)\{[^{}]*?\bcontent:\s*"([^"]*[A-Za-zÀ-ÿ]{3,}[^"]*)"/g)) { const t = m[2].replace(/\\[0-9a-f]{1,6} ?/gi, ' '), ou = propre(m[1].replace(/\/\*[^]*?\*\//g, '')); if (/[A-Za-zÀ-ÿ]{3,}/.test(t) && !propre(P.css || '').includes(ou)) non.push('écrit par la feuille de style : « ' + propre(t) + ' » (' + ou + '), à redire dans l’option css'); }
  if (!P.sansManques) {
    const com = n === 'commun' ? [] : Object.keys(lire(l, 'commun').mots), voisins = (P.avec || []).flatMap(m => Object.keys(lire(l, m).mots)), K = cles.concat(com.map(propre), voisins.map(propre)), sac = '\n' + K.map(k => k.replace(/\{[^}]*\}|<[^>]*>/g, '\n')).join('\n').replace(/ *\n */g, '\n').toLowerCase() + '\n', garde = (P.garde || []).map(propre), ignore = (P.ignore || []).map(r => new RegExp(r)), vus = {}, formes = K.filter(k => /\{/.test(k) && !/<\d/.test(k)).map(k => new RegExp('^' + k.replace(/[.*+?^$()|[\]\\]/g, '\\$&').replace(/\{(=?)([a-z])\w*\}/g, (m, e, c) => c === 'n' && !e ? '[\\d ,]+' : '.+') + '$', 'i'));
    const entiers = new Set(sac.split('\n').map(nu)), dedans = (s, vu) => vu ? entiers.has(s) : sac.includes(s);
    for (const { f, t, vu } of tout) { if (!vu && !francais(t) || formes.some(r => r.test(t)) && !/^\{x\}/.test(t) || garde.includes(t) || ignore.some(r => r.test(t))) continue; for (const p of dedans(nu(t).toLowerCase(), vu) ? [] : phrases(t)) { const s = nu(p).toLowerCase(); if (s.length < 2 || !vu && !francais(p) || dedans(s, vu) || garde.includes(propre(p)) || vus[s]) continue; vus[s] = 1; non.push('sans traduction : « ' + p + ' » (' + f + ')'); } }
  }
  return non;
}

/* ---------- un robot dans une autre langue ---------- */
function preparer() {      // chargé par « node -r » avant le robot : chaque page s'ouvre dans la langue, et note ce qui lui manque
  const l = process.env.LANGUE_ROBOT, sortie = process.env.LANGUE_SORTIE; let pw; try { pw = require('playwright'); } catch (e) { pw = require(require('child_process').execSync('npm root -g').toString().trim() + '/playwright'); }
  const lancer = pw.chromium.launch.bind(pw.chromium), vu = {};
  const page = v => { try { if (!localStorage.getItem('joueurs-langue')) localStorage.setItem('joueurs-langue', JSON.stringify({ l: v })); } catch (e) { /* mémoire refusée */ } window.LANGUE_JOURNAL = (s, t) => { try { window.__langueNote(s, t, location.pathname); } catch (e) { /* trop tôt */ } }; };
  const mettre = async c => { await c.exposeBinding('__langueNote', (src, s, t, p) => { const k = p + '|' + s + '|' + t; if (vu[k]) return; vu[k] = 1; fs.appendFileSync(sortie, JSON.stringify([s, t, p]) + '\n'); }).catch(() => {}); await c.addInitScript(page, l); return c; };
  pw.chromium.launch = async function () { const b = await lancer.apply(null, arguments), nc = b.newContext.bind(b); b.newContext = async o => mettre(await nc(o)); b.newPage = async o => { const c = await b.newContext(o); return c.newPage(); }; return b; };
}
function robot(l, commande) {
  const sortie = path.join(require('os').tmpdir(), 'langues-' + process.pid + '-' + Math.random().toString(36).slice(2) + '.txt'); fs.writeFileSync(sortie, '');
  return new Promise(ok => { let dit = ''; const p = spawn('node', ['-r', __filename].concat(commande), { cwd: R, env: Object.assign({}, process.env, { LANGUE_ROBOT: l, LANGUE_SORTIE: sortie }) }); for (const s of [p.stdout, p.stderr]) s.on('data', d => { dit += d; }); p.on('close', code => { const m = {}; fs.readFileSync(sortie, 'utf8').split('\n').filter(Boolean).forEach(x => { const [s, t, q] = JSON.parse(x); (m[t] = m[t] || { s: new Set(), p: new Set() }).s.add(s); m[t].p.add(q); }); fs.unlinkSync(sortie); ok({ code, dit, manques: m }); }); });
}
const montrer = m => Object.keys(m).sort().forEach(t => console.log('  ✗ [' + [...m[t].s].join(', ') + '] « ' + t + ' » (' + [...m[t].p].join(', ') + ')'));

async function principal() {
  const l = option('langue', 'en');
  if (args.includes('--ecrire')) { fs.writeFileSync(path.join(T, 'liste.js'), liste()); console.log('joueurs/textes/liste.js refait.'); return 0; }
  if (mots[0] === 'extraire') { const n = mots[1], a = fs.existsSync(path.join(T, l, n + '.js')) ? lire(l, n) : { mots: {}, plus: {} }, sac = Object.keys(a.mots).concat(n === 'commun' ? [] : Object.keys(lire(l, 'commun').mots)).map(propre).join('\n').toLowerCase(), vus = {}; for (const { f, t } of code(fichiersDe(n, a.plus).concat(mots.slice(2)))) if (francais(t) && !vus[t] && !sac.includes(nu(t).toLowerCase())) { vus[t] = 1; console.log(JSON.stringify(t)); } return 0; }
  if (mots[0] === 'jouer') { const r = await robot(l, args.slice(args.indexOf('jouer') + 1).filter(a => !/^--langue=/.test(a))); process.stdout.write(r.dit); montrer(r.manques); const n = Object.keys(r.manques).length; console.log(n ? n + ' phrase(s) sans traduction (' + l + ').' : 'Tout ce que le robot a vu et entendu est traduit (' + l + ').'); return n || r.code ? 1 : 0; }
  if (mots[0] === 'ecrans') {
    let mal = 0; const jeux = mots.slice(1), t = option('taille', ''), plus = t ? ['--taille=' + t] : [], commande = j => ['outils-jeux/petits-ecrans.js', j].concat(plus);
    for (const j of jeux) for (const lg of option('langue') ? [l] : langues().filter(x => fs.existsSync(path.join(T, x, j + '.js')))) {
      const [e, f] = await Promise.all([robot(lg, commande(j)), robot('fr', commande(j))]), sig = d => d.split('\n').filter(x => /✗|·/.test(x)).map(x => x.trim()), genre = x => x.replace(/«[^»]*»/g, '').replace(/\d+/g, 'N'), deja = sig(f.dit).map(genre), neuf = sig(e.dit).filter(x => !deja.includes(genre(x)));
      montrer(e.manques); neuf.forEach(x => console.log('  ✗ ' + lg + ' : ' + x)); const k = neuf.length + Object.keys(e.manques).length; if (k || !/\S/.test(e.dit)) mal++; console.log(j + ' (' + lg + ') : ' + (k ? k + ' défaut(s)' : 'écrans traduits, rien ne déborde de plus qu’en français'));
    }
    return mal ? 1 : 0;
  }
  let mal = 0, n = 0; const dire = (ou, l) => { if (l.length) { mal += l.length; console.log(ou); l.forEach(x => console.log('  ✗ ' + x)); } };
  if (!fs.existsSync(path.join(T, 'liste.js')) || fs.readFileSync(path.join(T, 'liste.js'), 'utf8') !== liste()) dire('joueurs/textes/liste.js', ['pas à jour : node outils-jeux/langues.js --ecrire']);
  for (const g of option('langue') ? [l] : langues()) for (const f of fichiers(g).filter(f => !mots.length || mots.includes(f))) { n++; dire(g + '/' + f, controler(g, f)); }
  console.log(mal ? mal + ' défaut(s) dans les textes.' : n + ' fichier(s) de textes : rien ne manque, rien n’est orphelin.'); return mal ? 1 : 0;
}
if (process.env.LANGUE_ROBOT && require.main !== module) preparer(); else if (require.main === module) principal().then(c => { process.exitCode = c; }); else module.exports = { controler, langues, fichiers, lire, liste };
