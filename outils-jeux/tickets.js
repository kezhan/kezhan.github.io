#!/usr/bin/env node
// Les tickets, à plusieurs sessions et à plusieurs comptes : qui tient quoi, sans se marcher dessus.
//   node outils-jeux/tickets.js                          ce qui est libre, pris, fini mais pas encore réuni
//   node outils-jeux/tickets.js prendre A8 [--qui="…"] [--touche=jeu-route,joueurs/joueurs.js]
//   node outils-jeux/tickets.js finir A8 "ce qui est fait, et le contrôle qui le prouve"
//   node outils-jeux/tickets.js rendre A8 "où j'en suis"          rend le ticket, à reprendre par une autre session
//   node outils-jeux/tickets.js nouveau M "titre" "ce qui est demandé"
//   node outils-jeux/tickets.js qui jeu-route                     quelles branches pas encore réunies y touchent
//   node outils-jeux/tickets.js ranger                        après une fusion : le sommaire et les renvois suivent les fichiers
//   node outils-jeux/tickets.js verifier                      le sommaire et les fichiers se correspondent
//
// Prendre un ticket, c'est écrire tickets/en_cours/A8.md sur SA branche et la pousser. L'outil lit ensuite toutes les branches
// du dépôt : personne n'a besoin de pousser sur master pour que l'autre compte le voie.
// Une session n'écrit que ses propres fichiers (son ticket, sa prise, sa ligne dans FAIT.md) : deux branches se réunissent sans conflit.
// Une prise ne compte que sur la branche qu'elle nomme : une copie arrivée par une fusion est ignorée.
// Une branche muette depuis 24 h ne tient plus rien. TICKET_SIGNATURE : lignes ajoutées à la fin de chaque commit.
'use strict';
const fs = require('fs'), path = require('path'), { execFileSync } = require('child_process');
const MUET = 24 * 3600e3, REL = 'outils-jeux/tickets', COURS = REL + '/en_cours', SOMMAIRE = 'outils-jeux/A_FAIRE.md';
const NUM = /^[A-Z]{1,2}\d{1,3}$/;
const args = process.argv.slice(2), opts = {}, mots = [];
args.forEach(a => { const m = /^--([a-z]+)(?:=(.*))?$/s.exec(a); if (m) opts[m[1]] = m[2] === undefined ? true : m[2]; else mots.push(a); });

const git = (...a) => execFileSync('git', a, { encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe'], maxBuffer: 1 << 28 }).trimEnd();
const essaie = (...a) => { try { return git(...a); } catch (e) { return null; } };
const lignes = t => (t || '').split('\n').filter(Boolean);
function stop(m) { console.error(m); process.exit(1); }
process.chdir(git('rev-parse', '--show-toplevel'));

function releve() { git('fetch', '-q', '--prune', 'origin', '+refs/heads/*:refs/remotes/origin/*'); }
function branches() {
  return lignes(git('for-each-ref', '--format=%(refname:strip=3)%09%(committerdate:unix)', 'refs/remotes/origin'))
    .map(l => { const [nom, t] = l.split('\t'); return { nom, date: t * 1000 }; }).filter(b => b.nom !== 'HEAD');
}
// Les prises en cours. Chacune n'est vraie que sur la branche qu'elle nomme.
function prises() {
  const out = [];
  for (const b of branches()) for (const f of lignes(essaie('ls-tree', '--name-only', 'origin/' + b.nom, COURS + '/'))) {
    const id = path.basename(f, '.md'); if (!NUM.test(id)) continue;
    const t = git('show', `origin/${b.nom}:${f}`), champ = n => (new RegExp('^' + n + ' : (.*)$', 'm').exec(t) || [])[1];
    if (champ('Branche') !== b.nom) continue;
    out.push({ id, branche: b.nom, qui: champ('Qui'), depuis: champ('Pris le'), touche: (champ('Touche') || '').split(',').map(x => x.trim()).filter(Boolean), reprend: champ('Reprend'), muette: Date.now() - b.date > MUET, vu: b.date });
  }
  return out.filter(p => !out.some(q => q !== p && q.id === p.id && q.reprend === p.branche));
}
// Finis (D) ou créés (A) sur une branche, pas encore réunis dans master.
function change(sorte) {
  const out = {};
  for (const b of branches()) if (b.nom !== 'master') for (const f of lignes(essaie('diff', '--no-renames', '--name-only', '--diff-filter=' + sorte, `origin/master...origin/${b.nom}`, '--', REL + '/'))) {
    const id = path.basename(f, '.md'); if (path.dirname(f) === REL && NUM.test(id) && (essaie('cat-file', '-e', 'origin/master:' + f) !== null) === (sorte === 'D') && !out[id]) out[id] = b.nom;
  }
  return out;
}
function tousLesNumeros() {
  const s = new Set();
  for (const b of branches()) lignes(essaie('ls-tree', '--name-only', 'origin/' + b.nom, REL + '/')).forEach(f => s.add(path.basename(f, '.md')));
  lignes(git('grep', '-ohE', '\\b[A-Z]{1,2}[0-9]{1,3}\\b', '--', REL, SOMMAIRE)).forEach(x => s.add(x));   // un ticket fini garde son numéro
  fs.readdirSync(REL).forEach(f => s.add(path.basename(f, '.md')));
  return s;
}
const finis = () => change('D'), nouveaux = () => change('A');
const entete = t => (/^# [A-Z]+\d+\s*[.—–-]?\s*(.*)$/m.exec(t || '') || [])[1] || '';
const numeros = () => fs.readdirSync(REL).filter(x => x.endsWith('.md')).map(x => path.basename(x, '.md')).filter(x => NUM.test(x));
// Les titres : l'ordre du sommaire d'abord, puis les tickets qui n'y sont pas encore.
function titres() { const o = sommaire(), k = numeros(), t = {}; Object.keys(o).filter(x => k.includes(x)).forEach(x => t[x] = o[x]); k.filter(x => !o[x]).forEach(x => t[x] = entete(fs.readFileSync(`${REL}/${x}.md`, 'utf8'))); return t; }
function sommaire() { const o = {}; for (const m of fs.readFileSync(SOMMAIRE, 'utf8').matchAll(/^- \[([A-Z]+\d+)\]\([^)]*\) (.*)$/gm)) o[m[1]] = m[2]; return o; }

function maBranche() {
  const amont = essaie('rev-parse', '--abbrev-ref', '@{u}'), b = opts.branche || (amont && amont !== 'origin/master' ? amont.replace(/^origin\//, '') : git('rev-parse', '--abbrev-ref', 'HEAD'));
  if (b === 'master' || b === 'HEAD') stop('Travaille sur une branche à toi (git switch -c claude/mon-sujet origin/master), ou donne --branche=claude/…');
  return b;
}
function pousse(message, fichiers) {
  git('add', '-A', '--', ...fichiers);
  git('commit', '-q', '-m', message + (process.env.TICKET_SIGNATURE ? '\n\n' + process.env.TICKET_SIGNATURE : ''), '--', ...fichiers);
  const b = maBranche();
  try { git('push', '-q', 'origin', 'HEAD:refs/heads/' + b); } catch (e) { stop('Écrit et commité ici, mais PAS poussé : personne ne le voit encore.\n' + e.stderr); }
}
const chevauche = (a, b) => a.some(x => b.some(y => x === y || x.startsWith(y.replace(/\/?$/, '/')) || y.startsWith(x.replace(/\/?$/, '/'))));
const age = t => { const h = Math.round((Date.now() - t) / 3600e3); return h < 1 ? 'il y a moins d’une heure' : h < 48 ? `il y a ${h} h` : `il y a ${Math.round(h / 24)} jours`; };
function fiche(id) { if (!NUM.test(id || '')) stop('Donne le numéro d’un ticket : A8, K17…'); return `${REL}/${id}.md`; }

function liste() {
  releve(); const P = prises(), F = finis(), N = nouveaux(), T = titres(), pris = P.filter(p => !p.muette);
  console.log(`PRIS (${pris.length})`); pris.forEach(p => console.log(`  ${p.id.padEnd(4)} ${T[p.id] || ''}\n       ${p.qui ? p.qui + ', ' : ''}${p.branche}, dernier envoi ${age(p.vu)}${p.touche.length ? ', touche ' + p.touche.join(' ') : ''}`));
  Object.keys(N).forEach(id => { if (!T[id]) T[id] = entete(essaie('show', `origin/${N[id]}:${REL}/${id}.md`)) + ` (écrit sur ${N[id]})`; });
  const muets = P.filter(p => p.muette); if (muets.length) { console.log(`\nMUETS depuis plus de 24 h, à reprendre (${muets.length})`); muets.forEach(p => console.log(`  ${p.id.padEnd(4)} ${T[p.id] || ''} (${p.branche}, ${age(p.vu)})`)); }
  const f = Object.keys(F); if (f.length) { console.log(`\nFINIS, à réunir dans master (${f.length})`); f.forEach(id => console.log(`  ${id.padEnd(4)} ${T[id] || ''} (${F[id]})`)); }
  const libres = Object.keys(T).filter(id => !F[id] && !pris.some(p => p.id === id)); console.log(`\nLIBRES (${libres.length}), dans l’ordre`); libres.forEach(id => console.log(`  ${id.padEnd(4)} ${T[id]}`));
}
function pause(ms) { Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms); }
function prendre(id) {
  const f = fiche(id), b = maBranche(), touche = (opts.touche || '').split(',').map(x => x.trim()).filter(Boolean), c = `${COURS}/${id}.md`;
  for (let tour = 1; tour <= 4; tour++) {
    releve(); if (!fs.existsSync(f)) { const n = nouveaux()[id]; if (n) fs.writeFileSync(f, git('show', `origin/${n}:${f}`) + '\n'); }
    if (!fs.existsSync(f)) stop(`${id} n’existe pas ici. Mets ta branche à jour : git merge origin/master`);
    const P = prises(), autre = P.find(p => p.id === id && p.branche !== b && !p.muette), muet = P.find(p => p.id === id && p.branche !== b && p.muette), F = finis();
    if (autre) stop(`${id} est déjà pris par ${autre.qui || autre.branche} (${autre.branche}, ${age(autre.vu)}). Prends-en un autre.`);
    if (F[id] && F[id] !== b) stop(`${id} est déjà fini sur ${F[id]}, à réunir.`);
    if (P.some(p => p.id === id && p.branche === b)) return console.log(`${id} est déjà à toi.`);
    P.filter(p => !p.muette && p.branche !== b && chevauche(p.touche, touche)).forEach(p => console.log(`Attention : ${p.id} (${p.branche}) touche aussi ${p.touche.join(' ')}. Entendez-vous, ou prends un autre ticket.`));
    fs.mkdirSync(COURS, { recursive: true });
    fs.writeFileSync(c, `# ${id} en cours\n\nBranche : ${b}\n${opts.qui ? 'Qui : ' + opts.qui + '\n' : ''}Pris le : ${new Date().toISOString().slice(0, 16)}Z\n${touche.length ? 'Touche : ' + touche.join(', ') + '\n' : ''}${muet ? 'Reprend : ' + muet.branche + '\n' : ''}`);
    pousse(`Prise du ticket ${id}`, [c, f]);
    releve(); const rival = prises().find(p => p.id === id && p.branche !== b && !p.muette);
    if (!rival) return console.log(`${id} est à toi, et tout le monde le voit. ${muet ? 'Une autre session l’avait commencé sur ' + muet.branche + ' : regarde d’abord ce qu’elle a fait. ' : ''}Lis ${f}.`);
    // Deux prises en même temps : les deux se retirent, puis réessaient après une attente au hasard. Jamais deux sessions sur le même ticket.
    fs.unlinkSync(c); pousse(`Ticket ${id} : retiré, pris en même temps par ${rival.branche}`, [c]); pause(1000 + Math.random() * 7000);
  }
  stop(`${id} est très demandé : prends-en un autre.`);
}
function lache(id) {
  fiche(id); const c = `${COURS}/${id}.md`, b = maBranche();
  if (!fs.existsSync(c) || !fs.readFileSync(c, 'utf8').includes(`Branche : ${b}\n`)) stop(`${id} n’est pas pris par cette branche.`);
  fs.unlinkSync(c); return c;
}
function finir(id, texte) {
  if (!texte) stop('Dis en une phrase ce qui est fait, et le contrôle qui le prouve.');
  const reste = lignes(git('status', '--porcelain')); if (reste.length) stop(`Pas encore fini : ${reste.length} fichier(s) ne sont pas enregistrés. Commite d’abord ton travail.\n` + reste.slice(0, 8).join('\n'));
  const f = fiche(id), c = lache(id), titre = (titres()[id] || '').replace(/[ .]+$/, ''), F = REL + '/FAIT.md'; if (fs.existsSync(f)) fs.unlinkSync(f);
  fs.writeFileSync(F, fs.readFileSync(F, 'utf8').replace(/\n*$/, '\n') + `- ${new Date().toLocaleDateString('fr-FR', { timeZone: 'Europe/Luxembourg' })} — ${id}. ${titre}. ${texte}\n`);
  pousse(`Ticket ${id} fini : ${titre}`, [f, c, F]); console.log(`${id} est fini sur ${maBranche()}. Il reste à le réunir dans master.`);
}
function rendre(id, texte) {
  if (!texte) stop('Écris où tu en es, pour la session qui reprendra.'); const f = fiche(id), c = lache(id);
  fs.appendFileSync(f, `\n${new Date().toISOString().slice(0, 10)}, branche ${maBranche()} : ${texte}\n`); pousse(`Ticket ${id} rendu`, [f, c]); console.log(`${id} est de nouveau libre.`);
}
function nouveau(lettre, titre, demande) {
  if (!/^[A-Z]{1,2}$/.test(lettre || '') || !titre) stop('nouveau LETTRE "titre" "ce qui est demandé"'); releve();
  const s = tousLesNumeros(); let n = 1; for (const x of s) { const m = new RegExp('^' + lettre + '(\\d+)$').exec(x); if (m) n = Math.max(n, +m[1] + 1); }
  const id = lettre + n; fs.writeFileSync(`${REL}/${id}.md`, `# ${id}. ${titre}\n\n${demande || ''}\n\n## Où j’en suis\nPas commencé.\n`);
  pousse(`Ticket ${id} : ${titre}`, [`${REL}/${id}.md`]); console.log(`${id} est créé.`);
}
function qui(chemin) {
  if (!chemin) stop('qui <dossier ou fichier>'); releve(); let n = 0; const vus = new Set();
  prises().filter(p => !p.muette && chevauche(p.touche, [chemin])).forEach(p => { n++; console.log(`pris : ${p.id} sur ${p.branche} (${age(p.vu)})`); });
  for (const b of branches().sort((x, y) => y.date - x.date)) { if (b.nom === 'master') continue;
    const d = lignes(essaie('log', '--no-merges', '--format=%h %s', `origin/master..origin/${b.nom}`, '--', chemin)); if (d.some(x => !vus.has(x))) { d.forEach(x => vus.add(x)); n++; console.log(`${b.nom} (${age(b.date)}) : ${d.length} envoi(s) pas encore réunis\n    ${d[0]}`); } }
  if (!n) console.log(`Personne ne touche à ${chemin} hors de master.`);
}
const RENVOI = /\]\(((?:tickets\/)?)([A-Z]+\d+)\.md\)/g;
function ranger() {
  const k = numeros(), o = sommaire(), T = '## Nouveaux, à ranger\n'; let t = fs.readFileSync(SOMMAIRE, 'utf8').split('\n').filter(l => { const m = /^- \[([A-Z]+\d+)\]\(/.exec(l); return !m || k.includes(m[1]); }).join('\n');
  const neufs = k.filter(x => !o[x]).map(x => `- [${x}](tickets/${x}.md) ${entete(fs.readFileSync(`${REL}/${x}.md`, 'utf8'))}\n`).join('');
  if (neufs) t = t.includes(T) ? t.replace(T, () => T + neufs) : t.replace(/\n*$/, '\n') + '\n' + T + neufs;
  fs.writeFileSync(SOMMAIRE, t);
  for (const x of fs.readdirSync(REL).filter(y => y.endsWith('.md'))) { const p = `${REL}/${x}`, a = fs.readFileSync(p, 'utf8'), n = a.replace(RENVOI, (m, d, id) => k.includes(id) ? m : `](${d}FAIT.md)`); if (n !== a) fs.writeFileSync(p, n); }
  verifier();
}
function verifier() {
  const k = numeros(), o = sommaire(), e = [];
  k.forEach(x => { if (!o[x]) e.push(`${x} n’est pas dans ${SOMMAIRE}`); }); Object.keys(o).forEach(x => { if (!k.includes(x)) e.push(`${x} est au sommaire, mais n’a plus de fichier`); });
  for (const x of fs.readdirSync(REL).filter(y => y.endsWith('.md'))) for (const m of fs.readFileSync(`${REL}/${x}`, 'utf8').matchAll(RENVOI)) if (!k.includes(m[2])) e.push(`${x} renvoie à ${m[2]}, qui n’a plus de fichier`);
  if (e.length) stop(e.join('\n') + '\nPour corriger : node outils-jeux/tickets.js ranger'); console.log(`${k.length} tickets, sommaire et renvois justes.`);
}
const [cmd, a, b, c] = mots;
({ undefined: liste, liste, prendre: () => prendre(a), finir: () => finir(a, b), rendre: () => rendre(a, b), nouveau: () => nouveau(a, b, c), qui: () => qui(a), ranger, verifier }[cmd] || (() => stop('Commandes : liste, prendre, finir, rendre, nouveau, qui, ranger, verifier')))();
