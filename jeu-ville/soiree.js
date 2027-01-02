/* An evening at the theatre or at the cinema (ticket GR44), from the programme to the applause. Nothing here is a quiz: each sum is what one needs to go on.
 *   the programme: three shows, when each begins and how long it lasts ; somebody comes to fetch you, so you set the hour at which it ends
 *   the plan of the hall: a row (a letter) and a number are coordinates ; a touch on a seat shows, in 3D, what one really sees from it (salle-spectacle.js)
 *   the till: the bill of the seats, paid with coins (vie.js) ; the ticket, which says where and when
 *   the hall: one walks in and finds one's own seat by reading the ticket ; a wrong seat says how far the right one is
 *   the show: the lights go down, the artists do a short turn, one does it again with them, one claps, and the game of the site behind the show is offered
 * The hour can be brought forward with one touch ; being late or early costs nothing. Shows, times and prices are made up, and the game says so.
 * soiree(o) with the words of jeu.js: $, Son, carte, bouton, fermer, gagner, niveau, tr, garde, payer, rendu, heureLa, heure, piece, dedans, journal, garder, jeu, jouer, sortir, cacher, dire
 *   .proposer(genre) → what the guide of the place offers ; .etat() for the robots */
import { RANGS, PAR_RANG, TEINTES, auditorium, genee } from './salle-spectacle.js?v=1';
import { dit, chiffre } from './monnaie.js?v=1';
import { addition as feuille } from './tablee.js?v=1';
const { floor, round, abs, min, max, PI, sin, cos } = Math, NS = 'http://www.w3.org/2000/svg';
const el = (n, a, p, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t !== undefined) e.textContent = t; if (p) p.appendChild(e); return e; };
const T = (t, v) => { for (const k in v) t = t.replace('{' + k + '}', v[k]); return t; };

export const SPECTACLES = {
  theatre: [
    { id: 'danse', titre: 'Trois pas sous la lune', genre: 'Danse', jeu: 'jeu-danse', mots: ['Sauter', 'Tourner', 'Saluer'], ensemble: true, quoi: 'Les danseurs montrent leurs pas. Regarde bien l’ordre : après, c’est toi qui les fais danser.', apres: 'Les danseurs ont dansé tes pas, dans ton ordre. Tu viens de faire une petite chorégraphie.' },
    { id: 'concert', titre: 'Le petit concert du soir', genre: 'Concert', jeu: 'jeu-grandes-musiques', mots: ['Do', 'Mi', 'Sol'], notes: [262, 330, 392], quoi: 'Chaque musicien joue sa note. Écoute bien l’air : après, le chef te prête sa baguette.', apres: 'Tu as fait rejouer l’air, note après note. C’est le travail du chef : dire à chacun quand jouer.' },
    { id: 'piece', titre: 'Le loup, la chèvre et le chou', genre: 'Théâtre', jeu: 'jeu-scene', mots: ['Le loup', 'La chèvre', 'Le chou'], quoi: 'Regarde qui entre en scène, et dans quel ordre. Après, les acteurs ont le trac : c’est toi qui leur fais signe.', apres: 'Chacun est entré au bon moment, grâce à toi. Au théâtre, quelqu’un fait ce travail dans l’ombre, à chaque représentation.' }],
  cinema: [
    { id: 'film', titre: 'La pluie, le cheval et la porte', genre: 'Film muet', jeu: 'jeu-films', mots: ['La pluie', 'Le cheval', 'La porte'], bruits: ['pas', 'tape', 'porte'], quoi: 'Ce film n’a pas de son : c’est la salle qui fait les bruits. Regarde d’abord les images, et leur ordre.', apres: 'Le film avait ses images, tu lui as donné ses bruits. Au cinéma, c’est un vrai métier : on fabrique les bruits après, un par un.' },
    { id: 'film2', titre: 'Le cheval sous la pluie', genre: 'Film muet', jeu: 'jeu-studio', mots: ['La pluie', 'Le cheval', 'La porte'], bruits: ['pas', 'tape', 'porte'], quoi: 'Ce film n’a pas de son : c’est la salle qui fait les bruits. Regarde d’abord les images, et leur ordre.', apres: 'Le film avait ses images, tu lui as donné ses bruits. Au cinéma, c’est un vrai métier : on fabrique les bruits après, un par un.' },
    { id: 'film3', titre: 'La porte qui grinçait', genre: 'Film muet', jeu: 'jeu-coulisses', mots: ['La pluie', 'Le cheval', 'La porte'], bruits: ['pas', 'tape', 'porte'], quoi: 'Ce film n’a pas de son : c’est la salle qui fait les bruits. Regarde d’abord les images, et leur ordre.', apres: 'Le film avait ses images, tu lui as donné ses bruits. Au cinéma, c’est un vrai métier : on fabrique les bruits après, un par un.' }]
};
// by level (0: does not read yet, 1, 2 and more): when the three shows begin, how long they last in minutes ([first part, interval, second part] for a show in two parts), the price of a seat in cents for rows A-B, C-D, E-F
export const HEURES = [[11, 15, 17], [14.5, 17, 19.5], [14 + 10 / 60, 17.75, 20 + 20 / 60]], DUREES = [[60, 60, 60], [45, 75, 90], [100, [70, 20, 50], 55]], CINE = [[60, 60, 60], [45, 75, 90], [100, 125, 55]], PRIX = [[300, 300, 300], [1000, 800, 600], [1600, 1200, 900]], REMISE = 200, GROUPE = [1, 2, 3];
export const dureeDe = (B, n, i) => (B === 'cinema' ? CINE : DUREES)[n][i];
export const duree = d => Array.isArray(d) ? d.reduce((a, b) => a + b, 0) : d;
export const ecritH = h => { const m = ((round(h * 60) % 1440) + 1440) % 1440; return floor(m / 60) + ' h' + (m % 60 ? ' ' + ('0' + m % 60).slice(-2) : ''); };
export const ecritD = d => d < 60 ? d + ' min' : floor(d / 60) + ' h' + (d % 60 ? ' ' + ('0' + d % 60).slice(-2) + ' min' : '');
// the seats already taken, the same ones each time for a show: always somebody tall with a hat in B 4 ; the seat behind him and those behind the pillars stay free, to be tried
export function prises(graine) { const P = new Set(); let a = 7 + graine * 31; for (let c = 0; c < RANGS.length * PAR_RANG; c++) { a = (a * 73 + 19) % 997; const r = floor(c / PAR_RANG), k = c % PAR_RANG; if (a % 100 < 34 && !(r === 2 && k === 3) && !genee(r, k)) P.add(c); } P.add(PAR_RANG + 3); [2, 3, 4].forEach(r => { P.delete(r * PAR_RANG + 4); P.delete(r * PAR_RANG + 5); P.delete(r * PAR_RANG + 6); }); return P; }
export const CHAPEAU = PAR_RANG + 3;
export const prixDe = (lv, r, k) => PRIX[lv][floor(r / 2)] - (lv && genee(r, k) ? REMISE : 0);

const STYLE = '.note.programme, .note.billet, .note.horaire, .note.planSalle, .note.vueSalle { opacity: 1; }'
  + ' .note.programme { display: grid; gap: 10px; margin: 6px 0; } .programme button { display: grid; grid-template-columns: auto 1fr; gap: 2px 14px; align-items: center; text-align: left; padding: 10px 14px; min-height: 64px; border: 3px solid #2b2440; border-radius: 18px; background: #fffaf0; color: #2b2440; font: inherit; cursor: pointer; } .programme button svg { grid-row: 1 / span 2; width: 58px; height: 58px; } .programme b { font-size: 19px; line-height: 1.15; } .programme span { font-size: 16px; font-weight: 700; color: #4b5878; } .programme em { font-style: normal; color: #9c1f3a; font-weight: 800; }'
  + ' .note.horaire { display: grid; gap: 8px; justify-items: center; margin: 6px 0; } .horaire svg { width: 100%; max-width: 460px; } .horaire .regle { display: flex; gap: 8px; align-items: center; justify-content: center; flex-wrap: wrap; } .horaire .regle button { min-width: 52px; min-height: 52px; border: 3px solid #2b2440; border-radius: 16px; background: #fff; font-family: inherit; font-weight: 800; font-size: 26px; line-height: 1; color: #2b2440; cursor: pointer; } .horaire .regle b { min-width: 116px; text-align: center; font-size: 30px; font-variant-numeric: tabular-nums; } .horaire p { margin: 0; font-weight: 700; color: #4b5878; text-align: center; }'
  + ' @media (min-width: 900px) { #carte:has(.soireeChoix) { width: min(980px, 94vw); max-width: none; } }'
  + ' .soireeChoix { display: flex; gap: 12px; flex-wrap: wrap; align-items: flex-start; justify-content: center; margin: 6px 0; opacity: 1; } .soireeChoix > * { flex: 1 1 300px; min-width: 0; max-width: 480px; }'
  + ' .vueSalle { margin: 0; } .vueSalle canvas { display: block; width: 100%; aspect-ratio: 16 / 9; border-radius: 14px; border: 3px solid #2b2440; background: #1a1420; } .vueSalle figcaption { margin-top: 4px; font-weight: 700; font-size: 16px; color: #2b2440; text-align: center; min-height: 2.5em; }'
  + ' .planSalle svg { display: block; width: 100%; -webkit-user-select: none; user-select: none; touch-action: manipulation; } .planSalle .siege { cursor: pointer; } .planSalle .siege rect { stroke: #2b2440; stroke-width: 2; } .planSalle .siege text { font-size: 15px; font-weight: 800; fill: #2b2440; text-anchor: middle; pointer-events: none; } .planSalle .siege.pris { cursor: default; } .planSalle .siege.pris rect { fill: #d6d2cc; stroke: #9a948c; } .planSalle .siege.choisi rect { stroke-width: 4.5; stroke: #1d2340; fill: #ffe08a; } .planSalle .siege:focus-visible rect { stroke: #3f78cf; stroke-width: 4.5; } .planSalle .lettre { font-size: 17px; font-weight: 800; fill: #fff; text-anchor: middle; } .planSalle .scene { font-size: 13px; font-weight: 800; fill: #fff; text-anchor: middle; letter-spacing: 2px; } .planSalle p { margin: 4px 0 0; font-size: 15px; font-weight: 700; color: #4b5878; display: flex; gap: 4px 12px; flex-wrap: wrap; justify-content: center; } .planSalle p i { font-style: normal; display: inline-flex; gap: 5px; align-items: center; } .planSalle p i::before { content: ""; width: 15px; height: 15px; border-radius: 4px; border: 2px solid #2b2440; background: var(--c); }'
  + ' .note.billet { position: relative; display: grid; grid-template-columns: 1fr auto; gap: 2px 14px; margin: 8px auto; width: 100%; box-sizing: border-box; max-width: 420px; padding: 12px 18px 12px 24px; border-radius: 12px; background: #fff6dc; border: 3px solid #2b2440; border-left: 12px dashed #9c1f3a; color: #2b2440; text-align: left; } .billet b { grid-column: 1 / -1; font-size: 19px; line-height: 1.15; } .billet span { font-size: 16px; font-weight: 700; white-space: nowrap; } .billet .ou { grid-column: 1 / -1; display: flex; gap: 10px; align-items: center; flex-wrap: wrap; font-size: 18px; font-weight: 800; } .billet .ou i { font-style: normal; display: inline-grid; place-items: center; min-width: 40px; height: 40px; padding: 0 6px; border-radius: 10px; color: #fff; font-size: 24px; background: var(--c); } .billet .ou u { text-decoration: none; display: inline-grid; place-items: center; min-width: 40px; height: 40px; border-radius: 50%; border: 3px solid #2b2440; background: #fffaf0; font-size: 24px; } .billet small { grid-column: 1 / -1; font-size: 14px; font-weight: 600; color: #4b5878; }'
  + ' #choix.echo { display: flex; gap: 10px; flex-wrap: wrap; justify-content: center; } #choix.echo button { flex: 1 1 96px; min-height: 64px; border-radius: 18px; border: 3px solid #2b2440; font-weight: 800; font-size: 18px; color: #2b2440; background: var(--c, #fffaf0); } #choix.echo button.la { outline: 5px solid #1d2340; outline-offset: 2px; transform: scale(1.06); } #choix.echo button:disabled { opacity: .55; }'
  + ' @media (max-width: 520px) { .programme b { font-size: 17px; } .billet b { font-size: 17px; } .vueSalle figcaption { font-size: 15px; } }';
function style() { if (document.getElementById('styleSoiree')) return; const s = document.createElement('style'); s.id = 'styleSoiree'; s.textContent = STYLE; document.head.appendChild(s); }
// a clock with its two hands, for those who do not read the hour in figures yet
function cadran(h, p) { const s = el('svg', { viewBox: '-32 -32 64 64', 'aria-hidden': 'true' }, p), m = round(h * 60) % 720, a = m % 60 / 60 * 2 * PI, b = m / 720 * 2 * PI; el('circle', { r: 29, fill: '#fff', stroke: '#2b2440', 'stroke-width': 3 }, s); for (let i = 0; i < 12; i++) el('circle', { cx: (sin(i * PI / 6) * 23).toFixed(1), cy: (-cos(i * PI / 6) * 23).toFixed(1), r: i % 3 ? 1.2 : 2.2, fill: '#2b2440' }, s); el('line', { x2: (sin(a) * 21).toFixed(1), y2: (-cos(a) * 21).toFixed(1), stroke: '#3f78cf', 'stroke-width': 2.6, 'stroke-linecap': 'round' }, s); el('line', { x2: (sin(b) * 14).toFixed(1), y2: (-cos(b) * 14).toFixed(1), stroke: '#e2543b', 'stroke-width': 4.4, 'stroke-linecap': 'round' }, s); el('circle', { r: 2.6, fill: '#2b2440' }, s); return s; }

export function soiree(o) {
  const { $, Son, carte, bouton, fermer, gagner, niveau, tr } = o, M = () => o.journal(), lv = () => min(2, niveau()), dire = t => o.dire(t, 6500);
  let apercu = null, salle = null, etape = null, ordre = null;
  const oublier = () => { if (apercu) { apercu.fermer(); apercu = null; } };
  const nomSiege = (r, k) => T(lv() ? 'rangée {=r}, place {n}' : 'rang {=r}, place {n}', { '=r': RANGS[r], n: k + 1 });
  const billetIci = B => { const b = M().billet, d = o.dedans(); return b && d && b.g === B && b.lieu === d.id && b.ville === M().ville ? b : null; };
  const spectacle = b => SPECTACLES[b.g][b.s], fin = b => b.h + duree(b.d) / 60;
  // how far the hour of the game is from the beginning: before (hours to wait), or after (minutes gone)
  const ecart = b => { const e = ((o.heureLa() - b.h) % 24 + 24) % 24; return e > 12 ? { avant: 24 - e } : { apres: e * 60 }; };

  // ---------- the ticket, as a small sheet of paper
  function papier(b) { style(); const sp = spectacle(b), d = document.createElement('div'), t = document.createElement('b'), h = document.createElement('span'), p = document.createElement('span'), ou = document.createElement('span'), i = document.createElement('i'), u = document.createElement('u'); d.className = 'note billet'; t.textContent = sp.titre; h.textContent = ecritH(b.h); p.textContent = dit(b.prix); p.setAttribute('translate', 'no'); ou.className = 'ou'; i.textContent = RANGS[b.r]; i.style.setProperty('--c', TEINTES[b.r]); i.setAttribute('translate', 'no'); u.textContent = b.k + 1; u.setAttribute('translate', 'no');
    const a = document.createElement('span'), c = document.createElement('span'); a.textContent = lv() ? 'Rangée' : 'Rang'; c.textContent = 'Place'; ou.append(a, i, c, u); d.append(t, h, p, ou); if (b.amis && b.amis.length) { const s = document.createElement('small'); s.textContent = T(b.amis.length > 1 ? 'Avec toi : {=a} et {=b}.' : 'Avec toi : {=a}.', { '=a': RANGS[b.amis[0][0]] + ' ' + (b.amis[0][1] + 1), '=b': b.amis[1] ? RANGS[b.amis[1][0]] + ' ' + (b.amis[1][1] + 1) : '' }); d.appendChild(s); } return d; }

  // ---------- the programme
  function programme(B) {
    style(); const n = lv(), L = SPECTACLES[B], maintenant = o.heureLa();
    carte({ nom: B === 'cinema' ? 'Les séances' : 'Le programme', texte: n ? T('Il est {h}. Quel spectacle te fait envie ? Lis quand il commence, et combien de temps il dure.', { h: ecritH(round(maintenant * 12) / 12) }) : 'Quel spectacle te fait envie ? Touche-le. La petite aiguille rouge montre l’heure où il commence.' });
    const d = document.createElement('div'); d.className = 'note programme'; L.forEach((sp, i) => { const b = document.createElement('button'), t = document.createElement('b'), s = document.createElement('span'), e = document.createElement('em'); b.type = 'button'; b.dataset.s = i; cadran(HEURES[n][i], b); t.textContent = sp.titre; e.textContent = tr(ecritH(HEURES[n][i])); s.setAttribute('translate', 'no'); s.append(e, ' · ', tr(sp.genre), n ? ' · ' + ecritD(duree(dureeDe(B, n, i))) : '');      /* put together here, in the language of the page */ b.append(t, s); b.onclick = () => (n ? finir : plan)(B, i); d.appendChild(b); }); $('texte').after(d);
    const v = document.createElement('p'); v.className = 'note vrai'; v.textContent = 'Ces spectacles, ces heures et ces prix sont inventés. Dans une vraie salle, le programme est affiché à l’entrée.'; $('carte').appendChild(v);
    bouton($('suite'), 'Plus tard', () => o.retour(), true);
  }

  // ---------- when does it end ? Somebody comes to fetch you: one sets the hour, and the ribbon shows how long that makes
  function finir(B, i) {
    const n = lv(), sp = SPECTACLES[B][i], h0 = HEURES[n][i], D = dureeDe(B, n, i), d = duree(D), pas = n > 1 ? 5 : 15, m0 = round(h0 * 60); let m = m0 + (n > 1 ? 60 : 30), rates = 0;
    carte({ nom: sp.titre, texte: T(Array.isArray(D) ? 'Il commence à {h}. Il a deux parties : {=a}, un entracte de {=b}, puis {=c}. On vient te chercher à la sortie : règle l’heure de la fin.' : 'Il commence à {h} et dure {=a}. On vient te chercher à la sortie : règle l’heure de la fin.', { h: ecritH(h0), '=a': ecritD(Array.isArray(D) ? D[0] : D), '=b': Array.isArray(D) ? ecritD(D[1]) : '', '=c': Array.isArray(D) ? ecritD(D[2]) : '' }) });
    const w = document.createElement('div'), reg = document.createElement('div'), moins = document.createElement('button'), plus = document.createElement('button'), aff = document.createElement('b'), mot = document.createElement('p'); w.className = 'note horaire';
    // the ribbon: three hours from the hour before the beginning, a mark every quarter, the show in colour from its beginning to the hour one has set
    const a0 = floor(m0 / 60) * 60, LONG = max(180, Math.ceil((m0 + d + 30 - a0) / 60) * 60), X = t => 14 + (t - a0) / LONG * 432, svg = el('svg', { viewBox: '0 0 460 74', role: 'img', 'aria-label': 'Le ruban du temps' }, w); el('rect', { x: 14, y: 26, width: 432, height: 20, rx: 6, fill: '#f3ead6', stroke: '#2b2440', 'stroke-width': 2 }, svg); const bloc = el('rect', { y: 26, height: 20, rx: 4, fill: '#e2543b', opacity: .85 }, svg);
    for (let t = 0; t <= LONG; t += 15) { el('line', { x1: X(a0 + t), x2: X(a0 + t), y1: t % 60 ? 40 : 26, y2: 46, stroke: '#2b2440', 'stroke-width': t % 60 ? 1.5 : 2.5 }, svg); if (t % 60 === 0) { const q = el('text', { x: X(a0 + t), y: 66, 'text-anchor': 'middle', 'font-size': 15, 'font-weight': 800, fill: '#2b2440' }, svg, ecritH((a0 + t) / 60)); q.setAttribute('translate', 'no'); } }
    el('path', { d: `M${X(m0)} 24l-7 -12h14z`, fill: '#2b2440' }, svg); const bout = el('path', { fill: '#9c1f3a' }, svg);
    const montre = () => { m = max(m0 + pas, min(a0 + LONG, m)); aff.textContent = ecritH(m / 60); bloc.setAttribute('x', X(m0)); bloc.setAttribute('width', X(m) - X(m0)); bout.setAttribute('d', `M${X(m)} 24l-7 -12h14z`); mot.textContent = n < 2 || rates ? T('De {h} à {h2}, cela fait {=a}.', { h: ecritH(h0), h2: ecritH(m / 60), '=a': ecritD(m - m0) }) : ''; };
    [[moins, '−', -pas, 'Plus tôt'], [plus, '+', pas, 'Plus tard']].forEach(([b, t, k, nom]) => { b.type = 'button'; b.textContent = t; b.setAttribute('aria-label', nom); b.dataset.pas = k > 0 ? 'plus' : 'moins'; b.setAttribute('translate', 'no'); b.onclick = () => { m += k; Son.bruit('tic'); montre(); }; });
    reg.className = 'regle'; aff.setAttribute('translate', 'no'); reg.append(moins, aff, plus); if (n > 1) { const h = document.createElement('button'), g = document.createElement('button'); [[h, '+ 1 h', 60], [g, '− 1 h', -60]].forEach(([b, t, k]) => { b.type = 'button'; b.textContent = t; b.setAttribute('translate', 'no'); b.style.fontSize = '18px'; b.style.minHeight = '44px'; b.style.padding = '0 14px'; b.onclick = () => { m += k; Son.bruit('tic'); montre(); }; }); const r2 = document.createElement('div'); r2.className = 'regle'; r2.append(g, h); w.append(reg, r2, mot); } else w.append(reg, mot); $('texte').after(w); montre();
    bouton($('suite'), 'C’est l’heure de la fin', () => {
      if (m === m0 + d) { Son.bruit('juste'); if (rates < 2) gagner('soiree-fin-' + n, n); return plan(B, i); }
      rates++; Son.bruit('non'); const e = m0 + d - m; montre();
      if (rates > 1) { m = m0 + d; montre(); $('texte').textContent = Array.isArray(D) ? T('Comptons ensemble : {=a}, plus {=b}, plus {=c}, cela fait {=d}. Le ruban le montre : il finit à {h}.', { '=a': ecritD(D[0]), '=b': ecritD(D[1]), '=c': ecritD(D[2]), '=d': ecritD(d), h: ecritH((m0 + d) / 60) }) : T('Comptons ensemble : on avance de {=a} sur le ruban, depuis {h}. Il finit à {h2}.', { '=a': ecritD(d), h: ecritH(h0), h2: ecritH((m0 + d) / 60) }); return; }
      $('texte').textContent = T(e > 0 ? 'Pas encore : à cette heure-là, le spectacle n’est pas fini. Il dure {=a} : il manque {=b}.' : 'Trop tard : on t’attendrait dehors. Il dure {=a} : il y a {=b} en trop.', { '=a': ecritD(d), '=b': ecritD(abs(e)) });
    });
    bouton($('suite'), 'Un autre spectacle', () => programme(B), true);
  }

  // ---------- the plan of the hall, and what one sees from each seat
  function plan(B, i) {
    style(); const n = lv(), sp = SPECTACLES[B][i], N = GROUPE[n], P = prises(i + (B === 'cinema' ? 3 : 0)), sel = []; let prevenu = false;
    oublier(); apercu = auditorium({ genre: B, spectacle: sp.id, prises: P, chapeau: CHAPEAU, ensemble: sp.ensemble, tr }); apercu.rideau(1, true); if (B === 'cinema') apercu.joue(1); apercu.temps(.02);
    const mot0 = N > 2 ? 'Vous venez à trois : toi, un ami et un grand. Touche une place : tu vois ce que l’on voit de là. Choisis vos trois places ; la première est la tienne.' : N > 1 ? 'Tu viens avec un ami. Touche une place : tu vois ce que l’on voit de là. Choisis vos deux places ; la première est la tienne.' : 'Voici le plan de la salle. Touche une place : tu vois ce que l’on voit de là. Choisis celle que tu préfères.';
    carte({ nom: sp.titre, texte: mot0 });
    const w = document.createElement('div'), fig = document.createElement('figure'), cv = document.createElement('canvas'), leg = document.createElement('figcaption'), pl = document.createElement('div'); w.className = 'note soireeChoix'; fig.className = 'vueSalle'; pl.className = 'planSalle'; cv.width = 480; cv.height = 270; cv.setAttribute('role', 'img'); fig.append(cv, leg); w.append(fig, pl); $('texte').after(w);
    const svg = el('svg', { viewBox: '0 0 372 268', role: 'group', 'aria-label': 'Le plan de la salle' }, pl), X = k => 37 + k * 36 + (k > 3 ? 18 : 0), Y = r => 42 + r * 37, sieges = {};
    el('rect', { x: 52, y: 4, width: 268, height: 26, rx: 8, fill: '#9c1f3a' }, svg); el('text', { x: 186, y: 22, class: 'scene' }, svg, B === 'cinema' ? 'ÉCRAN' : 'SCÈNE');
    const ZONES = ['#ffd9cf', '#fff1c4', '#d9efd2'];
    for (let r = 0; r < RANGS.length; r++) { [4, 340].forEach(x => { el('rect', { x, y: Y(r) + 2, width: 28, height: 28, rx: 8, fill: TEINTES[r] }, svg); el('text', { x: x + 14, y: Y(r) + 22, class: 'lettre', translate: 'no' }, svg, RANGS[r]); });
      for (let k = 0; k < PAR_RANG; k++) { const c = r * PAR_RANG + k, pris = P.has(c), g = el('g', { class: 'siege' + (pris ? ' pris' : ''), 'data-r': r, 'data-k': k }, svg); el('rect', { x: X(k), y: Y(r), width: 32, height: 32, rx: 9, fill: n ? ZONES[floor(r / 2)] : '#fffaf0' }, g);
        if (pris) { el('circle', { cx: X(k) + 16, cy: Y(r) + 13, r: 6.5, fill: '#9a948c' }, g); el('path', { d: `M${X(k) + 6} ${Y(r) + 30}q10 -16 20 0z`, fill: '#9a948c' }, g); g.setAttribute('aria-hidden', 'true'); }
        else { el('text', { x: X(k) + 16, y: Y(r) + 22, translate: 'no' }, g, String(k + 1)); g.setAttribute('role', 'button'); g.setAttribute('tabindex', 0); g.setAttribute('aria-label', nomSiege(r, k)); g.addEventListener('click', () => toucher(r, k)); g.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); toucher(r, k); } }); sieges[c] = g; } } }
    [[1.5, 2.55], [5.5, 2.55]].forEach(([k, r]) => el('circle', { cx: (X(floor(k)) + X(floor(k) + 1)) / 2 + 16, cy: Y(0) + r * 37 + 16 + 2.5, r: 5.5, fill: '#2b2440' }, svg));
    const lg = document.createElement('p'); if (n) [0, 1, 2].forEach(z => { const q = document.createElement('i'); q.style.setProperty('--c', ZONES[z]); q.textContent = RANGS[2 * z] + '-' + RANGS[2 * z + 1] + ' : ' + chiffre(PRIX[n][z]); q.setAttribute('translate', 'no'); lg.appendChild(q); }); const pi = document.createElement('i'); pi.style.setProperty('--c', '#2b2440'); pi.textContent = 'un pilier'; const oc = document.createElement('i'); oc.style.setProperty('--c', '#d6d2cc'); oc.textContent = 'place prise'; lg.append(oc, pi); pl.appendChild(lg);
    const etoile = el('path', { d: 'M0 -7l2 5h5l-4 3.500 1.500 5.500-4.500-3.200-4.500 3.200 1.500-5.500-4-3.500h5z', fill: '#9c1f3a', visibility: 'hidden', 'pointer-events': 'none' }, svg);
    const voir = (r, k) => { apercu.photo(o.rendu, r, k, cv); const p = prixDe(n, r, k); cv.setAttribute('aria-label', T('Ce que l’on voit de la place : {x}', { x: nomSiege(r, k) })); leg.textContent = n ? T('Vue de la {x} : {y}.', { x: nomSiege(r, k), y: tr(dit(p)) }) + (genee(r, k) ? ' ' + 'Un pilier cache un morceau de la scène : cette place coûte moins cher.' : '') : T('Vue du {x}.', { x: nomSiege(r, k) }); if (!n) Son.dire(T('Rang {=r}, place {n}.', { '=r': RANGS[r], n: k + 1 })); };
    const peindre = () => { Object.keys(sieges).forEach(c => sieges[c].classList.toggle('choisi', sel.some(s => s[0] * PAR_RANG + s[1] === +c))); if (sel.length && N > 1) { etoile.setAttribute('transform', `translate(${X(sel[0][1]) + 27} ${Y(sel[0][0]) + 6}) scale(.8)`); etoile.setAttribute('visibility', 'visible'); } else etoile.setAttribute('visibility', 'hidden');  };
    function toucher(r, k) { const j = sel.findIndex(s => s[0] === r && s[1] === k); Son.bruit('tic'); if (j >= 0 && N > 1) sel.splice(j, 1); else if (j < 0) { if (sel.length >= N) sel.pop(); sel.push([r, k]); } voir(r, k); peindre(); $('texte').textContent = mot0; }
    const voisins = () => sel.every(s => s[0] === sel[0][0]) && (() => { const k = sel.map(s => s[1]).sort((a, b) => a - b); return k.every((x, j) => !j || x === k[j - 1] + 1); })();
    const prendre = bouton($('suite'), N > 1 ? 'Prendre ces places' : 'Prendre cette place', () => {
      if (sel.length < N) { Son.bruit('non'); $('texte').textContent = !sel.length ? 'Touche d’abord une place sur le plan.' : N - sel.length > 1 ? 'Il faut encore deux places : vous êtes trois.' : N > 2 ? 'Il faut encore une place : vous êtes trois.' : 'Il faut encore une place, pour ton ami.'; return; }
      if (N > 1 && !voisins() && !prevenu) { prevenu = true; Son.bruit('boing'); $('texte').textContent = 'Ces places ne se touchent pas : vous ne serez pas assis ensemble. Des voisins ont la même lettre, et des numéros qui se suivent. Change une place, ou garde-les ainsi.'; return; }
      caisse(B, i, sel.map(s => s.slice()));
    });
    bouton($('suite'), 'Un autre spectacle', () => { oublier(); programme(B); }, true);
    // a first look, from the middle of the hall, so that the picture is never empty
    const d0 = [[2, 4], [3, 4], [4, 4], [2, 5]].find(([r, k]) => !P.has(r * PAR_RANG + k)) || [5, 4]; apercu.photo(o.rendu, d0[0], d0[1], cv); leg.textContent = T(n ? 'Vue de la {x}.' : 'Vue du {x}.', { x: nomSiege(d0[0], d0[1]) }); peindre();
  }

  // ---------- the till: the bill of the seats, then the coins
  function caisse(B, i, places) {
    const n = lv(), G = o.garde(), sp = SPECTACLES[B][i], qui = 'La caisse', p = places.map(([r, k]) => prixDe(n, r, k)), N = places.length;
    // at three, the grown-up pays the whole price and each child half of it: the first seat is yours, the last one the grown-up's
    const du = N > 2 ? p[0] / 2 + p[1] / 2 + p[2] : p.reduce((a, b) => a + b, 0), L = places.map(([r, k], j) => N > 2 ? [RANGS[r] + ' ' + (k + 1), j < 2 ? '?' : chiffre(p[j]), undefined, j < 2 ? T('enfant : la moitié de {n}', { n: chiffre(p[j]) }) : 'grand'] : [RANGS[r] + ' ' + (k + 1), chiffre(p[j])]);
    const texte = N > 2 ? 'Voici vos trois places. Un enfant paie la moitié du prix. Aujourd’hui, c’est toi qui tiens le porte-monnaie : compte le total, et pose-le.' : N > 1 ? 'Voici vos deux places. Aujourd’hui, c’est toi qui invites : compte le total, et pose-le.' : T('Ta place coûte {x}. Pose les pièces.', { x: tr(dit(du)) });
    const note = () => { if (N > 1) $('texte').after(feuille('Les billets', [...L, ['Total', '?']])); };
    const fait = gratuit => { const b = { g: B, s: i, h: HEURES[n][i], d: dureeDe(B, n, i), r: places[0][0], k: places[0][1], amis: places.slice(1), prix: gratuit ? 0 : du, lieu: o.dedans().id, ville: M().ville }; M().billet = b; o.garder(); oublier(); if (!gratuit) { G.noter('culture', du, 'billet'); gagner('soiree-billet-' + n, n); } Son.bruit('fete');
      carte({ nom: 'Ton billet', texte: (gratuit ? 'Merci pour ton aide ! ' : 'Le compte est bon ! ') + (n ? T('Voici ton billet. Il dit où tu es assis : la lettre, c’est la rangée ; le numéro, c’est la place dans la rangée. Le spectacle commence à {h}.', { h: ecritH(b.h) }) : 'Voici ton billet. La lettre et sa couleur disent ton rang. Le numéro dit ta place dans le rang.') }); $('texte').after(papier(b)); attendre(B, true); };
    G.regler(du, () => { carte({ nom: qui, texte }); o.payer(du, texte, () => fait(false), note); }, [['Choisir d’autres places', () => plan(B, i)], ['Aider à déchirer les billets', () => { carte({ nom: qui, texte: 'L’ouvreuse a besoin d’aide à la porte : tu déchires les billets des spectateurs avec elle. En échange, la salle t’offre tes places.' }); bouton($('suite'), 'Continuer', () => fait(true)); }]]);
  }

  // ---------- the hour: too early, one brings it forward with one touch ; too late, nothing is lost
  function attendre(B, neuf) {
    const b = billetIci(B); if (!b) return programme(B); const e = ecart(b), tot = e.avant > .26 || e.apres > duree(b.d) - 5, avancer = () => { o.heure(b.h - .25); entrer(B); };
    if (!neuf) { carte({ nom: 'Ton billet', texte: tot ? T(e.apres ? 'La séance d’aujourd’hui est finie. Ton billet reste bon : le spectacle recommence à {h}.' : 'Ton billet dit {h}. Il est {h2} : c’est trop tôt, les portes ouvrent un quart d’heure avant.', { h: ecritH(b.h), h2: ecritH(round(o.heureLa() * 12) / 12) }) : e.apres > 2 ? 'Le spectacle a commencé ! Ce n’est pas grave : on entre sans bruit.' : 'Les portes sont ouvertes. Entre, et cherche ta place.' }); $('texte').after(papier(b)); }
    else if (tot) $('texte').textContent += ' ' + T('Il est {h}.', { h: ecritH(round(o.heureLa() * 12) / 12) });
    if (tot) { bouton($('suite'), 'Avancer l’heure', avancer); bouton($('suite'), 'Me promener en attendant', fermer, true); } else { bouton($('suite'), 'Entrer dans la salle', () => entrer(B)); bouton($('suite'), 'Plus tard', fermer, true); }
    if (!neuf) bouton($('suite'), 'Changer de spectacle', () => programme(B), true);
  }

  // ---------- in the hall: find one's seat
  async function entrer(B) {
    const b = billetIci(B); if (!b) return; const sp = spectacle(b), n = lv(), e = ecart(b), retard = e.apres > 2; let fautes = 0; fermer(); oublier();
    const S = auditorium({ genre: B, spectacle: sp.id, prises: prises(b.s + (B === 'cinema' ? 3 : 0)), chapeau: CHAPEAU, ensemble: sp.ensemble, tr }); if (retard) { S.eclairer(.3); S.lumiere(.3); S.rideau(1, true); }
    await o.piece(B === 'cinema' ? 'La salle de cinéma' : 'La salle de spectacle', S, [0, -1.9]); salle = S; etape = null;
    S.suite = () => etape ? { t: 'Suivre le spectacle', f: etape } : null;
    S.choisir = (r, k) => {
      if (r === b.r && k === b.k) { Son.bruit('juste'); if (fautes < 2) gagner('soiree-place-' + n, n); S.asseoir(r, k); o.cacher(true); if (b.amis.length) S.amis(b.amis); return assis(B, b, S, retard); }
      fautes++; Son.bruit('boing'); const pris = S.prise(r, k), dr = b.r - r, dk = b.k - k;
      const pr = n ? dr ? T(abs(dr) > 1 ? (dr > 0 ? '{n} rangées plus loin de la scène' : '{n} rangées plus près de la scène') : (dr > 0 ? 'une rangée plus loin de la scène' : 'une rangée plus près de la scène'), { n: abs(dr) }) : '' : '', pk = n ? dk ? T(abs(dk) > 1 ? (dk > 0 ? '{n} places plus à droite' : '{n} places plus à gauche') : (dk > 0 ? 'une place plus à droite' : 'une place plus à gauche'), { n: abs(dk) }) : '' : '';
      carte({ nom: pris ? 'Oh, pardon !' : 'Ce n’est pas ta place', texte: (pris ? 'Quelqu’un est déjà assis ici. ' : '') + T(n ? 'Ici, c’est la {x}. Ton billet dit : {y}.' : 'Ici, c’est le {x}. Ton billet montre le {y}. Cherche la même lettre, de la même couleur, puis le même numéro.', { x: nomSiege(r, k), y: nomSiege(b.r, b.k) }) + (pr && pk ? ' ' + T('Ta place est {x}, et {y}, quand on regarde la scène.', { x: pr, y: pk }) : pr || pk ? ' ' + T('Ta place est {x}, quand on regarde la scène.', { x: pr || pk }) : '') }); $('texte').after(papier(b)); bouton($('suite'), 'Continuer', fermer);
    };
    // the ticket is read again whenever one wants: away from the seats, the yellow button shows it
    const relire = debut => { carte({ nom: sp.titre, texte: (debut && retard ? 'Chut ! Le spectacle a commencé. Ce n’est pas grave : on te laisse entrer sans bruit. ' : '') + (n ? 'Cherche ta place. Les lettres des rangées sont au bout de chaque rangée, les numéros sur le dossier des fauteuils.' : 'Cherche ta place : la même lettre, de la même couleur, puis le même numéro sur le fauteuil.') }); $('texte').after(papier(b)); bouton($('suite'), 'J’y vais', fermer); };
    S.ailleurs = () => ({ t: 'Mon billet', f: () => relire(false) }); relire(true);
  }

  // ---------- seated: the light goes down, the show, the applause
  function assis(B, b, S, retard) {
    const sp = spectacle(b), n = lv(), la = () => o.dedans() === S, long = [2, 3, 4][n], cote = () => { document.body.dataset.garde = 'soiree'; };
    const seq = []; while (seq.length < long) { const k = floor(Math.random() * 3); if (!seq.length || k !== seq[seq.length - 1]) seq.push(k); } ordre = seq;
    const fais = k => { S.joue(k); if (sp.notes) Son.note(sp.notes[k]); else if (sp.bruits) Son.bruit(sp.bruits[k]); else Son.bruit(['saut', 'tic', 'porte'][k]); };
    const attends = ms => new Promise(r => setTimeout(r, ms));
    const debut = () => { etape = debut; carte({ nom: sp.titre, texte: (b.amis.length ? 'Vous voilà assis. ' : 'Te voilà à ta place. ') + T(n ? 'C’est bien la vue que tu avais choisie, depuis la {x}.' : 'C’est bien la vue que tu avais choisie, depuis le {x}.', { x: nomSiege(b.r, b.k) }) + (retard ? '' : ' ' + T('Le spectacle commence à {h}.', { h: ecritH(b.h) })) }); cote(); bouton($('suite'), retard ? 'Regarder' : 'Que le spectacle commence !', noir); };
    const noir = async () => { etape = noir; if (!retard) o.heure(b.h); S.lumiere(0); carte({ nom: sp.titre, texte: 'Chut… La salle s’éteint. Le rideau s’ouvre.' }); cote(); await attends(1300); if (!la()) return; S.rideau(1); await attends(1500); if (!la()) return; regarder(0); };
    // the artists do their turn, one thing after the other ; then one does it again. A wrong one: they do it once more ; after two, the right button lights up
    const regarder = async rates => { etape = () => regarder(rates); carte({ nom: sp.titre, texte: rates ? 'Ce n’était pas tout à fait l’ordre. Regarde encore une fois.' : sp.quoi }); cote(); await attends(rates ? 900 : 2200); if (!la()) return; for (const k of seq) { fais(k); await attends(1150); if (!la()) return; } refaire(rates); };
    const refaire = rates => { etape = () => refaire(rates); let j = 0; carte({ nom: sp.titre, texte: rates > 1 ? 'À toi, avec de l’aide : touche le bouton qui s’allume.' : 'À toi ! Refais-le dans le même ordre.', classe: 'echo' }); cote();
      const B3 = sp.mots.map((m, k) => { const q = bouton($('choix'), m, () => { if (k !== seq[j]) { Son.bruit('boing'); B3.forEach(x => { x.disabled = true; }); return setTimeout(() => la() && regarder(rates + 1), 500); } fais(k); j++; aide(); if (j === seq.length) { B3.forEach(x => { x.disabled = true; }); Son.bruit('fete'); if (rates < 2) gagner('soiree-' + sp.id + '-' + n, n); setTimeout(() => la() && bravo(), 1300); } }); q.style.setProperty('--c', ['#f6b7aa', '#fbe3a0', '#b5cdf2'][k]); q.dataset.k = k; return q; });
      const aide = () => B3.forEach((x, k) => x.classList.toggle('la', rates > 1 && j < seq.length && k === seq[j])); aide(); };
    const bravo = () => { etape = bravo; let c = 0; carte({ nom: sp.titre, texte: sp.apres + ' ' + 'C’est fini : les artistes saluent. Applaudis !' }); cote(); S.salue(); const q = bouton($('suite'), 'Bravo !', () => { c++; Son.bruit('tape'); S.bravo(); if (c === 3) S.salue(); if (c >= 5) sortie(); }); q.dataset.bravo = 1; bouton($('suite'), 'Continuer', sortie, true); };
    const sortie = () => { etape = sortie; S.choisir = null; S.lumiere(1); S.rideau(0); o.heure(fin(b)); delete M().billet; M().soirs = (M().soirs || 0) + 1; o.garder(); const j = o.jeu(sp.jeu), h = ecritH(fin(b));
      carte({ nom: sp.titre, image: j && j.image, texte: T(n ? 'La salle se rallume. Il est {h} : on vient te chercher, comme prévu.' : 'La salle se rallume. Il est {h} : on vient te chercher.', { h }) + (j ? ' ' + T('Ce spectacle a son jeu : {x}.', { x: j.titre }) : '') }); cote();
      if (j) bouton($('suite'), 'Jouer', () => o.jouer(j)); bouton($('suite'), 'Sortir', () => { etape = null; S.lever(); o.cacher(false); fermer(); o.sortir(); }, !!j); bouton($('suite'), 'Rester un peu', () => { etape = null; S.lever(); o.cacher(false); fermer(); }, true); };
    debut();
  }

  return { proposer(B) { if (!SPECTACLES[B]) return []; return billetIci(B) ? [['Entrer dans la salle', () => attendre(B)], [B === 'cinema' ? 'Les séances' : 'Le programme', () => programme(B), true]] : [[B === 'cinema' ? 'Les séances' : 'Le programme', () => programme(B)]]; },
    programme, plan, etat: () => ({ billet: M().billet || null, salle, apercu, ordre }) };
}
