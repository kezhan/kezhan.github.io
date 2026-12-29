/* Le sentier des calculs : dix questions par étape, choisies par ../joueurs/calcul.js d'après ce que le joueur sait déjà.
 * Juste : le personnage saute sur l'île suivante et prend les cristaux (un par point). Faux : la méthode s'affiche, on refait le calcul, puis on avance sans cristal. */
const J = window.Joueurs, C = window.Calcul, $ = id => document.getElementById(id), calme = matchMedia('(prefers-reduced-motion: reduce)').matches, SERIE = 10;
const moi = J && J.possible ? J.actif() : null, petit = moi && +moi.age <= 5;
let monde = null, ile = 0, etape = 0, n = 0, q = null, debut = 0, phase = '', saisie = '', justes = 0, sus = [], muet = false, dernierDit = '', gagne = 0, perdu = 0, gen = 0;
try { muet = localStorage.getItem('sentier-calculs-muet') === '1'; } catch (e) { /* sans mémoire */ }
const pts = x => x + (Math.abs(x) > 1 ? ' points' : ' point'), solde = () => J.compte(moi.id).solde + gagne - perdu, attendre = ms => new Promise(ok => setTimeout(ok, ms));

/* ---------- le son ---------- */
let audio = null;
function note(f, quand, duree, type = 'sine', v = 0.16) { if (muet) return; try { audio = audio || new (window.AudioContext || window.webkitAudioContext)(); if (audio.state === 'suspended') audio.resume(); const o = audio.createOscillator(), g = audio.createGain(), t = audio.currentTime + quand; o.type = type; o.frequency.value = f; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + 0.015); g.gain.exponentialRampToValueAtTime(0.001, t + duree); o.connect(g).connect(audio.destination); o.start(t); o.stop(t + duree + 0.05); } catch (e) { /* pas de son */ } }
const son = { touche: () => note(520, 0, 0.07, 'triangle', 0.08), bon: k => { [523, 659, 784].concat(k > 2 ? [1047] : []).forEach((f, i) => note(f, i * 0.08, 0.3, 'triangle')); }, non: () => { note(294, 0, 0.22, 'sine'); note(247, 0.16, 0.34, 'sine'); }, piece: () => note(1320, 0, 0.18, 'sine', 0.08), fete: () => [523, 659, 784, 1047, 784, 1047, 1319].forEach((f, i) => note(f, i * 0.12, 0.4, 'triangle')) };
const parole = () => { try { return window.speechSynthesis; } catch (e) { return null; } };
function dire(t, toujours) {
  dernierDit = t; const s = parole(); if (!s || muet || !window.SpeechSynthesisUtterance || !(petit || toujours)) return;
  const lu = C ? C.parler(t) : t; if (window.Langues) window.Langues.dit(t, lu);      // une autre langue part de la phrase écrite
  try { s.cancel(); const u = new SpeechSynthesisUtterance(lu), v = s.getVoices().filter(x => /^fr/i.test(x.lang)); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; s.speak(u); } catch (e) { /* pas de voix */ }
}
function taire() { const s = parole(); if (s) s.cancel(); }

/* ---------- l'écran ---------- */
function ecran(x) { document.body.dataset.ecran = x; ['accueil', 'jeu', 'fin'].forEach(k => { $(k).hidden = k !== x; }); ajuster(); }
function ajuster() {
  if (!monde) return; const p = document.querySelector('.panneau:not([hidden])').getBoundingClientRect(), W = innerWidth, H = innerHeight, cote = p.left > W * 0.4;
  monde.cadre(cote ? { x: 0, y: 40, w: p.left, h: H - 40 } : { x: 0, y: 56, w: W, h: Math.max(130, p.top - 56) });
}
function bourse() { $('bourse').hidden = false; $('bourse').textContent = pts(solde()); }
function envol(points) { const e = $('vole'), o = monde ? monde.ou() : { x: innerWidth / 2, y: 160 }; e.textContent = (points > 0 ? '+' : '−') + Math.abs(points); e.className = points < 0 ? 'moins' : ''; e.style.left = Math.max(50, Math.min(innerWidth - 50, o.x)) + 'px'; e.style.top = Math.max(70, o.y) + 'px'; void e.offsetWidth; e.classList.add('va'); }
const ETOILE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 1.800l3.100 6.600 7.200.9-5.300 5 1.400 7.200L12 17.900l-6.400 3.600L7 14.300l-5.300-5 7.200-.9z" fill="#f6c445" stroke="#1d2340" stroke-width="1.600" stroke-linejoin="round"/></svg>';

/* ---------- une question ---------- */
function poser() {
  q = C.suivante(moi.id); phase = 'cherche'; saisie = ''; gen++;
  $('pas').children[n].className = 'ici'; $('aide').hidden = true; $('suite').hidden = true;
  $('vaut').textContent = q.gain ? 'Vaut ' + pts(q.gain) : 'Déjà su : 0 point'; if (petit) $('vaut').textContent = q.gain ? '+' + q.gain : '';
  $('etoiles').hidden = !q.compte; if (q.compte) $('etoiles').innerHTML = ETOILE.repeat(q.compte);
  const long = (q.texte + q.suite).length; $('question').classList.toggle('long', long > 12); $('question').classList.toggle('phrase', long > 34); affiche();
  // un petit qui sait déjà les décimaux ou les négatifs a le clavier
  const choix = q.petit || (petit && Number.isInteger(q.bon) && q.bon >= 0); $('choix').hidden = !choix; $('clavier').hidden = choix; if (choix) cartes(); else touches();
  if (monde) { monde.poser(ile, etape * SERIE + SERIE); monde.semer(ile + 1, q.gain); monde.chercher(q.gain); }
  ajuster(); debut = performance.now(); dire(q.oral);
}
// un texte de calcul dans la page : les fractions en deux étages, les puissances en haut ; trou remplace le « ? »
function ecrire(e, texte, trou) {
  const bout = (balise, x) => { const n = document.createElement(balise); if (x !== undefined) n.textContent = x; return n; }; let i = 0; texte = texte.replace(/ (?=[:;€%])/g, '\u00a0');      // jamais un « : » seul en début de ligne
  for (const m of texte.matchAll(/(\d+|\?)\/(\d+)|([⁰¹²³⁴⁵⁶⁷⁸⁹⁻ⁿ]+)|\?/g)) {
    if (!trou && m[0] === '?') continue; e.append(texte.slice(i, m.index)); i = m.index + m[0].length;
    if (m[2]) { const f = bout('span'), h = bout('span', m[1] === '?' ? '' : m[1]); if (m[1] === '?') h.append(trou); f.className = 'frac'; f.append(h, bout('i', '/'), bout('span', m[2])); e.append(f); }
    else if (m[3]) e.append(bout('sup', [...m[3]].map(c => c === '⁻' ? '−' : c === 'ⁿ' ? 'n' : '⁰¹²³⁴⁵⁶⁷⁸⁹'.indexOf(c)).join(''))); else e.append(trou);
  }
  e.append(texte.slice(i));
}
function affiche(etat) {
  const e = $('question'), v = saisie === '' ? '?' : saisie.replace('-', '−'); e.textContent = '';
  const trou = document.createElement('b'); if (saisie === '') trou.textContent = v; else ecrire(trou, v); if (etat) trou.className = etat;
  if (q.compte) { e.textContent = q.texte; return; }
  if (q.trou || / \? /.test(q.texte) || /puis \?$/.test(q.texte)) { ecrire(e, q.texte, trou); return; }
  if (!q.suite) { ecrire(e, q.texte + ' = '); e.append(trou); return; }
  const l = document.createElement('span'); l.className = 'suite'; ecrire(l, q.suite); l.append(trou, q.unite ? ' ' + q.unite : ''); ecrire(e, q.texte); e.append(l);
}
function touches() {
  const c = $('clavier'); c.textContent = ''; const l = '1234567890'.split(''); l.push(...q.touches);
  l.concat('⌫', 'OK').forEach(t => { const b = document.createElement('button'); b.type = 'button'; b.textContent = t; if (t === 'OK') { b.className = 'ok'; b.style.gridColumn = 'span ' + (14 - l.length); } const nom = { '⌫': 'Effacer', ',': 'Virgule', '−': 'Moins', '/': 'Barre de fraction' }[t]; if (nom) b.setAttribute('aria-label', nom); b.onclick = () => taper(t); c.append(b); });
}
function cartes() {
  const c = $('choix'), l = new Set([q.bon]); c.textContent = ''; for (const d of [1, -1, 2, -2, 3, -3, 4].sort(() => Math.random() - 0.5)) if (l.size < 4 && q.bon + d >= 0) l.add(q.bon + d);
  [...l].sort((a, b) => a - b).forEach(v => { const b = document.createElement('button'); b.type = 'button'; b.textContent = C.fr(v); b.dataset.v = v; b.onclick = () => repondre(v, b); c.append(b); });
}
function valeur(s) { const [h, b] = s.replace(',', '.').split('/'); return h === '' || b === '' ? NaN : b === undefined ? +h : +h / +b; }      // « 3/ » ou « 3/0 » : pas encore une réponse
function taper(t) {
  if (phase !== 'cherche' && phase !== 'refait') return; son.touche(); if (monde) monde.taper();
  if (t === '⌫') saisie = saisie.slice(0, -1); else if (t === 'OK') { const v = valeur(saisie); if (isFinite(v)) repondre(v); return; }
  else if (t === '−') saisie = saisie.charAt(0) === '-' ? saisie.slice(1) : '-' + saisie; else if (t === ',' || t === '/') { if (/\d$/.test(saisie) && !/[,/]/.test(saisie)) saisie += t; } else if (saisie.length < 8) saisie = (saisie === '0' ? '' : saisie) + t;
  affiche();
}
addEventListener('keydown', e => { if (document.body.dataset.ecran !== 'jeu' || e.ctrlKey || e.metaKey || e.altKey) return; if (phase === 'suite' && e.key === 'Enter' && document.activeElement !== $('suite')) { e.preventDefault(); $('suite').click(); return; } if ($('clavier').hidden) { const b = $('choix').querySelector('[data-v="' + e.key + '"]'); if (b) b.click(); return; } const t = /^\d$/.test(e.key) ? e.key : { Backspace: '⌫', Enter: 'OK', ',': ',', '.': ',', '-': '−', '/': '/' }[e.key]; if (t && (!/[,−/]/.test(t) || $('clavier').textContent.includes(t))) { e.preventDefault(); taper(t); } });

async function repondre(v, bouton) {
  const juste = Math.abs(v - q.bon) < 1e-9, moment = gen;
  if (phase === 'refait') {
    if (!juste) { son.non(); if (bouton) bouton.classList.add('non'); else { saisie = ''; affiche(); } dire(q.aide); return; }
    if (bouton) bouton.classList.add('oui'); else affiche('oui'); phase = 'saute'; son.bon(1); return avancer(0, moment);
  }
  if (phase !== 'cherche') return; phase = 'juge';
  const r = C.repondre(moi.id, q, juste, performance.now() - debut), li = $('pas').children[n]; if (r.neuf && !sus.includes(r.savoir.nom)) sus.push(r.savoir.nom);
  if (juste) {
    justes++; gagne += r.points; li.className = 'bon'; if (bouton) bouton.classList.add('oui'); else affiche('oui'); son.bon(r.points); if (petit) dire(r.points ? 'Bravo !' : 'Oui !'); phase = 'saute';
    if (r.points) { envol(r.points); bourse(); } return avancer(r.points, moment);
  }
  li.className = 'non'; son.non(); if (monde) { monde.humeur('doux'); monde.perso.jouer('triste', () => { if (moment === gen && (phase === 'juge' || phase === 'refait')) monde.chercher(0); }); monde.semer(ile + 1, 0); }
  if (r.points) { perdu -= r.points; if (J.compte(moi.id).solde + gagne - perdu < 0) perdu = J.compte(moi.id).solde + gagne; envol(r.points); bourse(); }
  if (bouton) bouton.classList.add('non'); else affiche('non');
  $('vaut').textContent = petit ? '' : r.points ? pts(r.points).replace('-', '−') : 'Rien de perdu';
  const aide = petit && q.compte ? 'Compte encore, en touchant les étoiles.' : q.aide; $('aide').textContent = ''; ecrire($('aide'), aide); $('aide').hidden = false; ajuster(); dire((petit ? 'Pas tout à fait. ' : '') + aide);
  if (!bouton) { await attendre(1100); if (moment !== gen) return; saisie = ''; affiche(); } phase = 'refait';      // on refait le même calcul, sans points, avant d'avancer
}
async function avancer(points, moment) {
  await attendre(points ? 450 : 350); if (moment !== gen) return; if (points) for (let i = 0; i < points; i++) setTimeout(son.piece, 420 + i * 90);
  ile++; if (monde) await monde.aller(ile, points); else await attendre(300); if (moment !== gen) return;
  n++; if (n >= SERIE) finir(); else { await attendre(120); if (moment === gen) poser(); }
}
function finir() {
  phase = 'fin'; const r = C.solder(moi.id); gagne = perdu = 0; bourse(); const s = J.compte(moi.id).solde;
  $('finTitre').textContent = justes === SERIE ? 'Sans faute, ' + moi.nom + ' !' : justes >= 7 ? 'Bravo, ' + moi.nom + ' !' : 'Étape finie, ' + moi.nom + ' !';
  $('comptes').innerHTML = '<div><b>' + justes + ' / ' + SERIE + '</b>justes</div><div><b class="gain">+' + r.gagne + '</b>gagnés</div><div><b class="perte">−' + r.perdu + '</b>perdus</div>';
  const niv = J.niveau(J.compte(moi.id).gagne); $('appris').textContent = (sus.length ? 'Maintenant, tu sais : ' + sus.map(x => x.charAt(0).toLowerCase() + x.slice(1)).join(' · ') + '. ' : '') + 'Tu as ' + pts(s) + '.' + (niv.suivant ? ' Encore ' + niv.suivant.reste + ' à gagner pour ' + niv.suivant.nom + '.' : '');
  ecran('fin'); son.fete(); dire($('finTitre').textContent + ' ' + $('appris').textContent); if (monde) { monde.coffre(true); const p = monde.perso; monde.humeur('joie'); if (justes === SERIE && !calme) { p.mine('surprise', 0.8); p.regarder(0.8, -0.4, 0.8); p.jouer('sursaute', () => p.jouer('danse')); } else p.jouer('danse'); } rhabiller(); $('encore').focus({ preventScroll: true });
}
// un habit gagné pendant le jeu se voit tout de suite ; et celui choisi sur la page des joueurs, quand on revient ici
function rhabiller() { const j = J.un(moi.id); if (!j) return; moi.tenue = j.tenue; moi.couleur = j.couleur; if (monde) monde.perso.vetir(j.tenue, j.couleur); }
function partir() {
  n = justes = 0; sus = []; $('pas').innerHTML = '<li></li>'.repeat(SERIE); bourse(); ecran('jeu');
  if (monde) { monde.coffre(false); monde.effacer(); monde.habiller(etape); } poser();
}
addEventListener('pageshow', e => { if (e.persisted && moi) rhabiller(); }); $('jouer').onclick = () => { note(1, 0, 0.01); partir(); }; $('encore').onclick = () => { etape++; partir(); };
$('redire').onclick = () => { const m = muet; muet = false; dire(phase === 'refait' ? dernierDit : phase === 'cherche' ? q.oral : dernierDit, true); muet = m; };
$('son').setAttribute('aria-pressed', String(!muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); $('son').onclick = () => { muet = !muet; $('son').setAttribute('aria-pressed', String(!muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); if (muet) taire(); try { localStorage.setItem('sentier-calculs-muet', muet ? '1' : '0'); } catch (e) { /* sans mémoire */ } };
$('etoiles').onclick = e => { const s = e.target.closest('svg'); if (s) { const k = [...$('etoiles').children].indexOf(s) + 1; s.style.opacity = 0.55; son.touche(); dire(String(k)); } };
addEventListener('pagehide', taire); document.addEventListener('visibilitychange', () => { if (document.hidden) { taire(); if (audio) audio.suspend(); } }); addEventListener('resize', ajuster);

/* ---------- l'arrivée ---------- */
if (!moi) {
  $('jouer').hidden = true; $('inscrire').hidden = !(J && J.possible); $('bonjour').textContent = J && J.possible ? 'Choisis d’abord ton personnage : c’est lui qui saute d’île en île.' : 'Ce navigateur refuse de garder les parties : il n’y a pas de personnage ici.'; dernierDit = $('bonjour').textContent;
} else { $('bonjour').textContent = 'Bonjour ' + moi.nom + ' ! Prêt pour dix calculs ?'.replace('Prêt pour', 'On y va pour'); bourse(); dernierDit = $('bonjour').textContent + ' Touche le bouton jaune.'; if (petit) $('regle').hidden = true; }
import('./monde.js').then(m => m.ouvrir($('toile'), moi || { perso: 'renard', couleur: '#e2543b', tenue: {} }, calme)).then(m => { monde = m; if (document.body.dataset.ecran === 'jeu') { monde.habiller(etape); monde.poser(ile, etape * SERIE + SERIE); monde.semer(ile + 1, q ? q.gain : 0); if (phase === 'cherche' && q) monde.chercher(q.gain); } else monde.perso.jouer('salue'); ajuster(); monde.recadrer(); }).catch(() => { document.body.dataset.sans3d = '1'; });      // sans 3D, les calculs marchent quand même
ajuster();
window.Sentier = { etat: () => ({ phase, n, ile, etape, q, monde: monde && monde.etat() }) };
