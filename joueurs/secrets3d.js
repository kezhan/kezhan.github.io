/* Trouver des secrets dans un vrai lieu : l'accueil, le plan, le carnet de formules, les trois étapes, les réponses, la voix et le son. Commun à jeu-3d-tour et jeu-3d-luxembourg ; le lieu en 3D vient de promenade3d.js, la page a les mêmes identifiants, le style est secrets3d.css.
 * jouer({ cle, S (textes : LISTE de secrets à trois niveaux ; lien: [adresse, nom] : un autre jeu à proposer), dessins, planche(), vue (la première image), mots, ouvrir (le lieu), gestes(E) → { id: niveau => … }, et si besoin pret(M), nettoyer(M), reussi(M), repos(M), nom(i), enPlus(), occupe() (vrai : pas de conseil pour l'instant) })
 * mots : plan, retour, revoila, sans ; et si le lieu ne se parcourt pas à pied : marche, conseil, ou, suite, carnet, trouves(n, total).
 * E donne aux gestes : niv, etape, rates, jeton, suivre, et demander, reponse, reussir, aider, minute, etiquette, noter, son, note, ajuster, nb, calme, VITE.
 * Gardé : cle { faits: { ombre1: 1 } } (joueurs.js en fait des points) ; cle-journal { muet, et ce que le jeu y ajoute }. Tout est ouvert. */
const $ = id => document.getElementById(id), calme = matchMedia('(prefers-reduced-motion: reduce)').matches, VITE = /[?&]presse/.test(location.search);
export function jouer(D) {
  const S = D.S, T = D.mots, J = window.Joueurs, CLE = D.cle;
  const lire = k => { try { const v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }, garder = (k, v) => { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } };
  let partie = lire(CLE), M = null, secret = null, niv = 0, etape = 0, saisie = '', rates = 0, muet = lire(CLE + '-journal').muet === 1, dit = '', suivi = [], jeton = 0; if (!partie.faits || typeof partie.faits !== 'object') partie.faits = {};
  const fait = (id, n) => !!partie.faits[id + (n + 1)], combien = id => [0, 1, 2].filter(n => fait(id, n)).length, trouves = () => S.LISTE.filter(s => combien(s.id)).length, nb = x => String(Math.round(x * 100) / 100).replace('.', ','), insecable = t => t.replace(/ ([:;!?÷×=−])/g, '\u00a0$1').replace(/− (\d)/g, '−\u00a0$1').replace(/(\d) (\d{3})/g, '$1\u202f$2').replace(/(\d) (mètres?|kilomètres|degrés|marches|rangées|centimètres|millimètres|barres?|noms|côtés|tonnes|pas|m|cm|mm|km|jours?|pierres?)(?![a-zà-ÿ])/g, '$1\u00a0$2');

  /* ---------- le son ---------- */
  let audio = null, voix = null; const choisir = () => { try { const l = speechSynthesis.getVoices().filter(v => /^fr/i.test(v.lang)); voix = l.find(v => /fr[-_]FR/i.test(v.lang)) || l[0] || null; } catch (e) { /* sans voix */ } }; choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  const taire = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  function dire(t) { dit = t; taire(); if (muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { const u = new SpeechSynthesisUtterance((window.Langues && Langues.dit || ((a, b) => b))(t, t.replace(/÷/g, 'divisé par').replace(/×/g, 'fois').replace(/−/g, 'moins'))); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = .95; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
  function note(f, q, d, v = .06, type = 'triangle') { if (muet) return; try { audio = audio || new (window.AudioContext || window.webkitAudioContext)(); if (audio.state === 'suspended') audio.resume(); const o = audio.createOscillator(), g = audio.createGain(), t = audio.currentTime + q; o.type = type; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(v, t + .012); g.gain.exponentialRampToValueAtTime(.0004, t + d); o.connect(g); g.connect(audio.destination); o.start(t); o.stop(t + d + .03); } catch (e) { /* sans son */ } }
  const son = { touche: () => note(620, 0, .08, .04), etrange: () => [660, 880, 740].forEach((f, i) => note(f, i * .11, .3, .04, 'sine')), non: () => { note(294, 0, .2, .05, 'sine'); note(247, .15, .3, .05, 'sine'); }, bon: () => [523, 659, 784, 1047].forEach((f, i) => note(f, i * .09, .34)), fer: () => { note(1240, 0, .16, .03); note(1860, .01, .1, .02); }, craque: () => { note(150, 0, .2, .06); note(110, .08, .25, .05); } };
  addEventListener('pagehide', taire); document.addEventListener('visibilitychange', () => { if (document.hidden) taire(); });

  /* ---------- les panneaux ---------- */
  function ajuster() { if (!M) return; const e = [$('accueil'), $('secret')].find(x => !x.hidden), W = innerWidth, H = innerHeight; if (!e) { M.cadre({ x: 0, y: 0, w: W, h: H }); return; } const p = e.getBoundingClientRect(); M.cadre(p.left > W * .4 ? { x: 0, y: 60, w: p.left, h: H - 60 } : { x: 0, y: 62, w: W, h: Math.max(H * .22, p.top - 66) }); }
  function mot(t, b, f) { $('mot').hidden = !t; if (!t) return; $('motTexte').textContent = insecable(t); $('motBouton').hidden = !b; if (b) { $('motBouton').textContent = b; $('motBouton').onclick = f; } }
  function compter() { const n = trouves(); $('combien').textContent = n + '/' + S.LISTE.length; $('combien').setAttribute('aria-label', n + ' secrets trouvés sur ' + S.LISTE.length); $('carnet').hidden = !n || $('carte').hidden; }
  const regle = (s, k) => ({ formule: s.formule, sert: s.sert, vrai: s.vrai, ...s.niveaux[k] });      // la formule que cette étape a fait trouver
  const medaille = s => combien(s.id) ? `<span class="medaille a"><svg viewBox="0 0 48 48" width="38" height="38" aria-hidden="true">${D.dessins[s.id]}</svg></span>` : '<span class="medaille" aria-hidden="true">?</span>';
  const etapes = id => `<span class="etapes" role="img" aria-label="${combien(id)} sur 3">${[0, 1, 2].map(n => `<i class="${fait(id, n) ? 'f' : ''}"></i>`).join('')}</span>`;
  let avantFeuille = null;
  function feuille(h, nom, classe = '') { avantFeuille = document.activeElement; $('page').className = classe; $('page').innerHTML = h; $('feuille').setAttribute('aria-label', nom); $('feuille').hidden = false; $('page').scrollTop = 0; const b = $('page').querySelector('[data-focus]') || $('page').querySelector('button'); if (b) b.focus({ preventScroll: true }); }
  function fermer() { $('feuille').hidden = true; if (avantFeuille && avantFeuille.isConnected) avantFeuille.focus({ preventScroll: true }); }
  $('feuille').addEventListener('click', e => { if (e.target === $('feuille') && !$('page').classList.contains('trouve')) fermer(); });
  addEventListener('keydown', e => { if (e.key === 'Escape') { if (!$('feuille').hidden) { if (!$('page').classList.contains('trouve')) fermer(); } else if (secret) quitter(); } });

  const TOUS = ['', '', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze', 'treize', 'quatorze', 'quinze'][S.LISTE.length];
  /* ---------- le plan du lieu et le carnet ; un secret peut avoir un groupe (l'étage) ---------- */
  function carte() {
    feuille(`<h2>${T.plan}</h2><div class="plan">${D.planche()}<div class="lieux${S.LISTE.length > 4 ? ' nombreux' : ''}">${S.LISTE.map((s, i) => `${s.groupe && s.groupe !== (S.LISTE[i - 1] || {}).groupe ? `<h3>${s.groupe}</h3>` : ''}<button type="button" class="lieu" data-lieu="${s.id}">${medaille(s)}<span><b>${combien(s.id) ? s.nom : s.lieu}</b>${combien(s.id) ? etapes(s.id) : insecable(s.signe)}</span></button>`).join('')}${D.enPlus ? D.enPlus() : ''}</div></div><button type="button" class="gros clair" data-fermer data-focus>${T.suite || 'Continuer la promenade'}</button>`, T.plan);
    dire(trouves() === S.LISTE.length ? 'Tu as trouvé les ' + TOUS + ' secrets. Tu peux aller plus loin dans chacun.' : T.ou || 'Où veux-tu aller ?');
  }
  $('page').addEventListener('click', e => { const l = e.target.closest('[data-lieu]'); if (e.target.closest('[data-fermer]')) fermer(); else if (l) { fermer(); if (secret) quitter(); M.poser(l.dataset.lieu); son.touche(); pres(l.dataset.lieu); } });
  function carnet() {
    const l = S.LISTE.filter(s => combien(s.id)); feuille(`<h2>${T.carnet || 'Mon carnet de formules'}</h2><div class="notes">${l.map(s => `<article><h3>${s.nom}</h3>${etapes(s.id)}${[0, 1, 2].filter(k => fait(s.id, k)).map(k => regle(s, k)).filter((f, k, t) => t.findIndex(g => g.formule === f.formule) === k).map(f => `<p class="formule">${insecable(f.formule)}</p><p>${insecable(f.sert)}</p><p><b>En vrai.</b> ${insecable(f.vrai)}</p>`).join('')}</article>`).join('')}</div><button type="button" class="gros" data-fermer data-focus>Fermer</button>`, T.carnet || 'Mon carnet de formules'); dire('Voici ce que tu as découvert.');
  }

  /* ---------- la promenade ---------- */
  let ici = null, seul = 0, conseil = 0;
  function pres(id) { ici = id; if (secret || document.body.dataset.ecran === 'accueil') return; clearTimeout(conseil); if (id) { const s = S.LISTE.find(x => x.id === id); mot(s.signe, s.bouton, () => M.aller(id)); son.etrange(); dire(s.signe); M.heros.mine('surprise', 1.2); } else { mot(''); attendre(); } }
  function attendre() { clearTimeout(conseil); conseil = setTimeout(() => { if (secret || ici || !$('feuille').hidden || D.occupe && D.occupe()) return; const l = S.LISTE.filter(x => !combien(x.id)), s = l.find(x => M.memeSol(x.id)) || l[0]; if (!s) return; const t = seul++ || !M.memeSol(s.id) ? s.signe : T.conseil || 'Regarde bien autour de toi : une chose n’est pas à sa place.'; mot(t, 'Y aller', () => { mot(''); M.aller(s.id); }); dire(t); }, 26000); }
  function entrer() { document.body.dataset.ecran = 'jeu'; $('accueil').hidden = true; $('carte').hidden = false; compter(); M.plan(null); ajuster(); M.heros.jouer('salue'); $('toile').focus(); const t = trouves() ? T.revoila : T.marche || 'Touche le sol pour marcher. Glisse pour regarder autour de toi.'; mot(t); dire(t); setTimeout(() => { if (!secret && !ici && $('motTexte').textContent === insecable(t)) mot(''); }, 7000); attendre(); }

  /* ---------- un secret ---------- */
  const minute = (f, ms) => { const j = jeton; suivi.push(setTimeout(() => { if (j === jeton) f(); }, VITE ? Math.min(60, ms) : ms)); };
  function nettoyer() { jeton++; suivi.forEach(clearTimeout); suivi = []; $('geste').innerHTML = ''; $('aide').hidden = true; $('choix').hidden = $('clavier').hidden = true; $('etiq').hidden = $('etiq2').hidden = true; suivre = null; if (D.nettoyer) D.nettoyer(M); }
  function premier(id) { let d = null; try { d = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } const n = d === null || d === undefined ? 0 : d < 8 ? 0 : d < 10.5 ? 1 : 2; if (!fait(id, n)) return n; const r = [0, 1, 2].find(k => !fait(id, k)); return r === undefined ? n : r; }
  function ouvrirSecret(id, n) { M.arret(); clearTimeout(conseil); mot(''); secret = S.LISTE.find(s => s.id === id); $('secret').hidden = false; $('carte').hidden = $('carnet').hidden = true; M.tourner(id); niveau(n === undefined ? premier(id) : n); }
  function quitter() { const id = secret.id; nettoyer(); taire(); secret = null; $('secret').hidden = true; $('carte').hidden = false; compter(); if (D.repos) D.repos(M); M.plan(null); ajuster(); M.heros.jouer('attend'); ici = id; const s = S.LISTE.find(x => x.id === id); const t = combien(id) === 3 ? regle(s, 2).sert : s.signe; mot(t, combien(id) ? 'Y retourner' : s.bouton, () => M.aller(id)); dire(t); attendre(); }
  function niveau(n) { nettoyer(); niv = n; etape = 0; rates = 0; $('sNom').textContent = secret.lieu; $('sNiveaux').innerHTML = [0, 1, 2].map(k => `<button type="button" data-n="${k}" class="${fait(secret.id, k) ? 'fait' : ''}" ${k === n ? 'aria-current="step"' : ''} aria-label="Étape ${k + 1}${fait(secret.id, k) ? ', trouvée' : ''}">${k + 1}</button>`).join(''); M.heros.jouer('attend'); JEUX[secret.id](secret.niveaux[n]); ajuster(); }
  $('sNiveaux').addEventListener('click', e => { const b = e.target.closest('button'); if (b) { son.touche(); niveau(+b.dataset.n); } });
  function demander(t, q) { $('question').textContent = insecable(t); dire(t); if (q) reponse(q); ajuster(); }

  function reponse(q) {
    saisie = ''; rates = 0; if (q.choix) { $('choix').hidden = false; $('choix').innerHTML = q.choix.map(c => `<button type="button" data-v="${c}">${c}${/^c?m$/.test(q.unite) ? '\u00a0' + q.unite : ''}</button>`).join(''); $('choix').onclick = e => { const b = e.target.closest('button'); if (b && !b.disabled) verdict(+b.dataset.v, q, b); }; return; }
    $('clavier').hidden = false; $('clavier').innerHTML = '<output></output>' + '123456789'.split('').concat(['0', '⌫', 'OK']).map(c => `<button type="button" data-c="${c}" class="${c === 'OK' ? 'ok' : ''}" ${c === '⌫' ? 'aria-label="Effacer"' : ''}>${c}</button>`).join(''); const o = $('clavier').querySelector('output'), voir = () => { o.textContent = (saisie || '?') + '\u00a0' + q.unite; o.className = ''; }; voir();
    const taper = c => { if (c === 'OK') { if (saisie) { const v = +saisie; saisie = ''; verdict(v, q, o); } return; } son.touche(); if (c === '⌫') saisie = saisie.slice(0, -1); else if (saisie.length < 4) saisie = (saisie === '0' ? '' : saisie) + c; voir(); };
    $('clavier').onclick = e => { const b = e.target.closest('button'); if (b) taper(b.dataset.c); }; clavierPhysique = c => { if (!$('clavier').hidden && $('feuille').hidden) taper(c); };
  }
  let clavierPhysique = null; addEventListener('keydown', e => { if (!clavierPhysique || !secret) return; if (/^\d$/.test(e.key)) clavierPhysique(e.key); else if (e.key === 'Backspace') clavierPhysique('⌫'); else if (e.key === 'Enter' && document.activeElement.tagName !== 'BUTTON') clavierPhysique('OK'); });
  const noter = juste => { try { if (J && J.resultat) J.resultat(juste); } catch (e) { /* sans joueur */ } };
  function verdict(v, q, e) {
    if (v === q.bon) { if (!rates) noter(true); $('choix').hidden = $('clavier').hidden = true; clavierPhysique = null; if (q.apres) q.apres(); else reussir(); return; }
    if (!rates) noter(false); rates++; son.non(); e.classList.add('non'); if (e.tagName === 'BUTTON') e.disabled = true; M.heros.mine('triste', .9); aider(secret.niveaux[niv].aide);
  }
  function aider(t) { $('aide').textContent = insecable(t); $('aide').hidden = false; dire(t); ajuster(); $('secret').scrollTop = 1e4; }
  function reussir() {
    const s = secret, n = s.niveaux[niv], F = regle(s, niv), neuf = !combien(s.id); partie.faits[s.id + (niv + 1)] = 1; garder(CLE, partie); son.bon(); M.heros.mine('joie', 3); M.heros.jouer('saute'); $('aide').hidden = true; $('question').textContent = 'Oui !'; $('geste').innerHTML = ''; if (D.reussi) D.reussi(M); $('sNiveaux').children[niv].className = 'fait'; ajuster();
    minute(() => { const suite = [0, 1, 2].find(k => !fait(s.id, k)), autre = S.LISTE.find(x => !combien(x.id));
      feuille(`${medaille(s)}<h2>${insecable(neuf ? 'Tu as trouvé ' + s.nom.replace(/^L(?=e|a|’)/, 'l') + ' !' : 'Bravo !')}</h2><p>${insecable(n.histoire)}</p><p class="formule">${insecable(F.formule)}</p><p>${insecable(neuf ? 'C’est dans ton carnet. ' + F.sert : F.sert)}</p><p class="vrai"><b>En vrai.</b> ${insecable(F.vrai)}</p><div class="rang">${suite !== undefined ? `<button type="button" class="gros" data-suite="${suite}" data-focus>Aller plus loin</button>` : ''}<button type="button" class="gros clair" data-promenade>${suite === undefined && !autre ? T.retour : T.suite || 'Continuer la promenade'}</button>${s.lien ? `<a class="gros clair" href="${s.lien[0]}">${s.lien[1]}</a>` : ''}</div>`, 'Secret trouvé', 'trouve'); dire(n.histoire); }, 1700);
  }
  $('page').addEventListener('click', e => { const s = e.target.closest('[data-suite]'); if (s) { fermer(); niveau(+s.dataset.suite); } else if (e.target.closest('[data-promenade]')) { fermer(); quitter(); } });
  let suivre = null;      // les étiquettes posées sur la 3D : [élément, point] à chaque image
  function etiquette(e, t) { e.textContent = t; e.hidden = false; }
  function image() { if (!suivre) return; for (const [e, p] of suivre) { const o = M.ecran(p.x, p.y, p.z), w = e.offsetWidth; e.style.transform = `translate(${Math.max(6, Math.min(innerWidth - w - 6, o.x - w / 2)).toFixed(1)}px, ${Math.max(62, o.y - 40).toFixed(1)}px)`; } }

  /* ---------- ce que les gestes de chaque lieu reçoivent ---------- */
  const E = { $, calme, VITE, demander, reponse, reussir, aider, minute, etiquette, noter, son, note, ajuster, nb, dire, mot, quitter, feuille, fermer, insecable, lire, garder, fait, combien, get secret() { return secret; }, get niv() { return niv; }, get jeton() { return jeton; }, get etape() { return etape; }, set etape(v) { etape = v; }, get rates() { return rates; }, set rates(v) { rates = v; }, get suivre() { return suivre; }, set suivre(v) { suivre = v; } }, JEUX = D.gestes(E);

  $('sortir').onclick = () => { son.touche(); quitter(); }; $('carte').onclick = () => { son.touche(); carte(); }; $('carnet').onclick = () => { son.touche(); carnet(); }; $('redire').onclick = () => dire(dit || $('intro').textContent);
  const marquerSon = () => { $('son').setAttribute('aria-pressed', !muet); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }; marquerSon(); $('son').onclick = () => { muet = !muet; garder(CLE + '-journal', Object.assign(lire(CLE + '-journal'), { muet: muet ? 1 : 0 })); marquerSon(); if (muet) taire(); else son.touche(); };
  addEventListener('resize', () => setTimeout(ajuster, 60)); if (trouves()) $('intro').textContent = insecable(T.trouves ? T.trouves(trouves(), S.LISTE.length) : 'Tu as déjà trouvé ' + trouves() + (trouves() > 1 ? ' secrets' : ' secret') + ' sur ' + TOUS + '. Chaque secret va aussi plus loin.');
  let joueur = null; try { joueur = J && J.possible ? J.actif() : null; } catch (e) { /* sans joueur */ }
  dire($('intro').textContent);   // l'arrivée se dit aussi, pour qui ne lit pas encore
  D.ouvrir($('toile'), joueur || { perso: 'renard', couleur: '#e2543b', tenue: {} }, calme, { pres, touche: id => { if (!secret && $('feuille').hidden) ouvrirSecret(id); }, nom: D.nom, image }).then(m => {
    M = m; if (D.pret) D.pret(m); ajuster(); M.plan(D.vue); M.sec(); M.lancer(); const b = $('entrer'); b.disabled = false; b.textContent = 'Entrer'; b.onclick = () => { son.touche(); entrer(); }; if (/[?&]essai/.test(location.search)) window.__lieu = window.__tour = { M, ouvrirSecret, niveau, etat: () => ({ secret: secret && secret.id, niv, etape }) };
  }).catch(e => { console.error(e); $('intro').textContent = T.sans; $('entrer').hidden = true; });
}
