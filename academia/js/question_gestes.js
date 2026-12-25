/* Académia : la réponse devient l'attaque. Au lieu de choisir parmi quatre boutons, l'enfant fabrique la réponse, et c'est elle qui part
   frapper l'Ombre (lancerBoule). Chaque geste est la notion elle-même :
     nombre    composer un nombre avec des cubes, des barres de dix et des plaques de cent ; dix cubes deviennent une barre ;
     droite    faire sauter le compagnon sur la droite des nombres, depuis le premier terme (additions, soustractions) ;
     fraction  couper une barre d'énergie en parts égales et en remplir ;
     mot       écrire le mot étranger entendu, lettre par lettre, avec son article en allemand ;
     phrase    remettre dans l'ordre les mots de la phrase étrangère qui répond à la situation ;
     et les expériences des sciences et de la logique (js/question_experiences.js).
   La question reste celle du moteur (js/adaptatif.js) : même notion, même niveau, même révision. Un premier essai manqué donne un indice et un
   deuxième essai ; la notion n'est notée réussie qu'au premier. Le combo et le bouclier gardent les boutons, rapides. */
const GESTES_SANS = /^(comparer|ranger|nombres_|doubles|fractions_comparer)/;      // ici, c'est le choix qui est la notion
const ARTICLES_DE = ["der", "die", "das"];
let alterneGeste = 0;
const calculDroite = q => { const m = /^(\d{1,3})\s*([+−-])\s*(\d{1,3})\s*=\s*\?$/.exec(String(q.question || "").trim()); if (!m) return null; const a = +m[1], r = +q.reponse; return Math.abs(r - a) <= 20 && Math.max(a, r) <= 100 ? {a, r} : null; };
// le mot étranger d'une question « Où est « der Löwe » ? » : {article, mot, entier, lang}
function motAEcrire(q){
  const m = motEtranger(q); if (!m) return null; const d = /^(?:(der|die|das|den|dem|de|the|a|an)\s+|(d['’])\s*)(.+)$/i.exec(m.mot), article = d ? d[1] || d[2] : "", mot = d ? d[3] : m.mot;
  // l'image doit montrer le mot lui-même : ni le jour d'avant, ni sa propre orthographe
  if (/\b(avant|après|contraire|commence|manque)\b|^Qu'est-ce qui est/i.test(q.question) || String(q.reponse).toLowerCase().includes(mot.toLowerCase())) return null;
  if (!/^[\p{L}]{3,10}$/u.test(mot) || !(m.lang === "lb" ? couvertLb(m.mot) : aSaVoix(m.mot, m.lang))) return null;
  return {article, mot, entier: m.mot, lang: m.lang};
}
// le geste qui convient à cette question, ou null (les boutons)
function gestePour(q, action){
  const p = P(); if (TEST || !p || !q || estForme(q) || estVraiFaux(q) || GESTES_SANS.test(q.notion || "")) return null;
  if (q.exp) return q.exp.type;      // une expérience (js/question_experiences.js)
  const r = String(q.reponse), petit = p.age <= 5; let g = null;
  if (suiteAContinuer(q)) g = "suite";
  else if (/^[1-9]\d{0,2}$/.test(r) && q.matiere === "maths") { const c = calculDroite(q), n = +r, touches = [...r].reduce((s, x) => s + +x, 0); g = petit ? n <= 10 ? "nombre" : null : c && alterneGeste % 2 ? "droite" : touches <= 20 ? "nombre" : c ? "droite" : null; }
  else if (/^[1-9]\/([2-9]|1[0-2])$/.test(r) && q.matiere === "maths") g = "fraction";
  else if (/_phrases$/.test(q.notion || "") && /^\S+( \S+){1,6}$/.test(r) && p.age >= 7) g = "phrase";
  else if (p.age >= 7 && (q.langue || "fr") !== "fr" && ((p.maitrise[q.notion] || {}).ok || 0) >= 2 && motAEcrire(q)) g = "mot";
  if (!g) return null;
  alterneGeste++; return action === "massive" || alterneGeste % 2 ? g : null;      // la frappe massive toujours, l'attaque rapide une fois sur deux
}

function poserGeste(panneau, q, geste, {titre = ""} = {}){
  return new Promise(fin => {
    const p = P(), petit = p.age <= 5, t0 = Date.now(), lang = q.langue || "fr", boite = el("div", "question geste g-" + geste), haut = el("div", "q-haut"), tete = el("div", "q-tete"), tt = el("p", "titre-bouclier");
    window.__q = q; window.__geste = geste; window.__qn = (window.__qn || 0) + 1;
    ecrireIcones(tt, titre); tete.append(tt);
    const ligne = el("div", "q-enonce"), ecoute = el("button", "ecouter"), enonce = el("p", "enonce"), M = geste === "mot" ? motAEcrire(q) : null;
    ecoute.append(iconeDom("haut_parleur")); ecoute.setAttribute("aria-label", "Écouter");
    const texte = M ? "Écoute, et écris le mot !" : enonceGeste(q);
    if (/[\d?]\/\d/.test(texte) && typeof ecrireTexteQ === "function") ecrireTexteQ(enonce, typo(texte)); else enonce.textContent = typo(texte);
    if (enonce.textContent.length <= 16) enonce.classList.add("courte");
    ligne.append(ecoute, enonce); haut.append(tete, ligne);
    const zone = el("div", "g-zone"), aide = el("p", "g-aide"), bas = el("div", "g-bas"), lancer = el("button", "moyen vert g-lancer");
    lancer.append(iconeDom("fusee"), " Lancer !"); aide.setAttribute("aria-live", "polite"); boite.append(haut);
    const vis = !M && geste !== "suite" && dessinVisuel(q); if (vis) boite.append(vis);
    boite.append(zone, aide, bas); panneau.innerHTML = ""; panneau.classList.remove("cache", "choix", "haute"); panneau.scrollTop = 0; panneau.append(boite);
    let essai = 1, fini = false, touche = false;
    const J = {q, zone, bas, lancer, petit, M, dit: t => { if (petit) dire(t); }, pret: ok => { lancer.disabled = !ok; }, aide: t => { aide.textContent = affiche(t); }, touche: () => { if (!touche) { touche = true; taire(); } }};
    const jeu = {nombre: gNombre, droite: gDroite, fraction: gFraction, mot: gMot, phrase: gPhrase, ...GESTES_PLUS}[geste](J);
    lancer.disabled = true; if (!lancer.isConnected) bas.append(lancer);
    J.aide(jeu.consigne);
    const lire = () => { touche = false; suiteDeVoix(jeu.dits ? jeu.dits() : M ? [() => dire("Écoute, et écris le mot !"), () => malgreSilence(dire(M.entier, M.lang, {lent: true}))] : [() => dire(enonceGeste(q) === q.question ? q.dire || q.question : enonceGeste(q), lang), ...(gestesDits[geste] ? [] : [() => dire(jeu.consigne)])]).then(() => { gestesDits[geste] = true; }); };
    ecoute.onclick = () => { son("bouton"); if (M) dire(M.entier, M.lang, {lent: true}); else lire(); };
    if (fileRedit) apresFile().then(() => { if (!fini) lire(); }); else lire();
    // tout tient sans défiler : le panneau monte un peu sur l'arène quand il le faut
    const tenir = () => { if (!boite.isConnected) return removeEventListener("resize", tenir); if (vis && typeof ajusterFiguresQ === "function") ajusterFiguresQ(panneau); if (panneau.scrollHeight > panneau.clientHeight + 1) panneau.classList.add("haute"); };
    J.ajuster = tenir; tenir(); addEventListener("resize", tenir); setTimeout(tenir, 350);
    lancer.onclick = () => {
      if (fini || lancer.disabled) return; const v = jeu.valeur(), juste = jeu.juste(v), ms = Date.now() - t0; if (jeu.essayer) jeu.essayer(v, juste);
      if (typeof noterJournal === "function") noterJournal("question", {id: q.id || null, n: q.notion || null, m: q.matiere || null, niv: q.niveau || null, j: juste, r: String(v).slice(0, 40), ms, g: geste, e: essai});
      if (juste) {
        fini = true; erreurAvant = false; sfx.juste(); boite.classList.add("gagne"); lancer.disabled = true;
        const [x, y] = centre(jeu.cible ? jeu.cible() : zone);
        jaillir(x, y, {pieces: ["etincelle", "etoile_p", "etincelle_p"], n: 12, angle: [0, 360], gravite: 240, vitesse: [130, 260], taille: [14, 26], duree: [600, 900]});
        const plus = jeu.bravo && jeu.bravo(v); J.aide(plus || "Bravo !");
        if (M) redire([() => dire(M.entier, M.lang)]); else if (geste === "phrase") redire([() => dire(q.reponse, q.oreille || langueDe(q))]); else if (plus) redire([() => dire(plus)]); else if (/=\s*\?$/.test(q.question)) redire([() => dire(String(q.reponse) + " !")]); else taire();
        return setTimeout(() => fin({juste: true, ms, essai: jeu.essais ? 1 : essai, geste, depuis: [x, y], boule: jeu.boule ? jeu.boule(v) : String(v)}), q.exp ? 2300 : plus ? 1500 : 650);
      }
      sfx.faux(); zone.classList.remove("non"); void zone.offsetWidth; zone.classList.add("non");
      if (essai < (jeu.essais || 2)) { essai++; const t = jeu.indice(v); J.aide(t); direMixte(t, q); return; }
      // deux essais : la réponse se montre, avec son explication
      fini = true; erreurAvant = true; lancer.remove(); boite.classList.add("corrige"); jeu.montrer(); zone.inert = true;
      const t = el("div", "explication"), b = el("b"), bonne = jeu.bonne ? jeu.bonne() : `La bonne réponse est ${M || geste === "phrase" ? `« ${M ? M.entier : q.reponse} »` : q.reponse}.`; b.textContent = typo(bonne); t.append(b);
      if (q.explication) { const l = el("p"); l.textContent = typo(q.explication); t.append(l); }
      const ok = el("button", "moyen vert", "J'ai compris"); ok.append(iconeDom("pouce")); ok.onclick = () => { son("bouton"); taire(); fin({juste: false, ms, essai: 2, geste}); };
      aide.replaceWith(t); bas.replaceChildren(ok); tenir(); ok.scrollIntoView({block: "nearest"}); direMixte(bonne + (q.explication ? " " + q.explication : ""), {...q, langue: M ? M.lang : geste === "phrase" ? langueDe(q) : q.exp && q.exp.langue || lang});
    };
  });
}
const gestesDits = {};
// « Où reste-t-il sept huitièmes de la pizza ? » se choisit ; ici, on les fabrique
const enonceGeste = q => q.exp && q.exp.type === "ombre" ? {courte: "Fais une ombre toute courte !", gauche: "Fais une longue ombre vers la gauche !", droite: "Fais une longue ombre vers la droite !"}[q.exp.v] : q.exp && q.exp.type === "levier" ? "Soulève le rocher !" : q.exp && q.exp.texte ? q.exp.texte : String(q.question).replace(/^Où reste-t-il (.+) de la pizza \?$/, "Fabrique $1 !");
const langueDe = q => q.oreille || {anglais: "en", allemand: "de", luxembourgeois: "lb"}[q.matiere] || "fr";
const pluriel = (n, m) => `${n} ${m}${n > 1 ? "s" : ""}`;

/* ---------- composer un nombre ---------- */
function gNombre(J){
  const but = +J.q.reponse, ran = but >= 100 ? [100, 10, 1] : but > 10 ? [10, 1] : [1], n = {100: 0, 10: 0, 1: 0}, noms = {100: "centaine", 10: "dizaine", 1: "unité"};
  const total = () => n[100] * 100 + n[10] * 10 + n[1], tas = el("div", "g-tas"), somme = el("output", "g-somme"); J.zone.append(tas, somme);
  const colonnes = {}; for (const k of ran) { const c = el("div", "g-col k" + k); colonnes[k] = c; tas.append(c); }
  if (ran.length === 1) tas.classList.add("dix");
  const peindre = (k, neuf) => {
    const c = colonnes[k]; while (c.children.length > n[k]) c.lastChild.remove();
    while (c.children.length < n[k]) { const b = el("button", "g-bloc k" + k); b.setAttribute("aria-label", `Enlever ${k === 1 ? "un cube" : k === 10 ? "une barre de dix" : "une plaque de cent"}`); b.onclick = () => { if (!n[k]) return; J.touche(); n[k]--; ton([240], .09); maj(k); }; if (neuf) b.classList.add("neuf"); c.append(b); }
  };
  const maj = (k, neuf) => { if (k) peindre(k, neuf); somme.textContent = total(); J.pret(total() > 0); };
  const boutons = el("div", "g-boutons");
  for (const k of ran) {
    const b = el("button", "g-plus k" + k); b.append(el("span", "g-bloc k" + k), `+${k}`); b.setAttribute("aria-label", `Ajouter ${k}`); boutons.append(b);
    b.onclick = () => {
      J.touche(); if (k === 1 && ran.length === 1 && n[1] >= 10 || k !== 1 && n[k] >= 9) return; n[k]++; ton([262 * Math.pow(1.0595, Math.min(24, n[k] * (k === 1 ? 1 : 2)))], .1); maj(k, true); J.dit(String(total()));
      if (k === 1 && ran.length > 1 && n[1] >= 10) {      // l'échange : dix cubes font une barre
        const c = colonnes[1]; c.classList.add("echange"); [...boutons.children].forEach(z => { z.disabled = true; });
        setTimeout(() => { c.classList.remove("echange"); n[1] -= 10; peindre(1); n[10]++; maj(10, true); if (n[10] >= 10 && ran.includes(100)) { n[10] -= 10; peindre(10); n[100]++; maj(100, true); } ton([523, 784], .14); J.aide("10 unités = 1 dizaine !"); [...boutons.children].forEach(z => { z.disabled = false; }); }, 480);
      }
    };
  }
  J.bas.append(boutons, J.lancer); maj();
  return {consigne: ran.length === 1 ? "Mets le bon nombre de cubes, puis lance !" : ran.length === 2 ? "Fabrique le nombre avec des dizaines et des unités, puis lance !" : "Fabrique le nombre avec des centaines, des dizaines et des unités, puis lance !",
    valeur: total, juste: v => v === but, cible: () => somme,
    indice: v => {
      const debut = v < but ? "Il en manque ! " : "Il y en a trop ! ", f = /^(\d{1,2})\s*×\s*(\d{1,2})\s*=\s*\?$/.exec(String(J.q.question || "").trim());
      if (!f || +f[1] > 10 || +f[2] > 10 || J.zone.querySelector(".g-rangees")) return debut + (J.q.indice || "Compte encore une fois.");
      // une multiplication se voit : tant de rangées de tant de points
      const g = el("div", "g-rangees"); for (let i = 0; i < +f[1]; i++) { const l = el("div"); l.innerHTML = "<i></i>".repeat(+f[2]); g.append(l); } J.zone.prepend(g); J.zone.classList.add("avec-rangees"); J.ajuster();
      return `${debut}Regarde : ${pluriel(+f[1], "rangée")} de ${f[2]}. Compte de ${f[2]} en ${f[2]} !`;
    },
    bravo: () => ran.length > 1 && but > 10 ? `${but}, c'est ${ran.filter(k => n[k]).map(k => pluriel(n[k], noms[k])).join(" et ")} !` : "",
    montrer: () => { n[100] = Math.floor(but / 100); n[10] = ran.includes(10) ? Math.floor(but % 100 / 10) : 0; n[1] = ran.includes(10) ? but % 10 : but; ran.forEach(k => peindre(k)); maj(); J.zone.classList.add("montre"); }};
}

/* ---------- sauter sur la droite des nombres ---------- */
function gDroite(J){
  const {a, r} = calculDroite(J.q), haut = Math.max(a, r), basN = Math.min(a, r), lo = haut <= 20 ? 0 : Math.max(0, Math.floor((basN - 3) / 10) * 10), hi = haut <= 10 ? 10 : Math.max(lo + 20, Math.ceil((haut + 3) / 10) * 10), pas = hi - lo;
  let v = a; const cadre = el("div", "g-axe"), W = 1000, X = n => 45 + (n - lo) / pas * (W - 90), Y = 118; cadre.tabIndex = 0; cadre.setAttribute("role", "slider"); cadre.setAttribute("aria-label", "La droite des nombres"); cadre.setAttribute("aria-valuemin", lo); cadre.setAttribute("aria-valuemax", hi);
  const nom = n => pas <= 10 || (innerWidth > 700 && pas <= 20) || n % 5 === 0;
  let traits = ""; for (let n = lo; n <= hi; n++) traits += `<path d="M${X(n)} ${Y - (n % 10 ? n % 5 ? 11 : 16 : 22)}V${Y + (n % 10 ? 8 : 14)}" stroke-width="${n % 10 ? 4 : 7}"/>`;
  cadre.innerHTML = `<svg viewBox="0 0 ${W} 135" preserveAspectRatio="none" aria-hidden="true"><g stroke="var(--encre)" stroke-linecap="round" fill="none"><path d="M20 ${Y}H980" stroke-width="7"/>${traits}</g><path class="sauts" fill="none" stroke="#EF6A3A" stroke-width="6" stroke-linecap="round"/></svg><div class="g-noms"></div>`;
  const noms = cadre.querySelector(".g-noms"); for (let n = lo; n <= hi; n++) if (nom(n)) { const s = el("span"); s.textContent = n; s.style.left = X(n) / 10 + "%"; if (n === a) s.className = "depart"; noms.append(s); }
  const ami = el("div", "g-ami"); ami.append(spriteCompagnon(actif(), 58)); cadre.append(ami); J.zone.append(cadre);
  const maj = () => {
    ami.style.left = X(v) / 10 + "%"; cadre.setAttribute("aria-valuenow", v); let d = ""; const s = Math.sign(v - a); for (let n = a; n !== v; n += s) d += `M${X(n)} ${Y - 14}Q${(X(n) + X(n + s)) / 2} ${Y - 14 - Math.min(52, W / pas * 1.1)} ${X(n + s)} ${Y - 14}`;
    cadre.querySelector(".sauts").setAttribute("d", d); J.pret(v !== a);
  };
  const aller = n => { n = Math.max(lo, Math.min(hi, n)); if (n === v) return; J.touche(); v = n; ton([262 * Math.pow(1.0595, Math.min(24, Math.abs(v - a)))], .07); maj(); };
  let tient = false; const lire = e => { const c = cadre.getBoundingClientRect(); aller(Math.round(lo + ((e.clientX - c.left) / c.width * W - 45) / (W - 90) * pas)); };
  cadre.addEventListener("pointerdown", e => { tient = true; try { cadre.setPointerCapture(e.pointerId); } catch (_) { /* déjà levé */ } lire(e); }); cadre.addEventListener("pointermove", e => { if (tient) lire(e); });
  for (const n of ["pointerup", "pointercancel"]) cadre.addEventListener(n, () => { tient = false; });
  cadre.addEventListener("keydown", e => { const k = {ArrowRight: 1, ArrowLeft: -1}[e.key]; if (k) { e.preventDefault(); aller(v + k); } });
  const pasB = el("div", "g-boutons"); for (const [t, k, l] of [["−1", -1, "Un pas en arrière"], ["+1", 1, "Un pas en avant"]]) { const b = el("button", "g-plus pas"); b.textContent = t; b.setAttribute("aria-label", l); b.onclick = () => aller(v + k); pasB.append(b); }
  J.bas.append(pasB, J.lancer); maj(); const nomA = nomCompagnon(actif());
  return {consigne: `${nomA} part de ${a}. Fais-le sauter jusqu'au résultat, puis lance !`, valeur: () => v, juste: x => x === r, cible: () => ami, indice: x => `Pas tout à fait : ${x < r ? "va plus loin" : "tu es allé trop loin"} ! Pars de ${a} et compte les sauts.`, montrer: () => { v = r; maj(); }};
}

/* ---------- couper et remplir ---------- */
function gFraction(J){
  const [rn, rd] = J.q.reponse.split("/").map(Number); let d = 2, plein = new Set(); const barre = el("div", "g-barre"), dit = el("output", "g-somme"); J.zone.append(barre, dit);
  // « égale à 1/4 » : le modèle reste au-dessus, et le recopier ne suffit pas
  const m = /égale à (\d+)\/(\d+)/.exec(J.q.question), modele = m && [+m[1], +m[2]], copie = v => modele && v === modele.join("/");
  if (modele) { const b = el("div", "g-barre modele"); for (let i = 0; i < modele[1]; i++) b.append(el("span", "g-part" + (i < modele[0] ? " pleine" : ""))); J.zone.prepend(b); }
  const ecrire = () => { if (typeof ecrireTexteQ === "function") { dit.textContent = ""; ecrireTexteQ(dit, `${plein.size}/${d}`); } else dit.textContent = `${plein.size}/${d}`; J.pret(plein.size > 0); };
  const maj = () => { barre.replaceChildren(...Array.from({length: d}, (_, i) => { const b = el("button", "g-part" + (plein.has(i) ? " pleine" : "")); b.setAttribute("aria-label", `Part ${i + 1} sur ${d}`); b.setAttribute("aria-pressed", String(plein.has(i))); b.onclick = () => { J.touche(); if (plein.has(i)) plein.delete(i); else plein.add(i); ton([330 + 60 * plein.size], .1); b.classList.toggle("pleine"); b.setAttribute("aria-pressed", String(plein.has(i))); ecrire(); }; return b; })); ecrire(); };
  const couper = k => { const n = Math.max(2, Math.min(12, d + k)); if (n === d) return; J.touche(); d = n; plein = new Set([...plein].filter(i => i < d)); ton([k > 0 ? 440 : 300], .08); maj(); };
  const c = el("div", "g-boutons"); for (const [t, k, l] of [["− de parts", -1, "Couper en moins de parts"], ["+ de parts", 1, "Couper en plus de parts"]]) { const b = el("button", "g-plus pas"); b.textContent = t; b.setAttribute("aria-label", l); b.onclick = () => couper(k); c.append(b); }
  J.bas.append(c, J.lancer); maj();
  return {consigne: modele ? "Coupe la barre autrement, et remplis la même longueur, puis lance !" : "Coupe la barre en parts égales, remplis les bonnes parts, puis lance !", valeur: () => `${plein.size}/${d}`, juste: v => { const [n, m] = v.split("/").map(Number); return n * rd === rn * m && !copie(v); }, cible: () => barre,
    indice: v => copie(v) ? `${v}, c'est le modèle ! Trouve la même longueur avec plus de parts.` : modele ? "Regarde le modèle : les deux longueurs doivent être pareilles." : d % rd ? "Regarde bien : en combien de parts égales est-ce coupé ?" : "Le nombre de parts est bon. Combien faut-il en remplir ?",
    bravo: v => modele ? `${v} et ${modele.join("/")}, c'est la même quantité !` : v !== J.q.reponse ? `${v} et ${J.q.reponse}, c'est la même quantité !` : `${pluriel(plein.size, "part")} sur ${d} !`, montrer: () => { d = rd; plein = new Set(Array.from({length: rn}, (_, i) => i)); maj(); }};
}

/* ---------- écrire un mot, ranger une phrase ---------- */
const valTuile = b => b.dataset.v || b.textContent;      // une tuile habillée d'une image garde sa valeur
const melangees = l => { const r = [...l]; for (let k = 0; k < 6; k++) { for (let i = r.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [r[i], r[j]] = [r[j], r[i]]; } if (r.slice(0, l.length).join("") !== l.join("")) break; } return r; };
// des tuiles qui montent dans la ligne, une à une ; toucher une tuile posée la reprend
function tuiles(J, justes, enPlus, apres){
  const place = el("div", "g-ligne"), choix = el("div", "g-tuiles"), pose = [];
  const t = melangees([...justes, ...enPlus]).map(x => { const b = el("button", "g-tuile"); b.textContent = x; b.onclick = () => { J.touche(); const i = pose.indexOf(b); if (i >= 0) { pose.splice(i, 1); choix.append(b); ton([260], .08); } else { if (pose.length >= justes.length) return; pose.push(b); place.append(b); ton([392 * Math.pow(1.06, pose.length)], .09); } maj(); }; choix.append(b); return b; });
  const maj = () => { place.style.setProperty("--reste", justes.length - pose.length); place.querySelectorAll(".g-trou").forEach(x => x.remove()); for (let i = pose.length; i < justes.length; i++) place.append(el("span", "g-trou")); apres(pose.length === justes.length); };
  return {place, choix, maj, lire: () => pose.map(valTuile), bons: () => { let i = 0; while (i < pose.length && valTuile(pose[i]) === justes[i]) i++; return i; },
    montrer: () => { pose.length = 0; for (const x of justes) { const b = t.find(z => valTuile(z) === x && !pose.includes(z)); pose.push(b); place.append(b); } t.filter(z => !pose.includes(z)).forEach(z => z.remove()); maj(); }};
}
function gMot(J){
  const {article, mot, lang} = J.M, L = [...mot], genre = lang === "de" && ARTICLES_DE.includes(article.toLowerCase()), image = el("div", "g-image"), c = contenuReponse(J.q.reponse, J.q, false); image.append(c.contenu); let art = genre ? null : article;
  const autres = P().age >= 9 ? [..."aeioustrnl"].filter(x => !L.includes(x)).sort(() => Math.random() - .5).slice(0, 2) : [];
  const T = tuiles(J, L, autres, ok => { plein = ok; J.pret(ok && art !== null); }); let plein = false; const rang = el("div", "g-rang");
  if (genre) { const g = el("div", "g-articles"); for (const a of ARTICLES_DE) { const b = el("button", "g-article " + a); b.textContent = a; b.onclick = () => { J.touche(); art = a; ton([440], .08); [...g.children].forEach(z => z.classList.toggle("pris", z === b)); J.pret(plein); }; g.append(b); } J.zone.append(image, g); }
  else { J.zone.append(image); if (article) { const s = el("span", "g-fixe"); s.textContent = article; rang.append(s); } }
  rang.append(T.place); J.zone.append(rang, T.choix); J.bas.append(J.lancer); T.maj();
  return {consigne: genre ? "Choisis der, die ou das, puis pose les lettres dans l'ordre !" : "Pose les lettres dans l'ordre, puis lance !", valeur: () => (genre ? art + " " : "") + T.lire().join(""), juste: v => v === (genre ? article + " " : "") + mot, cible: () => rang, boule: () => mot,
    indice: () => { const n = T.bons(); return genre && n === L.length ? "Le mot est bien écrit. Change son petit mot : der, die ou das ?" : n ? `Les ${n > 1 ? n + " premières lettres sont bonnes" : "débuts sont bons"}. Écoute encore le mot !`.replace("Les débuts sont bons", "La première lettre est bonne") : "Écoute encore : par quel son commence-t-il ?"; },
    montrer: () => { T.montrer(); const b = J.zone.querySelector(".g-article." + article); if (b) { J.zone.querySelectorAll(".g-article").forEach(z => z.classList.toggle("pris", z === b)); } }};
}
function gPhrase(J){
  const mots = J.q.reponse.split(" "), autres = P().age >= 9 ? [...new Set((J.q.distracteurs || []).flatMap(d => d.split(" ")))].filter(x => !mots.includes(x)).slice(0, 2) : [], T = tuiles(J, mots, autres, ok => J.pret(ok));
  J.zone.append(T.place, T.choix); J.zone.classList.add("mots"); J.bas.append(J.lancer); T.maj();
  return {consigne: "Range les mots pour faire la phrase, puis lance !", valeur: () => T.lire().join(" "), juste: v => v === J.q.reponse, cible: () => T.place, boule: () => J.q.reponse, montrer: T.montrer,
    indice: () => { const n = T.bons(); return n ? `C'est bon jusqu'à « ${mots.slice(0, n).join(" ")} ». Change la suite !` : `La phrase commence par « ${mots[0]} ».`; }};
}

/* ---------- la réponse vole jusqu'à l'Ombre ---------- */
function lancerBoule(texte, [x0, y0], [x1, y1]){
  const t = String(texte || ""); if (TEST || calme() || !t || t.length > 26) return Promise.resolve();
  const b = el("div", "boule-reponse"); if (/^\d+\/\d+$/.test(t) && typeof ecrireTexteQ === "function") ecrireTexteQ(b, t); else { b.textContent = t; iconiser(b); }
  document.body.append(b); ton([330, 440, 587, 784], .07, "triangle", .14); const mx = (x0 + x1) / 2, my = Math.max(60, Math.min(y0, y1) - 70), at = (x, y, s) => `translate(${x}px, ${y}px) translate(-50%, -50%) scale(${s})`;
  const a = b.animate([{transform: at(x0, y0, .5), opacity: .4}, {transform: at(x0, y0 - 24, 1.25), opacity: 1, offset: .3}, {transform: at(mx, my, 1.1), offset: .62}, {transform: at(x1, y1, .75), opacity: 1}], {duration: 820, easing: "cubic-bezier(.45,.05,.6,1)"});
  return Promise.race([a.finished.catch(() => {}), wait(1100)]).then(() => { b.remove(); jaillir(x1, y1, {pieces: ["etoile", "etincelle"], n: 12, angle: [0, 360], gravite: 300, vitesse: [160, 340], taille: [14, 26], duree: [400, 700]}); });
}
