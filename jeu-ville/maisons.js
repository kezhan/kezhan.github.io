/* The houses of the city: one theme each, a guide, a colour; and which games to hang on the walls for someone of this age. The games themselves come from jeux/monde.js and ile-des-jeux/jeux.js. */
import { AGES } from './ages.js';
import { LIENS, SANS } from './liens-jeux.js?v=1';
export const MAISONS = {
  defis: { nom: 'La maison des défis', court: 'Défis', c: '#c2410c', guide: 'ninja', mot: 'Bienvenue ! Ici, on parie, on se trompe, et on recommence. Surtout la partie du milieu.' },
  lettres: { nom: 'La maison des mots', court: 'Lire et écrire', c: '#3f78cf', guide: 'lina', mot: 'Chut… les livres dorment. Enfin, ils font semblant : ils attendent que tu les ouvres.' },
  nombres: { nom: 'La maison des nombres', court: 'Compter', c: '#d9601e', guide: 'alkhwarizmi', mot: 'Entre ! Tu es le visiteur numéro 1. Et aussi le numéro 2, si tu reviens.' },
  village: { nom: 'La maison de tous', court: 'Vivre ensemble', c: '#a8452a', guide: 'sami', mot: 'Ici, on cuisine, on éteint des feux et on se dit bonjour. Pas en même temps, si possible.' },
  langues: { nom: 'La maison des langues', court: 'Langues', c: '#c43a33', guide: 'mei', mot: 'Hello, hallo, hola, nǐ hǎo ! Tu as déjà compris quatre langues, et tu viens d’entrer.' },
  voyages: { nom: 'La maison des voyages', court: 'Voyager', c: '#1f7fb5', guide: 'pharaon', mot: 'J’ai fait un long voyage pour venir. Surtout dans le temps. Et mes bandages grattent.' },
  bouger: { nom: 'La maison des sorties', court: 'Sortir', c: '#2f8f5b', guide: 'tom', mot: 'La bonne maison pour ceux qui n’aiment pas rester à la maison !' },
  logique: { nom: 'La maison des énigmes', court: 'Réfléchir', c: '#7657c4', guide: 'galois', mot: 'Tout ce que je dis ici est faux. Réfléchis bien à cette phrase, puis choisis un jeu.' },
  musique: { nom: 'La maison de la musique', court: 'Musique', c: '#a13f8e', guide: 'lina', mot: 'Le piano est accordé, le public est debout. Bon, c’est parce qu’il manque des chaises.' },
  creer: { nom: 'La maison des artistes', court: 'Créer', c: '#b87400', guide: 'mei', mot: 'Si ça dépasse, on dit que c’est exprès. C’est tout le secret de l’art moderne.' },
  sport: { nom: 'La maison du sport', court: 'Sport', c: '#c2410c', guide: 'tom', mot: 'Échauffement obligatoire : lève un sourcil. Maintenant l’autre. Parfait, tu es prêt !' },
  nature: { nom: 'La maison de la nature', court: 'Nature', c: '#2f8a3c', guide: 'sami', mot: 'Le dinosaure est là depuis longtemps, mais il est très calme. Entre.' },
  labos: { nom: 'La maison des expériences', court: 'Les labos', c: '#4f63c9', guide: 'curie', mot: 'Règle numéro un : on observe. Règle numéro deux : on ne goûte pas.' },
  sciences: { nom: 'La maison des sciences', court: 'Sciences', c: '#1f8178', guide: 'newton', mot: 'Attention à la tête ! Il y a un pommier, et je connais ce genre d’arbre.' }
};
const EN_PLUS = { defis: ['jeu-quantique', 'jeu-argent', 'jeu-persuasion', 'jeu-saveurs', 'jeu-chances', 'jeu-sommeil', 'jeu-defi', 'jeu-enquetes', 'jeu-foire', 'jeu-philo', 'jeu-tresor', 'jeu-hasard', 'jeu-echecs', 'jeu-olympiades', 'jeu-experiences', 'jeu-programme'], sciences: ['jeu-quantique', 'jeu-saveurs', 'jeu-sommeil', 'jeu-pomme', 'jeu-chimie', 'jeu-vivant', 'jeu-son'], nature: ['jeu-terre', 'jeu-vivant'], sport: ['jeu-corps', 'jeu-sante', 'jeu-rythmes'], nombres: ['jeu-argent', 'jeu-chances', 'jeu-foire', 'jeu-algebre'], village: ['jeu-persuasion', 'jeu-habiter', 'jeu-philo'], lettres: ['jeu-raconter', 'jeu-recits'], logique: ['jeu-algebre', 'jeu-enquetes', 'jeu-notions'], bouger: ['jeu-habiter', 'jeu-tour-du-monde'] };
// what a grown-up may like, best first
const GRANDS = 'jeu-quantique jeu-argent jeu-persuasion jeu-saveurs jeu-chances jeu-sommeil jeu-notions jeu-philo jeu-decouvertes jeu-foire jeu-enquetes jeu-pomme jeu-chimie jeu-terre jeu-vivant jeu-algebre jeu-riviere jeu-gazette jeu-frise jeu-son jeu-grandes-oeuvres jeu-habiter jeu-origines jeu-echecs partitions jeu-carnet-musique jeu-grandes-musiques jeu-village jeu-langues jeu-chinois jeu-espagnol jeu-allemand jeu-orthographe jeu-codes jeu-circuits jeu-3d-luxembourg jeu-3d-tour jeu-3d-parthenon jeu-3d-notredame jeu-spectacle jeu-3d-sentier jeu-notes jeu-mythes jeu-regards jeu-films jeu-scene jeu-studio jeu-karate jeu-braille jeu-defi jeu-cristaux jeu-internet jeu-olympiades jeu-3d-globe jeu-planetes jeu-lumiere jeu-metro jeu-aeroport jeu-atelier-robot jeu-raconter jeu-recits'.split(' ');
// how well a game suits an age: 0 is best, below 7 it suits
const fiche = d => { const f = window.ILE_DES_JEUX.jeux.find(j => j.dossier === d); return f && { d, titre: f.titre, texte: f.texte, image: '../jeux/apercus/' + (d === 'calendriers-avent' ? 'vaisseau' : d) + '.jpg' }; };
const note = (d, i, age) => { if (age >= 16) { const g = GRANDS.indexOf(d); return g < 0 ? 200 + i - (AGES[d] || [0, 0])[1] : g; } const [a, b] = AGES[d] || [5, 9]; return (age < a ? (a - age) * 6 : age > b + 2 ? (age - b - 2) * 3 : 0) + i * .1; };
export const convient = (d, age) => age >= 16 ? GRANDS.includes(d) : note(d, 0, age) < 7;
const ranger = (l, age, plus) => l.map((d, i) => [note(d, i, age), fiche(d)]).filter(x => x[1]).sort((a, b) => a[0] - b[0]).map(x => plus ? plus(x[1]) : x[1]);
export function jeuxDe(maison, age) { return ranger([...((window.MONDE.ilots.find(i => i.id === maison) || {}).jeux || []), ...(EN_PLUS[maison] || [])].filter((d, i, l) => l.indexOf(d) === i), age); }
// the games of a real place, each with the sentence that leads to it (liens-jeux.js)
export function jeuxIci(genre, age) { const L = LIENS[genre] || {}; return ranger(Object.keys(L), age, j => Object.assign(j, { mot: L[j.d] })); }
// every game of the site, theme by theme: [[the name of the theme, its games], …]
export function tousLesJeux(age) { const l = window.MONDE.ilots.map(i => [i.nom, i.jeux]), la = l.flatMap(q => q[1]); l.push(['Et aussi', window.ILE_DES_JEUX.jeux.map(j => j.dossier).filter(d => !la.includes(d))]); return l.map(([nom, q]) => [nom, ranger(q.filter(d => !SANS[d]), age)]).filter(q => q[1].length); }
// the games that suit this age, one theme after the other, so that the first ones are of all kinds
export function pourAge(age) { const l = tousLesJeux(age).map(q => q[1].filter(j => convient(j.d, age))), r = []; if (age >= 16) return ranger(GRANDS.filter(d => !SANS[d]), age); for (let i = 0; l.some(q => q[i]); i++) l.forEach(q => { if (q[i] && !r.some(j => j.d === q[i].d)) r.push(q[i]); }); return r; }
