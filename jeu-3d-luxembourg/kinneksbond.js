import { ouvrir, V } from './monde-kinneksbond.js?v=1';
import { jouer } from '../joueurs/secrets3d.js?v=3';
const S = window.Secrets; let M = null;
jouer({ cle: 'luxembourg-v1', S, dessins: {}, planche: () => '', ouvrir, vue: { c: V(-72, 4, 96), d: V(-.35, .75, 1), l: 105, h: 78, f: 36 }, gestes: () => ({}), pret: m => { M = m; }, repos: () => {}, nettoyer: () => {}, mots: { plan: 'Le campus', retour: 'Retour', revoila: 'Te revoilà !', sans: 'Sans 3D' } });
