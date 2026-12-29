/* The people of the city: the heroes of joueurs/heros3d.js, who can also walk and run here (modeles/marche.glb: KayKit moves, CC0).
 *   const p = await passant('einstein') ; p.objet ; p.va(speed) ; p.geste('Waving') ; p.temps(dt) */
import { heros } from '../joueurs/heros3d.js';
import { entier } from '../joueurs/entier3d.js';
import { THREE, tache } from '../joueurs/promenade3d.js';
import { GLTFLoader } from '../ile-des-jeux/lib/GLTFLoader.js';
let marche = null; const memo = {}, T = .78;
export function passant(nom) { return memo[nom] || (memo[nom] = faire(nom).catch(e => { delete memo[nom]; throw e; })); }
async function faire(nom) {
  marche = marche || new GLTFLoader().loadAsync(new URL('modeles/marche.glb', import.meta.url).href); const [h, m] = await Promise.all([heros(nom), marche]), g = new THREE.Group(), mx = new THREE.AnimationMixer(h.objet), a = {}; m.animations.forEach(x => { a[x.name] = mx.clipAction(x); });
  h.objet.scale.multiplyScalar(T); h.objet.traverse(x => { x.castShadow = false; }); g.add(h.objet, tache(.55)); let en = null; const met = n => { if (n === en) return; if (en) a[en].fadeOut(.18); if (n) a[n].reset().fadeIn(.18).play(); else mx.stopAllAction(); en = n; };
  return { nom, objet: g, haut: 1.75, geste: n => { met(null); h.geste(n, 1); }, assis: oui => met(oui ? 'Sit_Chair_Idle' : null), air: () => met('Jump_Idle'),
    va(v) { if (v < .15) return met(null); const n = v > 3.4 ? 'Running_A' : 'Walking_A'; met(n); a[n].timeScale = n === 'Running_A' ? v / 5 : v / 1.5; }, temps(dt) { if (en) mx.update(dt); else h.avance(dt); } };
}
// the player's own character, with the same words
export async function moi(joueur, calme) {
  if (joueur.heros) { const p = await passant(joueur.heros); return p; }
  const e = await entier(joueur, { calme, maille: 1.6, ombres: false }), g = new THREE.Group(); e.objet.scale.setScalar(.72); g.add(e.objet, tache(.55)); let en = false, saute = false;
  return { nom: 'moi', objet: g, haut: 1.55, geste: () => e.jouer('salue'), assis: () => { en = false; e.jouer('attend'); }, air: () => { if (!saute) { saute = true; en = false; e.jouer('saute'); } }, va(v) { saute = false; if (v < .15) { if (en) e.jouer('attend'); en = false; return; } e.allure(v / .72); e.jouer('marche'); en = true; }, temps: dt => e.temps(dt), fete: () => e.jouer('danse') };
}
