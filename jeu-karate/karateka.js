/* Le karatéka (et la danseuse, le danseur) : le corps souple de joueurs/corps3d.js, en karategi ou en tenue de danse. Il suit les poses de gestes.js : on donne les mains et les pieds, les coudes et les genoux se trouvent seuls. */
import { corps, THREE } from '../joueurs/corps3d.js';
export { EPAULE, POIL } from '../joueurs/corps3d.js';
export const karateka = (j, ceinture = '#f7f7f7', tenue = '') => corps(j, { ceinture, tenue: tenue === 'danse' ? 'danse' : 'karate' });
export * from './elan.js';
export { THREE };
