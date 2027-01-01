/* The driver's seat: what one sees with one's own eyes in a car. cockpit(auto) adds, once, a dashboard, a wheel that turns and a dial to the car.
 *   const c = cockpit(auto) ; c.montre(true) ; c.temps(dt, turn in radians per second, speed in m/s) ; c.oeil: where the eyes are, in the frame of the car (x to the left, z forward). */
import { THREE, V } from '../joueurs/promenade3d.js';
import { M } from './autos.js?v=1'; import { cote as COTE_RUE } from './cote.js?v=1';
const { PI, cos, sin, min, max, abs } = Math;
function cadran() {      // the dial: 0 to 60 km/h, in true numbers
  const c = document.createElement('canvas'); c.width = c.height = 256; const g = c.getContext('2d'); g.fillStyle = '#fffaf0'; g.beginPath(); g.arc(128, 128, 124, 0, 7); g.fill(); g.lineWidth = 8; g.strokeStyle = '#1d2340'; g.stroke(); g.fillStyle = '#1d2340'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.font = '800 40px "Baloo 2", sans-serif';
  for (let v = 0; v <= 60; v += 10) { const a = PI * .75 + v / 60 * PI * 1.5; g.lineWidth = 7; g.beginPath(); g.moveTo(128 + cos(a) * 116, 128 + sin(a) * 116); g.lineTo(128 + cos(a) * 100, 128 + sin(a) * 100); g.stroke(); if (v % 20 === 0) g.fillText(v, 128 + cos(a) * 74, 128 + sin(a) * 74); } g.font = '700 26px "Baloo 2", sans-serif'; g.fillText('km/h', 128, 196);
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; return t;
}
let commun = null; export function cockpit(auto) {
  if (auto.cockpit && auto.cockpit.cote === COTE_RUE.k) return auto.cockpit; if (auto.cockpit) auto.cockpit.ote();      /* the same car in a city of the other side: the wheel changes seat */ const deux = auto.roues && auto.roues.length < 4, haut = !!auto.ferme, x = deux ? 0 : .33 * COTE_RUE.volant, g = new THREE.Group(); g.visible = false; auto.add(g); const ajout = (p, geo, m) => { const o = new THREE.Mesh(geo, m); p.add(o); return o; };
  commun = commun || { bord: new THREE.MeshLambertMaterial({ color: '#3a4160' }), cuir: new THREE.MeshLambertMaterial({ color: '#8d4a2c' }), rouge: new THREE.MeshBasicMaterial({ color: '#e2543b' }), cadran: new THREE.MeshBasicMaterial({ map: cadran() }) };
  const roue = new THREE.Group(), axe = new THREE.Group(), Y = haut ? .3 : 0, Z = haut ? .75 : 0; let aiguille = null; g.add(axe); axe.add(roue);
  if (!deux) { const t = ajout(g, new THREE.BoxGeometry(1.4, .17, .34), commun.bord); t.position.set(0, 1.03 + Y, .62 + Z); const v = ajout(g, new THREE.BoxGeometry(1.4, .035, .4), commun.cuir); v.position.set(0, 1.13 + Y, .64 + Z); const c = ajout(g, new THREE.CircleGeometry(.1, 32), commun.cadran); c.position.set(x, 1.2 + Y, .44 + Z); c.rotation.set(0, PI, 0); c.rotateX(-.3); aiguille = new THREE.Group(); const a = ajout(aiguille, new THREE.BoxGeometry(.008, .07, .004), commun.rouge); a.position.y = .03; aiguille.position.z = .006; c.add(aiguille);
    axe.position.set(x, 1.1 + Y, .2 + Z); axe.rotation.x = .42; ajout(roue, new THREE.TorusGeometry(.2, .024, 10, 36), M.noir); [PI / 2, PI * 1.5, PI].forEach(k => { const b = ajout(roue, new THREE.BoxGeometry(.03, .19, .016), M.gris); b.position.set(sin(k) * .1, cos(k) * .1, 0); b.rotation.z = -k; }); ajout(roue, new THREE.SphereGeometry(.05, 14, 10), M.noir).scale.z = .5; }
  const verres = auto.children.filter(c => haut ? c !== g && (c.name || auto.roues.includes(c)) : c.name === 'verre'); let angle = 0;
  return auto.cockpit = { cote: COTE_RUE.k, ote() { verres.forEach(c => { c.visible = true; }); g.removeFromParent(); }, oeil: V(x, deux ? 1.78 : haut ? 1.78 : 1.5, deux ? .05 : haut ? .28 : -.42), x,
    montre(oui) { if (g.visible === oui) return; g.visible = oui; verres.forEach(c => { c.visible = !oui; }); },
    temps(dt, tourne, vit) { const but = max(-2, min(2, tourne * 1.9)); angle += (but - angle) * min(1, dt * 8); roue.rotation.z = angle; if (aiguille) aiguille.rotation.z = PI * .75 - min(1, abs(vit) * 3.6 / 60) * PI * 1.5; }, get angle() { return angle; } };
}
