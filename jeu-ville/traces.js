/* What a gesture of a job leaves behind in the city, for whoever walks by afterwards: the loaves in front of the bakery, the letters in the boxes, the tree one planted, the walls of the room one drew.
 * traces(o) → { poser(kind, what, x, z, turn) → the object or null, liste } ; o.monde() → { THREE, scene, S } ; a few boxes each, one of each kind at a time. Kinds are those of doigts.js ; the others leave nothing. */
export function traces(o) {
  const L = {}, { PI, sin, cos } = Math;
  function faire(T, sorte, d) {
    const g = new T.Group(), mat = c => new T.MeshLambertMaterial({ color: c }), boite = (w, h, p, c, x, y, z) => { const m = new T.Mesh(new T.BoxGeometry(w, h, p), mat(c)); m.position.set(x, y + h / 2, z); g.add(m); return m; }, rond = (r, h, c, x, y, z, r2 = r) => { const m = new T.Mesh(new T.CylinderGeometry(r2, r, h, 12), mat(c)); m.position.set(x, y + h / 2, z); g.add(m); return m; }, table = () => { boite(1.3, .08, .6, '#c98f4e', 0, .7, 0); [[-.55, -.22], [.55, -.22], [-.55, .22], [.55, .22]].forEach(([x, z]) => boite(.07, .7, .07, '#8a5a2b', x, 0, z)); };
    if (sorte === 'petrir') { table(); [-.4, 0, .4].forEach(x => { const m = rond(.13, .5, '#d9984a', x, .78, 0); m.rotation.x = PI / 2; m.position.y = .91; }); }
    else if (sorte === 'casiers') [-.5, 0, .5].forEach((x, i) => { boite(.07, 1, .07, '#5b6675', x, 0, 0); boite(.36, .26, .24, ['#f0b429', '#3f78cf', '#58a65c'][i], x, 1, 0); boite(.22, .14, .02, '#fffaf0', x, 1.2, .06).rotation.z = .15; });
    else if (sorte === 'lance') { rond(1.1, .02, '#5fb0ee', 0, .02, 0); boite(.6, .3, .6, '#2f2a26', 0, .02, 0); boite(.5, .08, .08, '#1f1a17', .1, .32, .1).rotation.y = .6; }
    else if (sorte === 'saler') { boite(.5, .45, .5, '#8a5a2b', 0, 0, 0); rond(.26, .3, '#aab1bb', 0, .45, 0); rond(.24, .02, '#e08a3c', 0, .74, 0); }
    else if (sorte === 'planter') { rond(.55, .04, '#5e3b26', 0, .01, 0); rond(.06, 1.7, '#9b6b43', 0, 0, 0, .04); boite(.05, 1.2, .05, '#c98f4e', .22, 0, 0); const f = new T.Mesh(new T.SphereGeometry(.6, 10, 8), mat('#58a65c')); f.position.y = 2; g.add(f); }
    else if (sorte === 'plan') { const w = (d.w || 3) / 2, h = (d.h || 2) / 2, c = '#c96f2b'; boite(w, .02, h, '#e9dcc3', 0, .01, 0); boite(w, .45, .1, c, 0, 0, -h / 2); boite(w - .5, .45, .1, c, .25, 0, h / 2); boite(.1, .45, h, c, -w / 2, 0, 0); boite(.1, .45, h, c, w / 2, 0, 0); }
    else if (sorte === 'semer') { boite(1.8, .06, 1.2, '#6b452c', 0, 0, 0); for (let i = 0; i < 24; i++) boite(.05, .5, .05, '#f0b429', -.75 + (i % 6) * .3, .06, -.45 + (i / 6 | 0) * .3); }
    else return null; g.traverse(m => { if (m.isMesh) m.castShadow = true; }); return g;
  }
  return { liste: L, poser(sorte, d, x, z, tour) { try { const { THREE, scene, S } = o.monde(), g = faire(THREE, sorte, d || {}); if (!g) return null; if (L[sorte]) L[sorte].removeFromParent(); g.position.set(x, S.haut(x, z), z); g.rotation.y = tour || 0; g.scale.setScalar(1.25); g.name = 'trace-' + sorte; scene.add(g); L[sorte] = g; return g; } catch (e) { return null; } } };      // a trace is a plus: it never stops the day
}
