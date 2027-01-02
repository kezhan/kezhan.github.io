/* Jouer sans réseau : le même gardien pour tous les jeux (jeu-…, jeux, joueurs, cartes, univers, l'île, les calendriers, les vidéos, le piano). Le blog, Académia et l'Île aux Mots n'y passent pas : les deux derniers ont le leur.
 * Il est à la racine parce qu'un gardien ne voit que ce qui est sous lui ; il est inscrit dossier par dossier (joueurs/joueurs.js, jeux/hors-ligne.js).
 * La règle : le réseau d'abord, toujours, donc jamais un vieux jeu quand on est connecté. La copie ne sert que si le réseau manque, ou s'il met plus de quatre secondes.
 * Ce qui a été ouvert une fois est gardé ; la page jeux/hors-ligne.html peut tout garder d'avance, dans la même réserve, sous la même clé : le chemin sans « ?… » ni « index.html ». */
'use strict';
const RESERVE = 'jeux-hors-ligne', ATTENTE = 4000, A_GARDER = /^\/(jeu-[^/]+|jeux|joueurs|cartes|univers|ecriture|cahier|ile-des-jeux|polices|calendriers-avent|videos|partitions|academia)\/|^\/mesure\.js$/;
const cle = u => new URL(u.pathname.replace(/\/index\.html$/, '/'), u.origin).href;

self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', ev => ev.waitUntil(self.clients.claim()));

self.addEventListener('fetch', ev => {
  const r = ev.request, u = new URL(r.url);
  if (r.method !== 'GET' || u.origin !== location.origin || !A_GARDER.test(u.pathname) || u.pathname === '/jeux/hors-ligne.json') return;      // tout le reste va droit au réseau
  ev.respondWith(repondre(ev, r, u));
});

async function gardee(u) {
  const c = await caches.open(RESERVE); return await c.match(cle(u)) || (/\/[^/.]+$/.test(u.pathname) ? await c.match(cle(new URL(u.pathname + '/', u.origin))) : undefined);
}
async function garder(u, rep) { try { await (await caches.open(RESERVE)).put(cle(u), rep); } catch (e) { /* plus de place : on joue quand même */ } }

async function repondre(ev, r, u) {
  const morceau = r.headers.get('range'), net = fetch(r).then(rep => {
    if (rep.status === 200 && rep.type === 'basic' && !morceau) {      // une page arrivée par une redirection ne se rend pas telle quelle : on garde une copie propre, sous sa vraie adresse
      const copie = rep.clone(), v = new URL(rep.url || r.url); ev.waitUntil(rep.redirected ? copie.blob().then(b => garder(v, new Response(b, { headers: { 'content-type': copie.headers.get('content-type') || '' } }))) : garder(v, copie));
    }
    return rep;
  });
  ev.waitUntil(net.catch(() => 0));
  let g; const trop = new Promise(ok => setTimeout(ok, ATTENTE)).then(async () => (g = await gardee(u)) || net);
  try { const rep = await Promise.race([net, trop]); return rep === g ? couper(rep, morceau) : rep; }
  catch (e) {
    g = await gardee(u); if (g) return couper(g, morceau);
    if (r.mode === 'navigate') return new Response('<!doctype html><html lang="fr"><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>Pas de réseau</title><body style="margin:0;min-height:100vh;display:grid;place-content:center;justify-items:center;gap:18px;padding:20px;text-align:center;font:700 22px/1.3 system-ui,sans-serif;background:#d6ecf8;color:#1d2340"><p style="margin:0;max-width:22em">Ce jeu n’est pas encore gardé ici, et il n’y a pas de réseau.</p><a href="/jeux/" style="padding:14px 26px;border-radius:26px;background:#1d2340;color:#fff;text-decoration:none">Les autres jeux</a></body></html>', { status: 503, headers: { 'content-type': 'text/html; charset=utf-8' } });
    throw e;
  }
}

// un son ou un film demandé par morceaux : on le découpe dans la copie entière
async function couper(rep, morceau) {
  const m = /^bytes=(\d*)-(\d*)$/.exec(morceau || ''); if (!m || !m[1] && !m[2]) return rep;
  const b = await rep.blob(), n = b.size, a = m[1] ? +m[1] : Math.max(0, n - +m[2]), z = m[1] && m[2] ? Math.min(+m[2], n - 1) : n - 1;
  if (a >= n || a > z) return new Response(null, { status: 416, headers: { 'content-range': 'bytes */' + n } });
  return new Response(b.slice(a, z + 1), { status: 206, headers: { 'content-type': rep.headers.get('content-type') || '', 'content-range': 'bytes ' + a + '-' + z + '/' + n, 'content-length': String(z - a + 1), 'accept-ranges': 'bytes' } });
}
