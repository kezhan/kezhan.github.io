#!/usr/bin/env python3
"""At the edge of the map, the houses of the landscape (loin.py keeps every house whose centre is outside the map) reach some metres inside it. The squares under them were open:
the child walked through their fronts and stood under their roofs, seen from below as a dark ceiling (Paris, south and east edges ; eight cities in all).
Every open square of the map that a house of the landscape touches (half a metre around it: nobody stands with the eye in its wall) is shut, as under the houses of the map itself. A street that ran there stops at the house.
  python3 jeu-ville/outils/lisiere.py [--dire] ID…        after loin.py and passages.py ; running it twice changes nothing more ; --dire only tells
Needs numpy, pillow, scipy."""
import sys, os
import numpy as np
from scipy import ndimage as nd
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); from passages import lire, ecrire, lointain


def lisiere(ident, dire):
    T, B = lire(ident); W, H = T['W'], T['H']; gr = B['grille']; toit = lointain(ident, W, H); ouvert = (gr != 0) & toit; k, nb = nd.label(ouvert); rue = int(((gr == 2) & toit).sum())
    # and what those houses cut off from the town: a piece of street or of pavement between them, at the very edge, that no walk reaches any more
    libre = (gr != 0) & (gr != 4) & ~ouvert; tout, _ = nd.label(libre); t = np.bincount(tout.ravel()); t[0] = 0; zz, xx = np.ogrid[:2 * H, :2 * W]
    poches = libre & (tout != t.argmax()) & ((np.abs(xx - W) > W - 45) | (np.abs(zz - H) > H - 45)) & nd.binary_dilation(toit, iterations=30)
    print(ident, ':', int(ouvert.sum()), 'open squares under', nb, 'houses of the landscape' + (', %d of them on a street' % rue if rue else '') + ', %d squares cut off behind them' % poches.sum(), '' if dire else ': shut')
    if dire or not (ouvert | poches).any(): return
    gr[ouvert | poches] = 0; ecrire(ident, T, B)


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: lisiere(v, '--dire' in sys.argv)
