"""Range les poses de outils3d/dessins.js en atlas pour le jeu : grandes poses, puis petites, en hd et en léger (moitié).
python3 academia/outils3d/dessins.py ENTREE [DOSSIER_ASSETS]   (pip install pillow imagequant)"""
import base64, glob, io, json, os, sys
from PIL import Image
import imagequant
ici = sys.argv[2] if len(sys.argv) > 2 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "assets")
PETIT = {448: 160, 480: 170, 512: 185, 420: 150, 560: 200}
for f in sorted(glob.glob(sys.argv[1] + "/*.json")):
    d = json.load(open(f)); cle = os.path.basename(f)[:-5]
    if "portes" in d:      # les accessoires portés : chacun rogné, rangé en rayons ; sa place dans le cadre élargi de la marge
        m = d["marge"]; im = {n: Image.open(io.BytesIO(base64.b64decode(p))).convert("RGBa") for n, p in d["portes"].items()}
        for q, k in (("hd", 1), ("leger", .5)):
            l = []
            for suffixe, e in (("", k), ("_petit", k * PETIT[d["h"]] / d["h"])):
                for n, i in im.items():
                    g = i.resize((round(i.width * e), round(i.height * e)), Image.LANCZOS).convert("RGBA"); b = g.getchannel("A").point(lambda v: 255 if v > 12 else 0).getbbox() or (0, 0, 1, 1); l.append((n + suffixe, g.crop(b), b, g.size))
            l.sort(key=lambda z: -z[1].height); W = max(700 * k, max(z[1].width for z in l)); W = int(W); x = y = rang = 0; places = []
            for n, g, b, s in l:
                if x + g.width > W: x = 0; y += rang + 2; rang = 0
                places.append((x, y)); x += g.width + 2; rang = max(rang, g.height)
            H = y + rang; a = Image.new("RGBA", (W, H)); cadres = {}
            for (n, g, b, s), (x, y) in zip(l, places):
                a.paste(g, (x, y)); cadres[n] = {"frame": {"x": x, "y": y, "w": g.width, "h": g.height}, "rotated": False, "trimmed": True, "spriteSourceSize": {"x": b[0], "y": b[1], "w": g.width, "h": g.height}, "sourceSize": {"w": s[0], "h": s[1]}}
            os.makedirs(f"{ici}/{q}/accessoires/portes", exist_ok=True); s = f"{ici}/{q}/accessoires/portes/{cle}"
            imagequant.quantize_pil_image(a, dithering_level=.6, max_colors=256, max_quality=95).convert("RGBA").save(s + ".webp", lossless=True, quality=80, method=5)
            json.dump({"frames": cadres, "meta": {"image": cle + ".webp", "size": {"w": W, "h": H}, "scale": "1", "marge": m / d["h"], "large": d["w"] / d["h"]}}, open(s + ".json", "w"), separators=(",", ":"))
        continue
    if "marche" in d:      # la marche : petite taille, chaque image rognée, rangées en rayons
        im = {n: Image.open(io.BytesIO(base64.b64decode(p))).convert("RGBa") for n, p in d["marche"].items()}; acc = d["marge"] > 0
        for q, k in (("hd", 1), ("leger", .5)):
            e = k * PETIT[d["h"]] / d["h"]; l = []
            for n, i in im.items():
                g = i.resize((round(i.width * e), round(i.height * e)), Image.LANCZOS).convert("RGBA"); b = g.getchannel("A").point(lambda v: 255 if v > 12 else 0).getbbox() or (0, 0, 1, 1); l.append((n, g.crop(b), b, g.size))
            # les pattes posées au sol, vue par vue (à l'arrêt, le bas du dessin est le sol ; ici une queue peut descendre plus bas, un saut monter)
            if acc: pose = json.load(open(f"{ici}/{q}/marches/{cle}.json"))["meta"]["pose"]
            else:
                pose = {}
                for v in ("cote", "bas", "haut"):
                    vide = sorted(s[1] - b[3] for n, g, b, s in l if n.startswith(v)); pose[v] = (vide[0] if not d["foulee"] else vide[4] if v == "haut" else vide[2]) / (PETIT[d["h"]] * k)
            def descendre(n): v = n.split("_")[-1][:-1]; return round(pose[v] * PETIT[d["h"]] * k)
            l = [(n, g, (b[0], b[1] + descendre(n)), s) for n, g, b, s in l]
            l.sort(key=lambda z: -z[1].height); W = int(max(1100 * k, max(z[1].width for z in l))); x = y = rang = 0; places = []
            for n, g, b, s in l:
                if x + g.width > W: x = 0; y += rang + 2; rang = 0
                places.append((x, y)); x += g.width + 2; rang = max(rang, g.height)
            H = y + rang; a = Image.new("RGBA", (W, H)); cadres = {}
            for (n, g, b, s), (x, y) in zip(l, places):
                a.paste(g, (x, y)); cadres[n] = {"frame": {"x": x, "y": y, "w": g.width, "h": g.height}, "rotated": False, "trimmed": True, "spriteSourceSize": {"x": b[0], "y": b[1], "w": g.width, "h": g.height}, "sourceSize": {"w": s[0], "h": s[1]}}
            o = f"{ici}/{q}/" + ("accessoires/marches" if acc else "marches"); os.makedirs(o, exist_ok=True); s = f"{o}/{cle}"
            imagequant.quantize_pil_image(a, dithering_level=.8, max_colors=256, max_quality=95).convert("RGBA").save(s + ".webp", lossless=True, quality=80, method=5)
            json.dump({"frames": cadres, "meta": {"image": cle + ".webp", "size": {"w": W, "h": H}, "scale": "1", "marge": d["marge"] / d["h"], "h": int(PETIT[d["h"]] * k), "foulee": round(d["foulee"], 3), "duree": d["duree"], "pose": {v: round(z, 4) for v, z in pose.items()}}}, open(s + ".json", "w"), separators=(",", ":"))
        continue
    poses = {n: Image.open(io.BytesIO(base64.b64decode(p))).convert("RGBa") for n, p in d["poses"].items()}
    for q, k in (("hd", 1), ("leger", .5)):
        images = []
        for petit in (False, True):
            h = (PETIT[d["h"]] if petit else d["h"]) * k; w = round(d["w"] * h / d["h"]); h = int(h)
            images.append([(n + ("_petit" if petit else ""), p.resize((w, h), Image.LANCZOS).convert("RGBA")) for n, p in poses.items()])
        W = max(sum(i.width + 2 for _, i in l) for l in images); H = sum(l[0][1].height + 2 for l in images); a = Image.new("RGBA", (W, H)); cadres = {}; y = 0
        for l in images:
            x = 0
            for n, i in l:
                a.paste(i, (x, y)); t = {"w": i.width, "h": i.height}
                cadres[n] = {"frame": {"x": x, "y": y, **t}, "rotated": False, "trimmed": False, "spriteSourceSize": {"x": 0, "y": 0, **t}, "sourceSize": t, "pivot": {"x": .5, "y": 1}}; x += i.width + 2
            y += l[0][1].height + 2
        os.makedirs(f"{ici}/{q}/creatures", exist_ok=True); s = f"{ici}/{q}/creatures/{cle}"
        imagequant.quantize_pil_image(a, dithering_level=.9, max_colors=256, max_quality=95).convert("RGBA").save(s + ".webp", lossless=True, quality=80, method=5)
        json.dump({"frames": cadres, "meta": {"image": cle + ".webp", "size": {"w": W, "h": H}, "scale": "1", "app": "academia, d'après les modèles 3D (outils3d/dessins.py)"}}, open(s + ".json", "w"), separators=(",", ":"))
