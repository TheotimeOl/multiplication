#!/usr/bin/env python3
"""Chronomètre les trois multiplications. À placer dans le dossier parent,
puis lancer : python3 bench.py"""
import pathlib, subprocess, sys

# (nom, fichier, nom de la fonction de multiplication) : À ADAPTER
ALGOS = [
    ("naif", "naif/naif.ml", "naif"),
    ("karatsuba", "karatsuba/karatsuba.ml", "karatsuba"),
    ("schonhage", "schonhage_strassen/schonhage_strassen.ml", "schonhage_strassen"),
]
TAILLES = [2**i for i in range(6, 30)]  # nombre de cases de 10 bits
LIMITE = 360  # au-delà (secondes par produit), on arrête cet algo

MAIN = """
(*mesure*)
let () =
  let n = int_of_string Sys.argv.(1) in
  Random.init n; (*mêmes nombres pour tous les algos*)
  let gen () = Array.init n (fun i ->
    if i = n - 1 then 1 + Random.int (base - 1) else Random.int base) in
  let a = gen () and b = gen () in
  let t0 = Sys.time () in
  let res = ref (FONCTION a b) and reps = ref 1 in
  while Sys.time () -. t0 < 0.5 do
    res := FONCTION a b;
    incr reps
  done;
  let t = (Sys.time () -. t0) /. float !reps in
  (*empreinte du résultat, sans les zéros de tête*)
  let l = ref (Array.length !res) in
  while !l > 1 && (!res).(!l - 1) = 0 do decr l done;
  let h = Digest.to_hex (Digest.string (Marshal.to_string (Array.sub !res 0 !l) [])) in
  Printf.printf "%.9f %s" t h
"""

build = pathlib.Path("build")
build.mkdir(exist_ok=True)
for nom, fichier, fonction in ALGOS:
    code = pathlib.Path(fichier).read_text(encoding="utf-8")
    if "(*main*)" not in code:
        sys.exit(f"{fichier} : ajoutez le commentaire (*main*) avant le let () final")
    src = build / f"{nom}.ml"
    src.write_text(code.split("(*main*)")[0] + MAIN.replace("FONCTION", fonction),
                   encoding="utf-8")
    subprocess.run(["ocamlopt", str(src), "-o", str(build / nom)], check=True)

arretes = set()
lignes = ["cases," + ",".join(a[0] for a in ALGOS)]
print("".join(f"{x:>14}" for x in ["cases"] + [a[0] for a in ALGOS]))
for n in TAILLES:
    if len(arretes) == len(ALGOS):
        break
    temps, empreintes = [], set()
    for nom, _, _ in ALGOS:
        if nom in arretes:
            temps.append("")
            continue
        try:
            # +1 s de marge pour lancer le programme et générer les nombres
            sortie = subprocess.run([str((build / nom).resolve()), str(n)], check=True,
                                    capture_output=True, text=True,
                                    timeout=LIMITE + 1).stdout
        except subprocess.TimeoutExpired:
            arretes.add(nom)  # seul cet algo est arrêté
            temps.append("")
            print(f"{nom} : limite dépassée à {n} cases, arrêté", flush=True)
            continue
        t, h = sortie.split()
        empreintes.add(h)
        if float(t) > LIMITE:
            arretes.add(nom)
            temps.append("")
            print(f"{nom} : limite dépassée à {n} cases, arrêté", flush=True)
        else:
            temps.append(t)
    print("".join(f"{x:>14}" for x in [n] + [t or "-" for t in temps]), flush=True)
    if len(empreintes) > 1:
        print(f"ATTENTION : les résultats diffèrent pour {n} cases")
    lignes.append(f"{n}," + ",".join(temps))
    pathlib.Path("resultats.csv").write_text("\n".join(lignes) + "\n")
