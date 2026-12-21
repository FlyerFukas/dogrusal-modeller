"""Python projesinden dogrusalmodel çağırma (inst/cli.R JSON köprüsü). Uydurma veri.

Çalıştır: py ornekler/python_kopru.py
"""
import json
import subprocess
import sys
from pathlib import Path

RSCRIPT = r"C:\Program Files\R\R-4.5.2\bin\Rscript.exe"
CLI = Path(__file__).resolve().parents[1] / "inst" / "cli.R"   # kurulu pakette: system.file("cli.R", package="dogrusalmodel")


def r_cagir(islem: str, **argumanlar) -> dict:
    girdi = json.dumps({"islem": islem, "argumanlar": argumanlar}, ensure_ascii=False)
    p = subprocess.run([RSCRIPT, str(CLI), "-"], input=girdi.encode("utf-8"), capture_output=True)
    sonuc = json.loads(p.stdout.decode("utf-8"))
    if p.returncode != 0:
        raise RuntimeError(sonuc["hata"])
    return sonuc


if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8")   # Windows konsolu cp1254: η, ² basılabilsin
    s = r_cagir("grup_ortalamalari_testi",
                y=[12, 14, 11, 13, 18, 17, 19, 16, 13, 12, 15, 14],
                gruplar=["a"] * 4 + ["b"] * 4 + ["c"] * 4)
    print(f"F = {s['deger']:.3f}, p = {s['p']:.4f}, kısmi η² = {s['etki']['deger']:.3f}")
    for v in s["varsayimlar"]:
        print(" ", v["ad"], "->", v["saglandi"])
    print(s["yorum"])
