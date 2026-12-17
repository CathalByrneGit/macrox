"""Run Pleias-OCR on one page image for macrox.

Usage: python pleias_run.py --model-dir DIR --image PAGE.png --out OUT.md [--threads N]

Writes the page as Markdown (tables as HTML) to OUT.md, and one line per table
to OUT.md.bbox.tsv: "x1<TAB>y1<TAB>x2<TAB>y2" on a 0-1000 grid, in reading
order. The Markdown tables and the bbox lines therefore pair up by position.

DIR is the Pleias-OCR snapshot (the `onnx/` models and the `pleias_ocr/`
package, downloaded by macrox::setup_local_model(backend = "pleias")). Needs
onnxruntime, numpy, pillow and opencv-python-headless; no PyTorch.
"""
import argparse
import os
import sys


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--model-dir", required=True)
    ap.add_argument("--image", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--threads", type=int, default=4)
    args = ap.parse_args()

    sys.path.insert(0, args.model_dir)
    from pleias_ocr import PleiasOCR

    ocr = PleiasOCR(os.path.join(args.model_dir, "onnx"),
                    threads=args.threads, device="cpu")
    res = ocr.predict_file(args.image)

    with open(args.out, "w", encoding="utf-8") as f:
        f.write(res["markdown"])
    elements = (res.get("json") or {}).get("elements") or []
    with open(args.out + ".bbox.tsv", "w", encoding="utf-8") as f:
        for e in elements:
            if e.get("type") == "table" and e.get("bbox"):
                f.write("\t".join(str(v) for v in e["bbox"][:4]) + "\n")


if __name__ == "__main__":
    main()
