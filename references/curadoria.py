"""Entrada sem instalação do pacote: python references/curadoria.py --help."""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent / "python"))
from refcurator.cli import main

if __name__ == "__main__":
    raise SystemExit(main())
