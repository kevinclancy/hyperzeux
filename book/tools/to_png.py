"""Converts each .ppm file in one directory to a .png file in another. usage: to_png.py FROM TO"""
import sys
from pathlib import Path
from PIL import Image

source, destination = Path(sys.argv[1]), Path(sys.argv[2])
destination.mkdir(parents=True, exist_ok=True)
for file in sorted(source.glob("*.ppm")):
    Image.open(file).save(destination / (file.stem + ".png"), optimize=True)
