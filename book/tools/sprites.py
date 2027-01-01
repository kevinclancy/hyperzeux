"""Enlarges some of the example games' images, for use as decorations in the book. Run from the root of the project."""
from pathlib import Path
from PIL import Image, ImageChops

SCALE = 24
GLOBAL, LANTERN, BOOK = "lib/assets/global/characters", "examples/lantern/images/lantern", "examples/book/images/book"
WHITE = (255, 255, 255)
SPRITES = {
    # name: (image, the color to multiply it by)
    "player": (f"{GLOBAL}/woman1_east.png", (102, 191, 255)),
    "greeter": (f"{GLOBAL}/person_south_recon.png", (253, 224, 71)),
    "tree": (f"{LANTERN}/tree.png", WHITE),
    "robot": (f"{BOOK}/robot.png", (102, 191, 255)),
    "villager": (f"{BOOK}/villager.png", (253, 224, 71)),
    "lever": (f"{LANTERN}/lever_up.png", WHITE),
    "boulder": (f"{LANTERN}/boulder.png", WHITE),
    "sign": (f"{BOOK}/sign.png", WHITE),
    "lamp": (f"{BOOK}/lamp.png", (253, 224, 71)),
    "elder": (f"{LANTERN}/elder.png", (220, 190, 255)),
    "goblin": (f"{LANTERN}/goblin.png", (80, 220, 100)),
    "firefly": (f"{LANTERN}/firefly.png", (255, 220, 90)),
    "lantern": (f"{LANTERN}/lantern.png", WHITE),
    "gate": (f"{LANTERN}/gate.png", WHITE),
    "window": (f"{LANTERN}/window.png", WHITE),
    "ruffian": ("demo/images/big_board/characters/ruffian.png", (200, 122, 255)),
    "villager-white": (f"{BOOK}/villager.png", WHITE),
    "villager-sky": (f"{BOOK}/villager.png", (102, 191, 255)),
    "villager-pink": (f"{BOOK}/villager.png", (255, 140, 180)),
    "tree-sky": (f"{LANTERN}/tree.png", (102, 191, 255)),
    "coin": (f"{BOOK}/coin.png", WHITE),
}

directory = Path("book/figures/sprites")
directory.mkdir(parents=True, exist_ok=True)
for name, (source, color) in SPRITES.items():
    image = Image.open(source).convert("RGBA")
    if source.startswith(GLOBAL) or name == "ruffian":
        # These are drawn on top of a black background, which the book doesn't need
        image.putdata([(0, 0, 0, 0) if pixel[:3] == (0, 0, 0) else pixel for pixel in image.getdata()])
    tinted = ImageChops.multiply(image, Image.new("RGBA", image.size, color + (255,)))
    size = (image.width * SCALE, image.height * SCALE)
    tinted.resize(size, Image.Resampling.NEAREST).save(directory / f"{name}.png", optimize=True)
