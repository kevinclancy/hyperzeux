"""Draws the 8x14 images used by the example games. Run from the root of the project: python3 book/tools/art.py"""
from PIL import Image

PALETTE = {
    ".": (0, 0, 0, 0), "#": (255, 255, 255, 255), "+": (170, 170, 170, 255), "-": (90, 90, 90, 255),
    "k": (0, 0, 0, 255), "g": (60, 160, 70, 255), "G": (36, 110, 52, 255), "w": (122, 82, 48, 255), "W": (164, 116, 70, 255),
    "b": (36, 78, 170, 255), "B": (88, 140, 230, 255), "r": (226, 60, 70, 255), "R": (150, 30, 48, 255),
    "y": (255, 214, 82, 255), "Y": (255, 246, 190, 255), "o": (232, 140, 40, 255), "s": (140, 140, 155, 255), "S": (96, 96, 112, 255),
}

LANTERN = {
    "elder": "..####.. .######. .#.##.#. .######. .######. ..####.. .######. ######.# ######.# ######## .####..# .####..# .####..# .####..#",
    "goblin": "........ #......# ##.##.## .######. .#.##.#. .######. .##..##. ..####.. .######. #.####.# #.####.# ..#..#.. ..#..#.. .##..##.",
    "boulder": "........ ........ ..+###.. .+#####. +#####+. ######++ ###+###+ +#####++ ++###+++ +++#+++- .++++++- .-++++-- ..----.. ........",
    "lever_up": "......## ......## .....#.. ....#... ....#... ...#.... ...#.... ..####.. .++++++. .++++++. .------. ........ ........ ........",
    "lever_down": "........ ........ ........ ........ ........ ........ ........ ..####.. .+++#++. .++++#+. .-----#. ......## ......## ........",
    "firefly": "........ ........ ........ ........ ........ ...##... ..####.. ...##... ........ ........ ........ ........ ........ ........",
    "tree": "...gg... ..gggg.. ..gGgg.. .gggggg. .ggGgGg. ggggggGg gGgggggg ggGggGgg .gggGgg. .GgggGG. ...ww... ...wW... ...ww... ..wwww..",
    "water": "bbbbbbbb bbbbbbbb bBBbbbbb BbbBbbbb bbbbbbbb bbbbbbbb bbbbbBBb bbbbBbbB bbbbbbbb bbbbbbbb bBBbbbbb BbbBbbbb bbbbbbbb bbbbbbbb",
    "palisade": "...W.... ..WWw... ..WWw..W .WWWwwWW .WWwwwWW .WWWwwWW .WWWwwWW .WwWwwWW wwwwwwww .WWWwwWw .WWWwwWW .WWWwwWW .WWwwwWW .WWWwwWW",
    "gate": "wwwwwwww w.W..W.w w.W..W.w w.W..W.w wwwwwwww w.W..W.w w.W..W.w w.W..W.w wwwwwwww w.W..W.w w.W..W.w w.W..W.w w.W..W.w wwwwwwww",
    "rock": "........ ........ ...sss.. ..sssss. .sssssss .ssSssss sssssSss ssssssss sSssssss ssssSsSS SssssSSS SSsSSSSS .SSSSSS. ........",
    "berries": "........ ........ ..gg.... .grgg.g. gggggrg. ggrggggg .ggggrgg grgggggg gggrgggr .ggggrg. ..gggg.. ...G.... ........ ........",
    "lantern": "..ssss.. .s....s. ..ssss.. .ssssss. .s.yy.s. .syYYys. .syYYys. .syyyys. .syyoys. .s.oo.s. .ssssss. ..SSSS.. ........ ........",
    "lantern_out": "..ssss.. .s....s. ..ssss.. .ssssss. .s.--.s. .s....s. .s....s. .s....s. .s....s. .s.--.s. .ssssss. ..SSSS.. ........ ........",
    "lamp_out": "..ssss.. .ssssss. .s....s. .s.--.s. .s....s. .ssssss. ...SS... ...SS... ...SS... ...SS... ...SS... ...SS... ..ssss.. .ssssss.",
    "lamp_lit": "..ssss.. .ssssss. .syYYys. .sYYYYs. .syyyys. .ssssss. ...SS... ...SS... ...SS... ...SS... ...SS... ...SS... ..ssss.. .ssssss.",
    "plate": "........ .ssssss. s......s s.SSSS.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.SSSS.s s......s .ssssss. ........",
    "thatch": "oyoyooyo ooyoyoyy yoooyooo oyyooyoo ooooyooy oyoyooyo wowowwow oyoyooyo ooyoyoyy yoooyooo oyyooyoo ooooyooy oyoyooyo wowowwow",
    "house_wall": "wwwwwwww WWWWWWWW WWWWWWWW WWWWWWWW wwwwwwww WWWWWWWW WWWWWWWW WWWWWWWW wwwwwwww WWWWWWWW WWWWWWWW WWWWWWWW wwwwwwww SSSSSSSS",
    "door": "wwwwwwww wWWWWWWw wWWWWWWw wWWWWWWw wWWWWWWw wWWWWWWw wWWWWyWw wWWWWyWw wWWWWWWw wWWWWWWw wWWWWWWw wWWWWWWw wwwwwwww SSSSSSSS",
    "window": "wwwwwwww WWWWWWWW WwwwwwwW WwyyyywW wwyYYyww WwyYYywW WwwwwwwW WwyyyywW wwyyyyww WwwwwwwW WWWWWWWW WWWWWWWW wwwwwwww SSSSSSSS",
    "shrine": "........ ........ ........ ........ ........ ........ ssssssss sSSSSSSs .ssssss. ..sSSs.. ..sSSs.. ..ssss.. .sSSSSs. ssssssss",
    "path": "........ ..w..... ........ .....w.. ........ .w...... ........ ....w... ........ ......w. ..w..... ........ .....w.. ........",
}

BOOK = {
    "villager": "........ ..####.. .######. .#.##.#. .######. ..####.. ...##... .######. #.####.# #.####.# ..####.. ..#..#.. ..#..#.. .##..##.",
    "sign": "........ ........ ######## #......# #.####.# #......# #.###..# #......# ######## ...##... ...##... ...##... ...##... ........",
    "robot": "...##... ..####.. ..#..#.. ..####.. ...##... .######. ##.##.## ##.##.## ##.##.## .######. ..####.. ..#..#.. ..#..#.. .##..##.",
    "arrow_north": "........ ...##... ..####.. .######. ######## ...##... ...##... ...##... ...##... ...##... ...##... ........ ........ ........",
    "arrow_south": "........ ........ ........ ...##... ...##... ...##... ...##... ...##... ...##... ######## .######. ..####.. ...##... ........",
    "arrow_east": "........ ........ ........ ....#... ....##.. ....###. ######## ######## ....###. ....##.. ....#... ........ ........ ........",
    "arrow_west": "........ ........ ........ ...#.... ..##.... .###.... ######## ######## .###.... ..##.... ...#.... ........ ........ ........",
    "tree": "...gg... ..gggg.. ..gGgg.. .gggggg. .ggGgGg. ggggggGg gGgggggg ggGggGgg .gggGgg. .GgggGG. ...ww... ...wW... ...ww... ..wwww..",
    "water": "bbbbbbbb bbbbbbbb bBBbbbbb BbbBbbbb bbbbbbbb bbbbbbbb bbbbbBBb bbbbBbbB bbbbbbbb bbbbbbbb bBBbbbbb BbbBbbbb bbbbbbbb bbbbbbbb",
    "gate": "wwwwwwww w.W..W.w w.W..W.w w.W..W.w wwwwwwww w.W..W.w w.W..W.w w.W..W.w wwwwwwww w.W..W.w w.W..W.w w.W..W.w w.W..W.w wwwwwwww",
    "plate": "........ .ssssss. s......s s.SSSS.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.S..S.s s.SSSS.s s......s .ssssss. ........",
    "coin": "........ ........ ........ ..yyyy.. .yYyyyy. .yYyooy. .yYyooy. .yYyooy. .yyyyyy. ..yyyy.. ........ ........ ........ ........",
    "lamp": "........ ..####.. .######. .######. .######. .######. ..####.. ...##... ..++++.. ..++++.. ...++... ........ ........ ........",
}

def draw(art, path):
    image = Image.new("RGBA", (8, 14))
    rows = art.split()
    assert len(rows) == 14 and all(len(row) == 8 for row in rows), path
    image.putdata([PALETTE[c] for row in rows for c in row])
    image.save(path)

for name, art in LANTERN.items():
    draw(art, f"examples/lantern/images/lantern/{name}.png")
for name, art in BOOK.items():
    draw(art, f"examples/book/images/book/{name}.png")
for name in ["boulder", "lever_up", "lever_down", "firefly"]:
    draw(LANTERN[name], f"examples/book/images/book/{name}.png")
