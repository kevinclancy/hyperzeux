# Builds the book. Requires a TeX distribution with latexmk, such as TeX Live.
#
#   make              builds making-games-with-hyperzeux.pdf from the files in this directory
#   make listings     updates the code in the book to match the example games (requires Python)
#   make screenshots  takes all of the screenshots again (requires dune, Python, Pillow, and a display)
#   make clean        removes the intermediate files

NAME = making-games-with-hyperzeux

.PHONY: all listings screenshots clean

all:
	latexmk -pdf -interaction=nonstopmode -halt-on-error -outdir=build $(NAME).tex
	cp build/$(NAME).pdf $(NAME).pdf

listings:
	python3 tools/listings.py

screenshots:
	mkdir -p build/photos
	cd .. && dune build ./book/tools/screenshots.exe && ./_build/default/book/tools/screenshots.exe book/build/photos
	python3 tools/to_png.py build/photos figures/screenshots
	cd .. && python3 book/tools/sprites.py

clean:
	rm -rf build
