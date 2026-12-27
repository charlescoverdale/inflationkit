# Slides for a 12-minute talk
#   make           build slides.pdf
#   make figures   redraw the figures and recompute the numbers (paper and slides)
QUARTO := RSTUDIO_PANDOC="/Applications/quarto/bin/tools" quarto

.PHONY: all figures

all: slides.pdf

slides.pdf: slides.qmd header.tex ../rj/numbers.rds
	$(QUARTO) render slides.qmd --to beamer

figures:
	cd ../.. && Rscript paper/make_figures.R
