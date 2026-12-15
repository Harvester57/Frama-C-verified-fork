all: main.pdf mthread.pdf

.PHONY: main.pdf mthread.pdf

include ../MakeLaTeXModern

# by default, the Eva manual corresponds to the open-source release
OPENSOURCE?=yes
export OPENSOURCE

main.pdf: ../../VERSION examples/**.c
	$(MAKE) $(FRAMAC_MODERN)
	texfot latexmk -pdf main.tex
ifeq ($(OPENSOURCE),no)
	@echo "Generated CLOSED-SOURCE Eva manual (OPENSOURCE=$(OPENSOURCE))"
else
	@echo "Generated OPEN-SOURCE Eva manual (OPENSOURCE=$(OPENSOURCE))"
endif

mthread.pdf: ../../VERSION ../../VERSION_CODENAME examples/mthread/**.c
	$(MAKE) -C examples/mthread pdf
	$(MAKE) $(FRAMAC_MODERN)
	texfot latexmk -pdf mthread/mthread.tex
	@echo "Generated Mthread manual"

clean:
	latexmk -C -bibtex
	latexmk -C -bibtex mthread/mthread.tex

install:
	rm -f ../manuals/eva-manual.pdf
	rm -f ../manuals/mthread-manual.pdf
	cp main.pdf ../manuals/eva-manual.pdf
	cp mthread.pdf ../manuals/mthread-manual.pdf

# Update example logs used in the manual. Differences should be reviewed to
# update the manual accordingly.
update-examples:
	$(MAKE) -C examples/parametrizing clean
	$(MAKE) -C examples/parametrizing
	$(MAKE) -C examples/mthread clean
	$(MAKE) -C examples/mthread
