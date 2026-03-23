.PHONY: all clean archive

all:
	@echo ""

projet:
	make -C code

rapport:
	make -C Rapport

archive = Projet_ASCO23_THOUAN_JOURDAIN

archive:
	@echo "Creating archive..."
	@make -C Rapport
	@make -C code clean
	@mkdir -p $(archive)
	@cp Rapport/Rapport_Projet_ASCO_THOUAN_JOURDAIN.pdf $(archive)/
	@mkdir -p $(archive)/code
	@cp -r ./Test $(archive)/
	@cp code/*.ml code/*.mll code/*.mly code/Makefile $(archive)/code/
	@cp README.md $(archive)/
	@tar -czf projet_THOUAN_JOURDAIN.tar.gz $(archive)
	@rm -rf $(archive)
	@echo "Archive created: projet_THOUAN_JOURDAIN.tar.gz"

