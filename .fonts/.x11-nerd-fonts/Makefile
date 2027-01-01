define FONTS
	Fixed7x13-Regular.ttf
	Fixed7x13-Bold.ttf
	Fixed7x13-Oblique.ttf
	Fixed7x13NerdFontMono-Regular.ttf
	Fixed7x13NerdFontMono-Bold.ttf
	Fixed7x13NerdFontMono-Oblique.ttf
endef

.PHONY: all
all: $(strip $(FONTS))

FONTS_DIR := /usr/share/fonts/X11/misc

Fixed%-Regular.bdf: $(FONTS_DIR)/%.pcf.gz
	< $< gunzip | pcf2bdf | sed -e 's/^FAMILY_NAME .*/FAMILY_NAME "Fixed 7x13"/' > $@

Fixed%-Bold.bdf: $(FONTS_DIR)/%B.pcf.gz
	< $< gunzip | pcf2bdf | sed -e 's/^FAMILY_NAME .*/FAMILY_NAME "Fixed 7x13"/' > $@

Fixed%-Oblique.bdf: $(FONTS_DIR)/%O.pcf.gz
	< $< gunzip | pcf2bdf | sed -e 's/^FAMILY_NAME .*/FAMILY_NAME "Fixed 7x13"/; s/^WEIGHT_NAME .*/WEIGHT_NAME "Oblique"/' > $@

%.ttf: %.bdf
	-rm -f $@
	bitsnpicas convertbitmap -f ttf -o $@ $<

FONT_PATCHER := fontforge --script FontPatcher/font-patcher --complete --mono

%NerdFontMono-Regular.ttf: %-Regular.ttf .FontPatcher.zip.unzip ; $(FONT_PATCHER) $<
%NerdFontMono-Bold.ttf: %-Bold.ttf .FontPatcher.zip.unzip ; $(FONT_PATCHER) $<
%NerdFontMono-Oblique.ttf: %-Oblique.ttf .FontPatcher.zip.unzip ; $(FONT_PATCHER) $<

.INTERMEDIATE: nerd-fonts-releases-v3.5.1.json
nerd-fonts-releases-%.json:
	gh api repos/ryanoasis/nerd-fonts/releases/tags/$* > $@

.INTERMEDIATE: FontPatcher.zip
FontPatcher.zip: nerd-fonts-releases-v3.5.1.json

%.zip:
	curl -LSsf -o $@ "$$(jq -r '.assets[] | select(.name == "$@") | .browser_download_url' $<)"

.%.zip.unzip: %.zip
	unzip -d $* $<
	touch $@

.DELETE_ON_ERROR:
