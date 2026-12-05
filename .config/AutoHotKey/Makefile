include ~/_wsl_only.mk

.PHONY: all
all: sync

FILES=$(wildcard *.ahk lib/*.ahk bin/*.ahk)

.PHONY: sync
sync:
	rsync -v --inplace --copy-links --relative $(FILES) ~/.wsl/.config/AutoHotKey/

.PHONY: watch-sync
watch-sync:
	watchexec -I -- make sync
