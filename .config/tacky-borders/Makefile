include ~/_wsl_only.mk

.PHONY: all
all: sync

.PHONY: sync
sync:
	rsync -v --inplace config.yaml ~/.wsl/.config/tacky-borders/

.PHONY: watch-sync
watch-sync:
	watchexec -I -- make sync
