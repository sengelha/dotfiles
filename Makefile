.PHONY: all install pull-nvim-lock
all:
	@python3 ./install.py

install: all

# lazy.nvim updates ~/.config/nvim/lazy-lock.json, which `make` copies from the
# repo. Copy it back after a :Lazy update so the change can be committed.
pull-nvim-lock:
	cp -p $(HOME)/.config/nvim/lazy-lock.json config/nvim/lazy-lock.json
