# Makefile — Deploy Emacs modules to their distribution repositories

.DEFAULT_GOAL := help

.PHONY: help zmachine

help:
	@echo "Available deployment targets:"
	@echo "  zmachine    Deploy Z-Machine"
	@echo "  ind         Deploy ind-emacs (not yet configured)"
	@echo
	@echo "Usage: make <target>"

USR_DIR := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))
GAMES_DIR := $(HOME)/Documents/Games

# Local directory containing distribution repositories.
DEPLOY_ROOT ?= $(HOME)/src

ZMachine_DIR := $(DEPLOY_ROOT)/zmachine

# Z-Machine — Frotz integration and iFiction catalogue
zmachine:
	@mkdir -p "$(ZMachine_DIR)"
	@cp "$(USR_DIR)/zmachine.el" \
	    "$(ZMachine_DIR)/zmachine.el"
	@cp "$(USR_DIR)/zmachine-README.md" \
	    "$(ZMachine_DIR)/README.md"
	@cp "$(GAMES_DIR)/merge-ifiction.py" \
	    "$(ZMachine_DIR)/merge-ifiction.py"
	@cp "$(GAMES_DIR)/babel.ifiction" \
	    "$(ZMachine_DIR)/babel.ifiction"
	@echo "Z-Machine deployment prepared in $(ZMachine_DIR)"

# Future targets:
# ind:
# calendar-data:
# local-holidays:
