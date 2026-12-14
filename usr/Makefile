# Makefile — Deploy Emacs modules to their distribution repositories

.DEFAULT_GOAL := help

.PHONY: help zmachine downlink kaun

help:
	@echo "Available deployment targets:"
	@echo "  zmachine    Deploy Z-Machine"
	@echo "  downlink    Prepare Downlink for publication"
	@echo "  kaun        Prepare Kaun for publication"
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
	@cp -u "$(USR_DIR)/zmachine.el" "$(ZMachine_DIR)/zmachine.el"
	@cp -u "$(USR_DIR)/zmachine-README.md" "$(ZMachine_DIR)/README.md"
	@cp -u "$(GAMES_DIR)/merge-ifiction.py" "$(ZMachine_DIR)/merge-ifiction.py"
	@cp -u "$(GAMES_DIR)/babel.ifiction" "$(ZMachine_DIR)/babel.ifiction"
	@echo "Z-Machine deployment prepared in $(ZMachine_DIR)"

# Downlink distribution
downlink:
	@mkdir -p "$(HOME)/Documents/gemini/code"
	cp -p downlink.el "$(HOME)/Documents/gemini/code/"
	@echo "Downlink ready for publication."

# Kaun distribution
kaun:
	@mkdir -p "$(HOME)/Documents/gemini/code"
	cp -p kaun.el "$(HOME)/Documents/gemini/code/"
	@echo "Kaun ready for publication."

# Future targets:
# ind:
# calendar-data:
# local-holidays:

# LocalWords:  Downlink ZMachine
