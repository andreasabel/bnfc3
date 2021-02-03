.PHONY: default
default:
	cabal test
	cabal build

## Building

.PHONY: build
build :
	cabal build

.PHONY: test
test : build
	./bnfc3 --help
	./bnfc3 src/BNFC.cf

## Make tags

.PHONY: TAGS
TAGS :
	hasktags -e .

## Generate .cabal file

init-conf = \
  --package-name=bnfc3 \
  --version=3.0 \
  --license=BSD-3-Clause \
  --author="Andreas Abel and Beatrice Vergani" \
  --homepage="https://bnfc.digitalgrammars.com" \
  --libandexe \
  --source-dir=src \
  --application-dir=main \
  --tests \
  --test-dir=test \

#  --build-tool=happy --build-tool=alex \
#  --homepage="https://github.com/BNFC/bnfc-3" \

# Defaults:
#   --main-is=main/Main.hs \
#   --language=Haskell2010 \


.PHONY: init
init:
	cabal-3.5.0.0 init $(init-conf)


# EOF
