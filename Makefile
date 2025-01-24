GHC_MAJOR_VERSION := $(shell ghc --numeric-version | cut -d. -f1-2)
SED=gsed

.PHONY: default
default:
	cabal build --enable-tests all
	cabal test all

## Testing

.PHONY: accept
accept:
	cabal test --test-options=--accept all

## Building

.PHONY: build
build :
	cabal build all

.PHONY: test
test : build
	./bnfc3 --help
	./bnfc3 src/BNFC.cf


# From agda/agda:/Makefile
.PHONY: type-check
type-check:
	@-cabal v1-build --builddir=dist-${GHC_MAJOR_VERSION}-no-code \
          --ghc-options=-fno-code \
          --ghc-options=-fwrite-interface \
          2>&1 \
          | $(SED) -e '/.*dist.*build.*: No such file or directory/d' \
                   -e '/.*Warning: the following files would be used as linker inputs, but linking is not being done:.*/d'

# Before the first run of type-check we need to install the dependencies
type-check-deps:
	@cabal v1-install --disable-documentation --enable-tests --only-dependencies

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
