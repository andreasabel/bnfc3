GHC_MAJOR_VERSION := $(shell ghc --numeric-version | cut -d. -f1-2)
SED=gsed

.PHONY: default
default:
	cabal build --enable-tests
	cabal test

## Testing

.PHONY: accept
accept:
	cabal test --test-options=--accept \
          bnfc3-test-check \
          bnfc3-test-haskell \
          bnfc3-test-haskell-printer \
          bnfc3-test-haskell-makefile \
          bnfc3-test-agda \
          bnfc3-test-latex \
          bnfc3-test-txt2tags \

.PHONY: test
test :
	cabal test
	./bnfc3 src/BNFC.cf

.PHONY: check
check :
	cabal test bnfc3-test-check

## Building

.PHONY: build
build :
	cabal build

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
