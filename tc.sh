cabal build --project-file=cabal.project.tc --builddir=dist-no-code $*

# Passing the ghc-options directly on the command line causes the
# dependencies to be rebuild. Thus, this workaround is necessary.
# See https://github.com/haskell/cabal/issues/7368.
#
# cabal build --ghc-options=-fno-code --ghc-options=-fwrite-interface --builddir=dist-no-code $*
