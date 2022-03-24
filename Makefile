all:
	cabal build
	ln -sf dist/build/scroll/scroll

hackage:
	@cabal sdist
	@cabal upload dist/*.tar.gz

clean:
	cabal clean
