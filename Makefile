all:
	@find . | grep -v /.git/ | grep -v /tmp/ | grep -v /dist/ | grep -v /doc/ | egrep '\.hs$$' | xargs hothasktags 2>/dev/null | sort > tags
	cabal build
	ln -sf dist/build/scroll/scroll

hackage:
	@cabal sdist
	@cabal upload dist/*.tar.gz

clean:
	cabal clean
