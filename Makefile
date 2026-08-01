PACKAGE_NAME := rhombulary

default : setup

-include local.mk

setup :
	raco setup $(PACKAGE_NAME)

clean-racket :
	find . -name compiled -type d -print0 | xargs -0 --no-run-if-empty rm -r

check-pkg-deps :
	raco setup --check-pkg-deps $(PACKAGE_NAME)

raco-install :
	raco pkg install --link --name $(PACKAGE_NAME) $(PWD)

raco-uninstall :
	raco pkg uninstall $(PACKAGE_NAME)

test :
	raco test .

doc : html-doc

# nicer, but not supported for a GitHub README
html-doc :
	scribble ++main-xref-in --redirect-main http://docs.racket-lang.org/ --html --dest api-doc --dest-name index.html $(PACKAGE_NAME).scrbl
