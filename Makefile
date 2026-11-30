.PHONY: help install clean clean-herbie egg-herbie nightly index start-server deploy coverage

help:
	@echo "Type 'make install' to install Herbie"
	@echo "Then type 'racket -l herbie web' to run it."

# A no-setup uninstall leaves Herbie's launcher in the info cache until setup.
install: NO_SETUP = --no-setup
install: FORCE_STALE_LAUNCHER = --force
install: clean-herbie egg-herbie egglog-herbie update
	raco setup --pkgs $$(racket infra/herbie-setup-packages.rkt)

clean: clean-herbie
	raco pkg remove --force --no-docs egg-herbie && echo "Uninstalled old egg-herbie" || :
	raco pkg remove --force --no-docs egg-herbie-linux && echo "Uninstalled old egg-herbie" || :
	raco pkg remove --force --no-docs egg-herbie-windows && echo "Uninstalled old egg-herbie" || :
	raco pkg remove --force --no-docs egg-herbie-osx && echo "Uninstalled old egg-herbie" || :
	raco pkg remove --force --no-docs egg-herbie-macosm1 && echo "Uninstalled old egg-herbie" || :

clean-herbie:
	raco pkg remove --force --no-docs $(NO_SETUP) herbie && echo "Uninstalled old herbie" || :

update:
	raco pkg install --update-deps --no-docs --auto $(FORCE_STALE_LAUNCHER) $(NO_SETUP) --name herbie src/
	raco pkg update --auto $(NO_SETUP) rival
	raco pkg update --auto $(NO_SETUP) rival3
	raco pkg update --name herbie --deps search-auto $(NO_SETUP) src/

egg-herbie:
	cargo build --release --manifest-path=egg-herbie/Cargo.toml
	raco pkg remove --force --no-docs $(NO_SETUP) egg-herbie && echo "Warning: uninstalling egg-herbie and reinstalling local version" || :
	raco pkg remove --force --no-docs $(NO_SETUP) egg-herbie-linux && echo "Warning: uninstalling egg-herbie and reinstalling local version" || :
	raco pkg remove --force --no-docs $(NO_SETUP) egg-herbie-windows && echo "Warning: uninstalling egg-herbie and reinstalling local version" || :
	raco pkg remove --force --no-docs $(NO_SETUP) egg-herbie-osx && echo "Warning: uninstalling egg-herbie and reinstalling local version" || :
	raco pkg remove --force --no-docs $(NO_SETUP) egg-herbie-macosm1 && echo "Warning: uninstalling egg-herbie and reinstalling local version" || :
	raco pkg install $(NO_SETUP) ./egg-herbie

egglog-herbie:
# Keep egglog's release artifacts in the user cache for fast rebuilds.
	cargo install --locked --target-dir "$(HOME)/.cache/herbie/egglog-target" --git "https://github.com/egraphs-good/egglog-experimental" egglog-experimental

distribution: minimal-distribution
	cp -r bench herbie-compiled/

minimal-distribution:
	mkdir -p herbie-compiled/
	cp README.md herbie-compiled/
	cp LICENSE.md herbie-compiled/
	cp logo.png herbie-compiled/
	raco exe -o herbie --orig-exe --embed-dlls --vv src/main.rkt
	[ ! -f herbie.exe ] || (raco distribute herbie-compiled herbie.exe && rm herbie.exe)
	[ ! -f herbie.app ] || (raco distribute herbie-compiled herbie.app && rm herbie.app)
	[ ! -f herbie ] || (raco distribute herbie-compiled herbie && rm herbie)

nightly:
	bash infra/nightly.sh bench reports --threads 2 --timeout 60

points.tar.xz:
	rm -rf dump-rival
	racket -y src/main.rkt report --threads yes --seed 1 --num-iters 0 --num-points 256/1000 \
		-o setup:preprocess -o reduce:regimes +o dump:rival bench reports/points
	tar -cJf $@ dump-rival

upgrade:
	git pull
	$(MAKE) install

start-server:
	racket -y src/main.rkt web --seed 1 --timeout 150 --threads 8 \
		--demo --public --prefix /demo/ --port 4053 --save-session www/demo/ \
		--log infra/server.log --quiet 2>&1

fmt:
	@raco fmt -i $(shell find egg-herbie src infra -name '*.rkt' -not -path 'src/platforms/*.rkt' -not -path 'infra/softposit.rkt')

coverage:
	@racket infra/coverage.rkt --benchmark $(or $(BENCH),bench/hamming) $(ARGS)

herbie.zip herbie.zip.CHECKSUM:
	raco pkg create src/
	mv src.zip herbie.zip
	mv src.zip.CHECKSUM herbie.zip.CHECKSUM

random-file:
	@find src infra -path '*/compiled/*' -prune \
		    -o -path 'infra/survey/*' -prune \
		    -o -type f -print | \
	sort -R | head -n1
