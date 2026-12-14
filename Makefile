# Triggerfish serves one bundle per page, so a change to shared code leaves
# every page stale until `make` rebuilds them all.
PAGES = Odonus:odonus Melichthys:melichthys Vetula:vetula Balistes:balistes Selene:selene Dashboard:dashboard Conspicillum:conspicillum Cenote:cenote

.PHONY: bundles gpl-free stamp
bundles: gpl-free
	@touch .bundle-start
	spago build
	@for p in $(PAGES); do \
	  m=$${p%%:*}; f=$${p##*:}; \
	  spago bundle --module Triggerfish.$$m.Main --outfile public/$$f.js || exit 1; \
	done
	@# Every bundle must have been written by THIS run: a build that quietly
	@# bundled nothing leaves the pages serving yesterday's code. The last line
	@# is the proof to look for.
	@n=0; for f in $(foreach p,$(PAGES),public/$(lastword $(subst :, ,$(p))).js); do \
	  [ $$f -nt .bundle-start ] || { echo "✗ STALE: $$f was not rewritten by this build"; exit 1; }; n=$$((n+1)); \
	done; echo "✓ $$n bundles fresh"
	@$(MAKE) --no-print-directory stamp

# Each page asks for its bundle at an address carrying the bundle's hash
# (scripts/stamp.mjs), so a browser keeps an unchanged bundle and fetches a
# rebuilt one, behind any server, with or without caching headers. The stamps
# stay out of git: the jsstamp clean filter (.gitattributes) commits them as
# v=dev, so a build leaves `git status` clean.
stamp:
	@git config filter.jsstamp.clean "sed -E 's/(\.js\?v=)[0-9a-f]{10}\"/\1dev\"/g'"
	@node scripts/stamp.mjs --root public public/*.html public/*/index.html

# The static sites at trigger-fish.app (docs/kb/plans/vetula-one-surface.md):
# one per app that makes music with no rig, staged beside the apex site in
# cloudflare-sites, each its page as index.html, its bundle minified, the
# widgets' stylesheet and the icon. Published with `quartermaster publish`
# from cloudflare-sites/triggerfish-<app>/compose.yml.
#
# `make static` stages every app and the apex. One app alone, leaving the
# others and the Gazette as they were last staged:
#   make static-apps STATIC=Melichthys:melichthys
SITES = ../../../cloudflare-sites
STATIC = Vetula:vetula Odonus:odonus Melichthys:melichthys

.PHONY: static static-apps static-apex
static: static-apps static-apex

static-apps: gpl-free
	spago build
	@for p in $(STATIC); do \
	  m=$${p%%:*}; f=$${p##*:}; d=$(SITES)/triggerfish-$$f; \
	  mkdir -p $$d; \
	  spago bundle --module Triggerfish.$$m.Main --minify --outfile $$d/$$f.js || exit 1; \
	  cp public/$$f.html $$d/index.html; \
	  perl -0pi -e 's#<head>#<head>\n  <!-- the web build: reach for nothing on the visitor machine unasked (Triggerfish.Web) -->\n  <script>window.TRIGGERFISH_WEB = true;</script>#' $$d/index.html; \
	  cp public/halogen-widgets.css public/favicon.svg $$d/; \
	  $(MAKE) --no-print-directory static-geode GEODE_TO=$$d/geode || exit 1; \
	  node scripts/stamp.mjs $$d/index.html || exit 1; \
	  echo "✓ $$d"; \
	done

# Solo on one site: the Dashboard and every page that makes music with no rig,
# side by side at trigger-fish.app, laid out as :3023 lays them out so their
# links to one another hold. One origin is what lets the pages hear each other
# (the tab bus, Odonus following Vetula's harmony), which separate subdomains
# never can. One Geode distribution serves them all. Beside the apex's own
# index.html (the landing page) and the Gazette, which this leaves alone.
SOLO = Dashboard:dashboard Vetula:vetula Odonus:odonus Melichthys:melichthys Cenote:cenote
SOLO_TO = $(SITES)/triggerfish
.PHONY: static-solo
static-solo: gpl-free
	spago build
	@for p in $(SOLO); do \
	  m=$${p%%:*}; f=$${p##*:}; \
	  spago bundle --module Triggerfish.$$m.Main --minify --outfile $(SOLO_TO)/$$f.js || exit 1; \
	  perl -0pe 's#<head>#<head>\n  <!-- the web build: reach for nothing on the visitor machine unasked (Triggerfish.Web) -->\n  <script>window.TRIGGERFISH_WEB = true;</script>#' public/$$f.html > $(SOLO_TO)/$$f.html; \
	done
	@cp public/halogen-widgets.css public/favicon.svg $(SOLO_TO)/
	@$(MAKE) --no-print-directory static-geode GEODE_TO=$(SOLO_TO)/geode
	@node scripts/stamp.mjs $(foreach p,$(SOLO),$(SOLO_TO)/$(lastword $(subst :, ,$(p))).html)
	@echo "✓ $(SOLO_TO): $(foreach p,$(SOLO),$(lastword $(subst :, ,$(p))).html)"

# Geode's distribution (geode-web's web/, every file its version.json lists,
# and the two it imports from), at /geode/ on a static site, where the page
# loads its synths (Triggerfish.Geode's `distribution`): each machine plays
# its own synth there as at home (AC, 2026-12-14). All MIT.
GEODE = ../../geode-web/web
.PHONY: static-geode
static-geode:
	@test -n "$(GEODE_TO)" || { echo "✗ static-geode needs GEODE_TO"; exit 1; }
	@rm -rf $(GEODE_TO) && mkdir -p $(GEODE_TO)/wasm
	@cp $(GEODE)/version.json $(GEODE)/geode.js $(GEODE_TO)/
	@node -e 'const v=require(process.argv[1]); for (const f of v.files) console.log(f)' $(abspath $(GEODE))/version.json \
	  | while read f; do cp $(GEODE)/$$f $(GEODE_TO)/$$f || exit 1; done
	@echo "  ✓ geode $$(node -p 'require(process.argv[1]).version' $(abspath $(GEODE))/version.json) → $(GEODE_TO)"

static-apex:
	@# the apex, trigger-fish.app: the Gazette, its two playable machines
	@# pointed at their sites and the rest at the installed rig
	@a=$(SITES)/triggerfish; mkdir -p $$a/img; \
	  sed -e 's#href="vetula.html"#href="https://vetula.trigger-fish.app"#g' \
	      -e 's#href="odonus.html"#href="https://odonus.trigger-fish.app"#g' \
	      -e 's#href="\(balistes.html\|selene.html\|dashboard.html\|/limulus/\|/conspicillum/\|/quadrat.html\)"#href="index.html\#installed"#g' \
	      public/about.html > $$a/gazette.html; \
	  cp public/img/verrill-architeuthis-1882.webp public/img/CREDITS.md $$a/img/; \
	  cp public/favicon.svg $$a/; \
	  echo "✓ $$a/gazette.html"

# Triggerfish is MIT and must not compile in Littorina, Tidal's engine, which
# is GPL (docs/kb/plans/gpl-boundary-review.md). Every Tidal evaluation is the
# rig's (Architeuthis). This refuses a build that brings it back.
gpl-free:
	@if grep -n 'littorina' spago.yaml; then echo "✗ GPL: spago.yaml names littorina"; exit 1; fi
	@if grep -rnE '^import (Tidal|Haskell)\.' src test; then echo "✗ GPL: Littorina's modules imported above"; exit 1; fi
	@echo "✓ no Littorina"
