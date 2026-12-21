ROOT_DIR:=$(shell dirname $(realpath $(lastword $(MAKEFILE_LIST))))

.PHONY: all compile test test-local local-compile local-eunit local-ct local-dialyzer \
        dialyzer shell clean distclean docker-build docker-test dev-upgrade not-root

REBAR3 ?= rebar3
COMPOSE ?= docker compose -f docker-compose.test.yml
# The container builds into the bind-mounted tree, so it runs as the invoking
# user. docker-compose.test.yml reads RUN_AS for that.
export RUN_AS ?= $(shell id -u):$(shell id -g)

all: compile

compile:
	$(REBAR3) compile

test: docker-test

docker-build:
	$(COMPOSE) build

docker-test: docker-build
	$(COMPOSE) run --rm test

test-local: local-eunit local-dialyzer
	$(REBAR3) cover

# The compose service runs this before anything that builds: it bind-mounts
# the tree, and build output that root owns there cannot be reused or
# removed by the tree's owner.
not-root:
	@sh scripts/check-not-root

local-compile:
	$(REBAR3) compile

local-eunit:
	$(REBAR3) eunit

local-ct:
	$(REBAR3) ct

local-dialyzer:
	$(REBAR3) dialyzer

dialyzer:
	$(REBAR3) dialyzer

shell:
	$(REBAR3) shell

clean:
	$(REBAR3) clean

distclean: clean
	rm -rf _build
	$(COMPOSE) down -v

# Unlock before resolving because rebar3 upgrade can leave git branch
# dependencies pinned to stale refs while still exiting successfully.
# `unlock --all` is required, not optional: rebar3 REJECTS the bare
# `rebar3 unlock` form, so dropping the flag means nothing un-pins and
# the bump resolves against the refs already in rebar.lock.
# verify-erlang-lock then reports which refs actually MOVED, against the
# baseline snapshotted before the container runs -- a missing dep is
# fatal, an unchanged ref is not (a dep already at its tip correctly
# does not move).
dev-upgrade: docker-build
	@mkdir -p _build
	@sh scripts/verify-erlang-lock --snapshot > _build/rebar-lock.before
	@target='$(DEP)'; \
	if [ -z "$$target" ]; then \
		echo "Bumping all git deps to latest allowed refs..."; \
		unlock_cmd='rebar3 unlock --all'; \
		rm_cmd='rm -rf _build/default/lib _build/test/lib'; \
	else \
		echo "Bumping $$target..."; \
		unlock_cmd="rebar3 unlock $$target"; \
		rm_cmd="rm -rf _build/default/lib/$$target _build/test/lib/$$target"; \
	fi; \
	$(COMPOSE) run --rm test sh -c "make not-root && $$unlock_cmd && $$rm_cmd && rebar3 deps && rebar3 lock"
	@rc=0; sh scripts/verify-erlang-lock --since _build/rebar-lock.before $(DEP) || rc=$$?; \
		rm -f _build/rebar-lock.before; \
		exit $$rc
