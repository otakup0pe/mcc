ROOT_DIR:=$(shell dirname $(realpath $(lastword $(MAKEFILE_LIST))))

.PHONY: all compile test test-local local-compile local-eunit local-ct local-dialyzer \
        dialyzer shell clean distclean docker-build docker-test dev-upgrade not-root

REBAR3 ?= rebar3
COMPOSE ?= docker compose -f docker-compose.test.yml
# The test container runs as the invoking user (read by docker-compose.test.yml).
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

# Keeps root-owned build output out of the bind-mounted tree.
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

# Bump git deps (all, or DEP=name). Unlock first: `rebar3 upgrade` can
# keep branch deps on stale refs, and bare `rebar3 unlock` is rejected.
# verify-erlang-lock then reports which refs moved.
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
