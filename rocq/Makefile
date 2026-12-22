# Build the Rocq port of OBJ3: check the theories, extract the interpreter
# to OCaml and compile it.
#
#   make          theories and _build/obj3
#   make test     compare with the recorded transcripts of the Lean port
#   make clean

BUILD = _build
VFILES = $(filter %.v,$(shell cat _CoqProject))
# Extract.v is compiled separately: it writes the OCaml files.
THEORIES = $(filter-out theories/Extract.v,$(VFILES))

.PHONY: all theories test clean

all: $(BUILD)/obj3

Makefile.rocq: _CoqProject
	rocq makefile -f _CoqProject -o $@

theories: Makefile.rocq
	$(MAKE) -f Makefile.rocq

$(BUILD)/obj3_core.ml: $(THEORIES) theories/Extract.v Makefile.rocq
	$(MAKE) -f Makefile.rocq
	mkdir -p $(BUILD)
	cd $(BUILD) && rocq c -Q ../theories Obj3 -o Extract.vo ../theories/Extract.v

$(BUILD)/obj3: $(BUILD)/obj3_core.ml bin/main.ml bin/host.ml
	cp bin/main.ml bin/host.ml $(BUILD)/
	cd $(BUILD) && ocamlfind ocamlopt -O3 -w -a -package zarith -linkpkg \
	    obj3_core.mli obj3_core.ml host.ml main.ml -o obj3

# Tests inside Rocq, then the extracted program.
test: all $(BUILD)/CertExample.vo $(BUILD)/Smoke.vo
	tests/run.sh

$(BUILD)/%.vo: tests/%.v $(BUILD)/obj3_core.ml
	rocq c -Q theories Obj3 -o $@ $<

clean:
	if [ -f Makefile.rocq ]; then $(MAKE) -f Makefile.rocq clean; fi
	rm -rf $(BUILD) Makefile.rocq Makefile.rocq.conf tests/out

.PHONY: wasm wasm-test
wasm: theories
	sh web/build.sh

wasm-test: wasm
	node web/test.cjs
