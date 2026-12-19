.PHONY: all build test bench demo serve clean

all: build

build:
	dune build

test:
	dune runtest

bench:
	dune exec chibisat -- bench

demo:
	dune exec chibisat -- demo

serve:
	dune exec chibisat -- serve --port 8080

clean:
	dune clean
