.PHONY: build test demo grafico serve clean

build:
	chmod +x bin/ara363
	./bin/ara363 --version

test: build
	./bin/ara363 test
	sh tests/testes.sh

demo: build
	./bin/ara363 demo

grafico: build
	./bin/ara363 grafico > assets/grafico.svg

serve: build
	./bin/ara363 serve

clean:
	rm -rf build
