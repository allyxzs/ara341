# Makefile do ARA 341 — Teoria da Computação em Common Lisp.
# Requer o SBCL (variável SBCL pode apontar para outro executável).
SBCL ?= sbcl

.PHONY: build test demo serve clean

# Compila todos os módulos para build/*.fasl (verifica que o código
# compila sem erros; em tempo de execução o lançador carrega as fontes).
build:
	$(SBCL) --script tools/build.lisp

# Roda a suíte de testes (harness próprio, sem framework externo).
test:
	$(SBCL) --script tests/test_ara341.lisp

# Demonstração completa no terminal.
demo:
	SBCL="$(SBCL)" ./bin/ara341 demo

# Servidor web em http://127.0.0.1:3410/
serve:
	SBCL="$(SBCL)" ./bin/ara341 serve

clean:
	rm -rf build
	find . -name '*.fasl' -delete
