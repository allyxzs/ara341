;;;; pacote.lisp — definição do pacote ARA341.
;;;;
;;;; Todo o código do projeto vive neste pacote. Os módulos são carregados
;;;; em ordem por src/carregar.lisp: automatos, regex, gramatica, turing,
;;;; lambda, json, svg, demo, web e cli.

(defpackage #:ara341
  (:use #:cl)
  (:export
   ;; entrada
   #:main
   #:demo-texto
   ;; autômatos finitos
   #:criar-dfa #:dfa-estados #:dfa-alfabeto #:dfa-inicial #:dfa-finais
   #:dfa-transicao #:dfa-simular #:dfa-aceita-p
   #:criar-nfa #:nfa-estados #:nfa-alfabeto #:nfa-inicial #:nfa-finais
   #:fecho-epsilon #:nfa-aceita-p #:nfa->dfa
   #:minimizar-dfa #:dfa-equivalentes-p
   #:*dfa-termina-em-ab* #:*dfa-paridade-a-redundante*
   ;; expressões regulares
   #:regex-analisar #:regex-compilar #:regex-aceita-p #:regex->dfa-minimo
   ;; gramáticas e CYK
   #:criar-gramatica #:cyk-aceita-p
   #:*gramatica-anbn* #:*gramatica-palindromos-pares*
   ;; máquina de Turing
   #:criar-maquina-turing #:executar-turing #:maquina-turing-por-nome
   #:nomes-maquinas-turing #:demonstracao-parada
   ;; cálculo lambda
   #:lambda-analisar #:lambda-imprimir #:variaveis-livres
   #:alfa-converter #:substituir #:passo-beta #:normalizar
   #:church #:church-numero #:expandir-ambiente
   ;; hierarquia de Chomsky
   #:classifica-exemplo #:*exemplos-hierarquia*
   ;; json e svg
   #:json-texto #:json-numero #:json-booleano #:json-lista-textos
   #:json-objeto #:gerar-grafico-svg
   ;; web
   #:servir #:decodificar-url))
