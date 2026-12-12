;;;; demo.lisp — a hierarquia de Chomsky e a demonstração do ARA 341.
;;;;
;;;; A hierarquia de Chomsky organiza as linguagens pelo poder da máquina
;;;; que as reconhece:
;;;;
;;;;   regulares            ⊂  autômato finito (DFA/NFA/regex)
;;;;   livres de contexto   ⊂  autômato de pilha (gramática, CYK)
;;;;   decidíveis           ⊂  máquina de Turing que sempre para
;;;;   Turing-reconhecíveis ⊂  máquina de Turing que pode não parar
;;;;
;;;; Cada módulo deste projeto mora num andar da hierarquia — e o problema
;;;; da parada mostra que nem o andar mais alto decide tudo.

(in-package #:ara341)

(defparameter *exemplos-hierarquia*
  '(("palavras terminadas em ab" . :regular)
    ("(a|b)*abb" . :regular)
    ("a^n b^n (mesmo número de a's e b's)" . :livre-de-contexto)
    ("palíndromos pares" . :livre-de-contexto)
    ("incremento binário (sempre para)" . :decidivel)
    ("busy beaver de 3 estados (sempre para)" . :decidivel)
    ("o problema da parada" . :indecidivel))
  "Exemplos clássicos e o andar da hierarquia de cada um.")

(defun classifica-exemplo (nome)
  "O andar da hierarquia de Chomsky do exemplo NOME, ou NIL se desconhecido."
  (cdr (assoc nome *exemplos-hierarquia* :test #'string=)))

(defun nome-da-classe (classe)
  (case classe
    (:regular "regular")
    (:livre-de-contexto "livre de contexto")
    (:decidivel "decidível")
    (:indecidivel "indecidível")
    (otherwise "desconhecida")))

(defun sim-nao (valor)
  (if valor "sim" "não"))

(defun demo-texto ()
  "A demonstração completa do ARA 341 como texto determinístico em pt-BR.
Todos os valores são calculados de verdade pelos módulos do projeto."
  (with-output-to-string (saida)
    (flet ((linha (formato &rest argumentos)
             (apply #'format saida formato argumentos)
             (terpri saida)))
      (linha "ARA 341 — Teoria da Computação em Common Lisp")
      (linha "\"O que pode ser computado?\"")
      (linha "")
      (linha "== 1. Autômatos finitos ==")
      (multiple-value-bind (final caminho)
          (dfa-simular *dfa-termina-em-ab* "abab")
        (declare (ignore final))
        (linha "DFA \"termina em ab\" lendo \"abab\": ~{~a~^ -> ~} (aceita: ~a)"
               caminho (sim-nao (dfa-aceita-p *dfa-termina-em-ab* "abab"))))
      (linha "DFA \"termina em ab\" lendo \"aba\": aceita: ~a"
             (sim-nao (dfa-aceita-p *dfa-termina-em-ab* "aba")))
      (let ((minimo (minimizar-dfa *dfa-paridade-a-redundante*)))
        (linha "Minimização de Moore: paridade de a's, ~d estados -> ~d estados"
               (length (dfa-estados *dfa-paridade-a-redundante*))
               (length (dfa-estados minimo))))
      (multiple-value-bind (equivalentes testemunha)
          (dfa-equivalentes-p *dfa-termina-em-ab*
                              (regex->dfa-minimo "(a|b)*ab"))
        (declare (ignore testemunha))
        (linha "DFA \"termina em ab\" ≡ regex (a|b)*ab? ~a"
               (sim-nao equivalentes)))
      (multiple-value-bind (equivalentes testemunha)
          (dfa-equivalentes-p *dfa-termina-em-ab*
                              (regex->dfa-minimo "(a|b)*ba"))
        (declare (ignore equivalentes))
        (linha "DFA \"termina em ab\" ≡ regex (a|b)*ba? não; testemunha: \"~a\""
               testemunha))
      (linha "")
      (linha "== 2. Expressões regulares (Thompson) ==")
      (linha "regex (a|b)*abb aceita \"abb\": ~a; aceita \"ab\": ~a"
             (sim-nao (regex-aceita-p "(a|b)*abb" "abb"))
             (sim-nao (regex-aceita-p "(a|b)*abb" "ab")))
      (linha "DFA mínimo de (a|b)*abb: ~d estados"
             (length (dfa-estados (regex->dfa-minimo "(a|b)*abb"))))
      (linha "regex ab+c? aceita \"abbb\": ~a; aceita \"ac\": ~a"
             (sim-nao (regex-aceita-p "ab+c?" "abbb"))
             (sim-nao (regex-aceita-p "ab+c?" "ac")))
      (linha "")
      (linha "== 3. Gramáticas livres de contexto (CYK) ==")
      (linha "a^n b^n aceita \"aaabbb\": ~a; aceita \"aaabb\": ~a"
             (sim-nao (cyk-aceita-p *gramatica-anbn* "aaabbb"))
             (sim-nao (cyk-aceita-p *gramatica-anbn* "aaabb")))
      (linha "palíndromos pares aceita \"abba\": ~a; aceita \"abab\": ~a"
             (sim-nao (cyk-aceita-p *gramatica-palindromos-pares* "abba"))
             (sim-nao (cyk-aceita-p *gramatica-palindromos-pares* "abab")))
      (linha "")
      (linha "== 4. Máquina de Turing ==")
      (let ((resultado (executar-turing (maquina-turing-por-nome "incremento")
                                        "1011")))
        (linha "incremento binário: 1011 -> ~a em ~d passos"
               (getf resultado :fita) (getf resultado :passos)))
      (let ((resultado (executar-turing (maquina-turing-por-nome "palindromo")
                                        "abba")))
        (linha "palíndromo \"abba\": ~a em ~d passos"
               (if (eq (getf resultado :status) :aceita) "aceita" "rejeita")
               (getf resultado :passos)))
      (let ((resultado (executar-turing
                        (maquina-turing-por-nome "busy-beaver-2") "")))
        (linha "busy beaver BB(2): ~d passos, ~d uns (o máximo de 2 estados)"
               (getf resultado :passos) (getf resultado :uns)))
      (let ((resultado (executar-turing
                        (maquina-turing-por-nome "busy-beaver-3") "")))
        (linha "busy beaver BB(3): ~d uns em ~d passos (Σ(3) = 6, o máximo)"
               (getf resultado :uns) (getf resultado :passos)))
      (let ((resultado (executar-turing
                        (maquina-turing-por-nome "busy-beaver-3-lenta") "")))
        (linha "busy beaver lenta: ~d passos, ~d uns (S(3) = 21, o máximo)"
               (getf resultado :passos) (getf resultado :uns)))
      (let ((resultado (executar-turing (maquina-turing-por-nome "infinita")
                                        "" :max-passos 10)))
        (linha "máquina infinita com limite de 10 passos: status ~a"
               (string-downcase (symbol-name (getf resultado :status)))))
      (linha "")
      (linha "== 5. O problema da parada ==")
      (dolist (texto (demonstracao-parada))
        (linha "~a" texto))
      (linha "")
      (linha "== 6. Cálculo lambda ==")
      (multiple-value-bind (resultado passos terminou)
          (normalizar (expandir-ambiente
                       (lambda-analisar "(\\x. \\y. x) y")))
        (declare (ignore passos terminou))
        (linha "(λx. λy. x) y -> ~a (sem captura: o y livre continua livre)"
               (lambda-imprimir resultado)))
      (multiple-value-bind (resultado passos terminou)
          (normalizar (expandir-ambiente (lambda-analisar "soma 2 3")))
        (declare (ignore terminou))
        (linha "soma 2 3 = ~d (numerais de Church, ~d passos beta)"
               (church-numero resultado) passos))
      (multiple-value-bind (resultado passos terminou)
          (normalizar (expandir-ambiente (lambda-analisar "mult 3 4")))
        (declare (ignore terminou))
        (linha "mult 3 4 = ~d (~d passos beta)"
               (church-numero resultado) passos))
      (multiple-value-bind (resultado passos terminou)
          (normalizar (expandir-ambiente (lambda-analisar "fatorial 4")))
        (declare (ignore terminou))
        (linha "fatorial 4 = ~d (recursão via combinador Y, ~d passos beta)"
               (church-numero resultado) passos))
      (linha "")
      (linha "== 7. Hierarquia de Chomsky ==")
      (linha "regulares ⊂ livres de contexto ⊂ decidíveis ⊂ Turing-reconhecíveis")
      (dolist (exemplo *exemplos-hierarquia*)
        (linha "  ~a: ~a" (car exemplo) (nome-da-classe (cdr exemplo)))))))
