;;;; test_ara341.lisp — testes do ARA 341, harness próprio sem framework.
;;;;
;;;; Rode com `make test` ou `sbcl --script tests/test_ara341.lisp`.
;;;; Sai com código 0 se tudo passar, 1 se algo falhar.

(require :asdf)

(let ((raiz (make-pathname
             :directory (butlast (pathname-directory *load-truename*)))))
  (load (merge-pathnames "src/carregar.lisp" raiz)
        :external-format :utf-8)
  (defparameter *raiz-do-projeto* raiz))

(defpackage #:test-ara341
  (:use #:cl #:ara341))

(in-package #:test-ara341)

(defvar *total* 0)
(defvar *falhas* 0)

(defmacro verifica (descricao forma)
  "Verifica que FORMA é verdadeira."
  `(progn
     (incf *total*)
     (handler-case
         (unless ,forma
           (incf *falhas*)
           (format t "FALHOU: ~a~%" ,descricao))
       (error (condicao)
         (incf *falhas*)
         (format t "FALHOU (erro): ~a — ~a~%" ,descricao condicao)))))

(defmacro verifica-igual (descricao esperado forma)
  "Verifica que FORMA é EQUAL ao valor ESPERADO."
  `(progn
     (incf *total*)
     (handler-case
         (let ((obtido ,forma)
               (esperado ,esperado))
           (unless (equal obtido esperado)
             (incf *falhas*)
             (format t "FALHOU: ~a — esperado ~s, obtido ~s~%"
                     ,descricao esperado obtido)))
       (error (condicao)
         (incf *falhas*)
         (format t "FALHOU (erro): ~a — ~a~%" ,descricao condicao)))))

(defmacro verifica-erro (descricao forma)
  "Verifica que FORMA sinaliza um erro."
  `(progn
     (incf *total*)
     (handler-case
         (progn ,forma
                (incf *falhas*)
                (format t "FALHOU: ~a — nenhum erro foi sinalizado~%"
                        ,descricao))
       (error () nil))))

(defun numero-da-expressao (expressao)
  "Normaliza a expressão lambda e devolve o numeral de Church resultante."
  (church-numero (normalizar (expandir-ambiente (lambda-analisar expressao)))))

;;; ------------------------------------------------------------------
;;; Autômatos finitos
;;; ------------------------------------------------------------------

(verifica "DFA termina-em-ab aceita \"ab\""
          (dfa-aceita-p *dfa-termina-em-ab* "ab"))
(verifica "DFA termina-em-ab aceita \"abab\""
          (dfa-aceita-p *dfa-termina-em-ab* "abab"))
(verifica "DFA termina-em-ab aceita \"aab\""
          (dfa-aceita-p *dfa-termina-em-ab* "aab"))
(verifica "DFA termina-em-ab rejeita \"aba\""
          (not (dfa-aceita-p *dfa-termina-em-ab* "aba")))
(verifica "DFA termina-em-ab rejeita a palavra vazia"
          (not (dfa-aceita-p *dfa-termina-em-ab* "")))
(verifica "DFA termina-em-ab rejeita \"b\""
          (not (dfa-aceita-p *dfa-termina-em-ab* "b")))
(verifica-igual "caminho de \"abab\" no DFA"
                '("q0" "q1" "q2" "q1" "q2")
                (nth-value 1 (dfa-simular *dfa-termina-em-ab* "abab")))
(verifica-igual "transição q0 --a--> q1"
                "q1"
                (dfa-transicao *dfa-termina-em-ab* "q0" #\a))
(verifica "paridade de a's aceita a palavra vazia (0 é par)"
          (dfa-aceita-p *dfa-paridade-a-redundante* ""))
(verifica "paridade de a's aceita \"aa\""
          (dfa-aceita-p *dfa-paridade-a-redundante* "aa"))
(verifica "paridade de a's aceita \"aba\" (2 a's)"
          (dfa-aceita-p *dfa-paridade-a-redundante* "aba"))
(verifica "paridade de a's rejeita \"a\""
          (not (dfa-aceita-p *dfa-paridade-a-redundante* "a")))
(verifica-igual "minimização de Moore: paridade 4 -> 2 estados"
                2
                (length (dfa-estados
                         (minimizar-dfa *dfa-paridade-a-redundante*))))
(verifica "DFA minimizado da paridade aceita \"aa\""
          (dfa-aceita-p (minimizar-dfa *dfa-paridade-a-redundante*) "aa"))
(verifica "DFA minimizado da paridade rejeita \"a\""
          (not (dfa-aceita-p (minimizar-dfa *dfa-paridade-a-redundante*)
                             "a")))
(verifica-igual "termina-em-ab já é mínimo: 3 estados"
                3
                (length (dfa-estados (minimizar-dfa *dfa-termina-em-ab*))))
(verifica "minimização descarta estado inalcançável"
          (= 2 (length
                (dfa-estados
                 (minimizar-dfa
                  (criar-dfa '("q0" "q1" "q2" "q3" "isolado")
                             (list #\a #\b)
                             '(("q0" #\a "q1") ("q0" #\b "q2")
                               ("q1" #\a "q0") ("q1" #\b "q3")
                               ("q2" #\a "q3") ("q2" #\b "q0")
                               ("q3" #\a "q2") ("q3" #\b "q1")
                               ("isolado" #\a "isolado")
                               ("isolado" #\b "isolado"))
                             "q0" '("q0" "q2")))))))
(verifica "DFA incompleto trava a simulação"
          (null (dfa-simular (criar-dfa '("q0") (list #\a) '() "q0" '("q0"))
                             "a")))
(verifica "DFA incompleto rejeita ao travar"
          (not (dfa-aceita-p (criar-dfa '("q0") (list #\a) '() "q0" '("q0"))
                             "a")))

(let ((nfa (criar-nfa '("q0" "q1" "q2") (list #\a)
                      '(("q0" nil "q1") ("q1" #\a "q2"))
                      "q0" '("q2"))))
  (verifica "fecho-ε de q0 alcança q1"
            (member "q1" (fecho-epsilon nfa '("q0")) :test #'equal))
  (verifica "NFA com ε aceita \"a\"" (nfa-aceita-p nfa "a"))
  (verifica "NFA com ε rejeita a palavra vazia"
            (not (nfa-aceita-p nfa "")))
  (verifica "NFA com ε rejeita \"aa\"" (not (nfa-aceita-p nfa "aa"))))

(let ((dfa (nfa->dfa (regex-compilar "(a|b)*abb"))))
  (verifica "subconjuntos: DFA de (a|b)*abb aceita \"abb\""
            (dfa-aceita-p dfa "abb"))
  (verifica "subconjuntos: DFA de (a|b)*abb aceita \"babb\""
            (dfa-aceita-p dfa "babb"))
  (verifica "subconjuntos: DFA de (a|b)*abb rejeita \"ab\""
            (not (dfa-aceita-p dfa "ab"))))

(verifica "equivalência: termina-em-ab ≡ (a|b)*ab"
          (dfa-equivalentes-p *dfa-termina-em-ab*
                              (regex->dfa-minimo "(a|b)*ab")))
(verifica "equivalência: um DFA é equivalente a si mesmo"
          (dfa-equivalentes-p *dfa-termina-em-ab* *dfa-termina-em-ab*))
(multiple-value-bind (equivalentes testemunha)
    (dfa-equivalentes-p *dfa-termina-em-ab* (regex->dfa-minimo "(a|b)*ba"))
  (verifica "termina-em-ab ≢ (a|b)*ba" (not equivalentes))
  (verifica "a testemunha distingue os dois DFAs"
            (not (eq (dfa-aceita-p *dfa-termina-em-ab* testemunha)
                     (regex-aceita-p "(a|b)*ba" testemunha)))))

;;; ------------------------------------------------------------------
;;; Expressões regulares (Thompson)
;;; ------------------------------------------------------------------

(verifica "a*b aceita \"b\"" (regex-aceita-p "a*b" "b"))
(verifica "a*b aceita \"aaab\"" (regex-aceita-p "a*b" "aaab"))
(verifica "a*b rejeita \"a\"" (not (regex-aceita-p "a*b" "a")))
(verifica "a*b rejeita \"ba\"" (not (regex-aceita-p "a*b" "ba")))
(verifica "(ab)+ aceita \"ababab\"" (regex-aceita-p "(ab)+" "ababab"))
(verifica "(ab)+ rejeita a palavra vazia"
          (not (regex-aceita-p "(ab)+" "")))
(verifica "(ab)+ rejeita \"aba\"" (not (regex-aceita-p "(ab)+" "aba")))
(verifica "a|b|c aceita \"b\"" (regex-aceita-p "a|b|c" "b"))
(verifica "a|b|c rejeita \"d\"" (not (regex-aceita-p "a|b|c" "d")))
(verifica "a|b|c rejeita \"ab\" (casamento inteiro)"
          (not (regex-aceita-p "a|b|c" "ab")))
(verifica "a?b aceita \"b\"" (regex-aceita-p "a?b" "b"))
(verifica "a?b aceita \"ab\"" (regex-aceita-p "a?b" "ab"))
(verifica "a?b rejeita \"aab\"" (not (regex-aceita-p "a?b" "aab")))
(verifica "(a|b)*abb aceita \"abb\"" (regex-aceita-p "(a|b)*abb" "abb"))
(verifica "(a|b)*abb aceita \"aabb\"" (regex-aceita-p "(a|b)*abb" "aabb"))
(verifica "(a|b)*abb aceita \"babb\"" (regex-aceita-p "(a|b)*abb" "babb"))
(verifica "(a|b)*abb rejeita \"ab\"" (not (regex-aceita-p "(a|b)*abb" "ab")))
(verifica "(a|b)*abb rejeita \"abba\""
          (not (regex-aceita-p "(a|b)*abb" "abba")))
(verifica "\\* casa um asterisco literal" (regex-aceita-p "\\*" "*"))
(verifica "\\* rejeita \"a\"" (not (regex-aceita-p "\\*" "a")))
(verifica "padrão vazio aceita a palavra vazia" (regex-aceita-p "" ""))
(verifica "padrão vazio rejeita \"a\"" (not (regex-aceita-p "" "a")))
(verifica "(a*)* aceita \"aaa\" sem travar nos ε"
          (regex-aceita-p "(a*)*" "aaa"))
(verifica "ab+c? aceita \"abbb\"" (regex-aceita-p "ab+c?" "abbb"))
(verifica "ab+c? rejeita \"ac\"" (not (regex-aceita-p "ab+c?" "ac")))
(verifica-erro "padrão \"(ab\" é inválido" (regex-compilar "(ab"))
(verifica-erro "padrão \"*a\" é inválido" (regex-compilar "*a"))
(verifica-erro "padrão \"ab)\" é inválido" (regex-compilar "ab)"))
(verifica-igual "DFA mínimo de (a|b)*abb tem 4 estados"
                4
                (length (dfa-estados (regex->dfa-minimo "(a|b)*abb"))))
(verifica-igual "DFA mínimo de a*b tem 3 estados (com sumidouro)"
                3
                (length (dfa-estados (regex->dfa-minimo "a*b"))))
(verifica-igual "DFA mínimo de (a|b)* tem 1 estado"
                1
                (length (dfa-estados (regex->dfa-minimo "(a|b)*"))))

;;; ------------------------------------------------------------------
;;; Gramáticas e CYK
;;; ------------------------------------------------------------------

(verifica "a^n b^n aceita \"ab\"" (cyk-aceita-p *gramatica-anbn* "ab"))
(verifica "a^n b^n aceita \"aabb\"" (cyk-aceita-p *gramatica-anbn* "aabb"))
(verifica "a^n b^n aceita \"aaabbb\""
          (cyk-aceita-p *gramatica-anbn* "aaabbb"))
(verifica "a^n b^n rejeita \"aab\""
          (not (cyk-aceita-p *gramatica-anbn* "aab")))
(verifica "a^n b^n rejeita \"abb\""
          (not (cyk-aceita-p *gramatica-anbn* "abb")))
(verifica "a^n b^n rejeita \"ba\""
          (not (cyk-aceita-p *gramatica-anbn* "ba")))
(verifica "a^n b^n rejeita a palavra vazia"
          (not (cyk-aceita-p *gramatica-anbn* "")))
(verifica "a^n b^n rejeita \"aaaabbb\""
          (not (cyk-aceita-p *gramatica-anbn* "aaaabbb")))
(verifica "palíndromos pares aceita \"aa\""
          (cyk-aceita-p *gramatica-palindromos-pares* "aa"))
(verifica "palíndromos pares aceita \"bb\""
          (cyk-aceita-p *gramatica-palindromos-pares* "bb"))
(verifica "palíndromos pares aceita \"abba\""
          (cyk-aceita-p *gramatica-palindromos-pares* "abba"))
(verifica "palíndromos pares aceita \"baab\""
          (cyk-aceita-p *gramatica-palindromos-pares* "baab"))
(verifica "palíndromos pares aceita \"aaaa\""
          (cyk-aceita-p *gramatica-palindromos-pares* "aaaa"))
(verifica "palíndromos pares rejeita \"abab\""
          (not (cyk-aceita-p *gramatica-palindromos-pares* "abab")))
(verifica "palíndromos pares rejeita \"ab\""
          (not (cyk-aceita-p *gramatica-palindromos-pares* "ab")))
(verifica "palíndromos pares rejeita a palavra vazia"
          (not (cyk-aceita-p *gramatica-palindromos-pares* "")))

;;; ------------------------------------------------------------------
;;; Máquina de Turing
;;; ------------------------------------------------------------------

(defun roda (nome entrada &key (max-passos 10000))
  (executar-turing (maquina-turing-por-nome nome) entrada
                   :max-passos max-passos))

(verifica-igual "incremento: 1011 -> 1100"
                "1100" (getf (roda "incremento" "1011") :fita))
(verifica-igual "incremento: status aceita"
                :aceita (getf (roda "incremento" "1011") :status))
(verifica-igual "incremento: 111 -> 1000"
                "1000" (getf (roda "incremento" "111") :fita))
(verifica-igual "incremento: 0 -> 1"
                "1" (getf (roda "incremento" "0") :fita))
(verifica-igual "incremento: entrada vazia -> 1"
                "1" (getf (roda "incremento" "") :fita))
(verifica-igual "incremento: 1000 -> 1001"
                "1001" (getf (roda "incremento" "1000") :fita))
(verifica-igual "palíndromo aceita \"abba\""
                :aceita (getf (roda "palindromo" "abba") :status))
(verifica-igual "palíndromo aceita \"aba\""
                :aceita (getf (roda "palindromo" "aba") :status))
(verifica-igual "palíndromo aceita \"aa\""
                :aceita (getf (roda "palindromo" "aa") :status))
(verifica-igual "palíndromo aceita \"a\""
                :aceita (getf (roda "palindromo" "a") :status))
(verifica-igual "palíndromo aceita a palavra vazia"
                :aceita (getf (roda "palindromo" "") :status))
(verifica-igual "palíndromo rejeita \"ab\""
                :rejeita (getf (roda "palindromo" "ab") :status))
(verifica-igual "palíndromo rejeita \"aab\""
                :rejeita (getf (roda "palindromo" "aab") :status))
(verifica-igual "palíndromo rejeita \"abab\""
                :rejeita (getf (roda "palindromo" "abab") :status))
(verifica-igual "BB(2) para em 6 passos"
                6 (getf (roda "busy-beaver-2" "") :passos))
(verifica-igual "BB(2) deixa 4 uns"
                4 (getf (roda "busy-beaver-2" "") :uns))
(verifica-igual "BB(3) deixa 6 uns, Σ(3) = 6"
                6 (getf (roda "busy-beaver-3" "") :uns))
(verifica-igual "BB(3) campeã em uns para em 13 passos"
                13 (getf (roda "busy-beaver-3" "") :passos))
(verifica-igual "BB(3) lenta para em 21 passos, S(3) = 21"
                21 (getf (roda "busy-beaver-3-lenta" "") :passos))
(verifica-igual "BB(3) lenta deixa 5 uns"
                5 (getf (roda "busy-beaver-3-lenta" "") :uns))
(verifica-igual "máquina infinita bate no limite de passos"
                :limite (getf (roda "infinita" "" :max-passos 50) :status))
(verifica-igual "máquina infinita executa exatamente o limite"
                50 (getf (roda "infinita" "" :max-passos 50) :passos))
(verifica "máquina por nome existe" (maquina-turing-por-nome "incremento"))
(verifica "máquina desconhecida devolve NIL"
          (null (maquina-turing-por-nome "nao-existe")))
(verifica "lista de máquinas inclui busy-beaver-3"
          (member "busy-beaver-3" (nomes-maquinas-turing) :test #'string=))
(verifica "demonstração da parada tem o argumento diagonal"
          (some (lambda (linha) (search "indecidível" linha))
                (demonstracao-parada)))

;;; ------------------------------------------------------------------
;;; Cálculo lambda
;;; ------------------------------------------------------------------

(verifica-igual "parser e impressão da identidade"
                "λx. x" (lambda-imprimir (lambda-analisar "\\x. x")))
(verifica-igual "parser aceita o símbolo λ"
                "λx. x" (lambda-imprimir (lambda-analisar "λx. x")))
(verifica-igual "aplicação associa à esquerda"
                "a b c" (lambda-imprimir (lambda-analisar "a b c")))
(verifica-igual "λx y. x é açúcar para λx. λy. x"
                "λx. λy. x" (lambda-imprimir (lambda-analisar "\\x y. x")))
(verifica-igual "alfa-conversão: λx. x vira λy. y"
                "λy. y"
                (lambda-imprimir
                 (alfa-converter (lambda-analisar "\\x. x")
                                 (intern "y" :ara341))))
(verifica "variáveis livres de λx. x y são {y}"
          (equal (variaveis-livres (lambda-analisar "\\x. x y"))
                 (list (intern "y" :ara341))))
(verifica-igual "substituição sem captura: (λx. λy. x) y -> λy1. y"
                "λy1. y"
                (lambda-imprimir
                 (normalizar (lambda-analisar "(\\x. \\y. x) y"))))
(verifica-igual "substituição direta renomeia para não capturar"
                "λy1. y"
                (lambda-imprimir
                 (substituir (lambda-analisar "\\y. x")
                             (intern "x" :ara341)
                             (intern "y" :ara341))))
(verifica-igual "combinador K: (λx. λy. x) a b -> a"
                "a"
                (lambda-imprimir
                 (normalizar (lambda-analisar "(\\x. \\y. x) a b"))))
(multiple-value-bind (resultado passos terminou)
    (normalizar (lambda-analisar "(\\x. x) z"))
  (verifica-igual "identidade aplicada: (λx. x) z -> z"
                  "z" (lambda-imprimir resultado))
  (verifica-igual "identidade aplicada leva 1 passo beta" 1 passos)
  (verifica "identidade aplicada termina" terminou))
(verifica-igual "numeral de Church 0" 0 (church-numero (church 0)))
(verifica-igual "numeral de Church 5" 5 (church-numero (church 5)))
(verifica "λx. x não é numeral de Church"
          (null (church-numero (lambda-analisar "\\x. x"))))
(verifica-igual "soma 2 3 = 5" 5 (numero-da-expressao "soma 2 3"))
(verifica-igual "soma 0 0 = 0" 0 (numero-da-expressao "soma 0 0"))
(verifica-igual "soma 4 5 = 9" 9 (numero-da-expressao "soma 4 5"))
(verifica-igual "mult 3 4 = 12" 12 (numero-da-expressao "mult 3 4"))
(verifica-igual "mult 0 5 = 0" 0 (numero-da-expressao "mult 0 5"))
(verifica-igual "mult 2 2 = 4" 4 (numero-da-expressao "mult 2 2"))
(verifica-igual "pred 3 = 2" 2 (numero-da-expressao "pred 3"))
(verifica-igual "pred 0 = 0" 0 (numero-da-expressao "pred 0"))
(verifica-igual "iszero 0 escolhe o primeiro ramo"
                1 (numero-da-expressao "iszero 0 1 2"))
(verifica-igual "iszero 3 escolhe o segundo ramo"
                2 (numero-da-expressao "iszero 3 1 2"))
(verifica-igual "fatorial 0 = 1 (via Y)" 1 (numero-da-expressao "fatorial 0"))
(verifica-igual "fatorial 1 = 1 (via Y)" 1 (numero-da-expressao "fatorial 1"))
(verifica-igual "fatorial 3 = 6 (via Y)" 6 (numero-da-expressao "fatorial 3"))
(verifica-igual "fatorial 4 = 24 (via Y)"
                24 (numero-da-expressao "fatorial 4"))
(verifica "Ω não tem forma normal: bate no limite"
          (not (nth-value 2 (normalizar
                             (lambda-analisar "(\\x. x x) (\\x. x x)")
                             :limite 100))))
(verifica "Y expande para um termo, não fica como variável"
          (consp (expandir-ambiente (lambda-analisar "Y"))))
(verifica-erro "expressão \"(\\x. x\" é inválida"
               (lambda-analisar "(\\x. x"))
(verifica-erro "expressão \"\\. x\" é inválida"
               (lambda-analisar "\\. x"))

;;; ------------------------------------------------------------------
;;; Hierarquia, JSON, SVG e utilidades da web
;;; ------------------------------------------------------------------

(verifica-igual "hierarquia: termina-em-ab é regular"
                :regular (classifica-exemplo "palavras terminadas em ab"))
(verifica-igual "hierarquia: a^n b^n é livre de contexto"
                :livre-de-contexto
                (classifica-exemplo "a^n b^n (mesmo número de a's e b's)"))
(verifica-igual "hierarquia: incremento é decidível"
                :decidivel
                (classifica-exemplo "incremento binário (sempre para)"))
(verifica-igual "hierarquia: parada é indecidível"
                :indecidivel (classifica-exemplo "o problema da parada"))
(verifica "hierarquia: exemplo desconhecido devolve NIL"
          (null (classifica-exemplo "xadrez")))
(verifica-igual "JSON escapa aspas"
                "\"a\\\"b\"" (json-texto "a\"b"))
(verifica-igual "JSON objeto"
                "{\"aceita\": true}"
                (json-objeto (list (cons "aceita" (json-booleano t)))))
(verifica-igual "JSON lista de textos"
                "[\"q0\", \"q1\"]" (json-lista-textos '("q0" "q1")))
(verifica-igual "JSON número" "42" (json-numero 42))
(verifica "grafico.svg começa com <svg"
          (eql 0 (search "<svg" (gerar-grafico-svg))))
(verifica "grafico.svg termina com quebra de linha"
          (eql #\Newline
               (char (gerar-grafico-svg)
                     (1- (length (gerar-grafico-svg))))))
(verifica "grafico.svg mostra o estado final q2"
          (search "q2" (gerar-grafico-svg)))
(verifica-igual "assets/grafico.svg é byte a byte o gerador"
                (gerar-grafico-svg)
                (uiop:read-file-string
                 (merge-pathnames "assets/grafico.svg"
                                  cl-user::*raiz-do-projeto*)
                 :external-format :utf-8))
(verifica-igual "decodificar-url: %20 vira espaço"
                "soma 2 3" (decodificar-url "soma%202%203"))
(verifica-igual "decodificar-url: + vira espaço"
                "a b" (decodificar-url "a+b"))
(verifica-igual "decodificar-url: UTF-8 percent-encoded"
                "λx" (decodificar-url "%CE%BBx"))
(verifica "demo menciona o ARA 341" (search "ARA 341" (demo-texto)))
(verifica "demo calcula fatorial 4 = 24"
          (search "fatorial 4 = 24" (demo-texto)))
(verifica "demo é determinístico" (string= (demo-texto) (demo-texto)))

;;; ------------------------------------------------------------------
;;; Resumo
;;; ------------------------------------------------------------------

(format t "~%~d/~d testes passaram~%"
        (- *total* *falhas*) *total*)
(when (plusp *falhas*)
  (format t "~d falha(s)!~%" *falhas*))
(uiop:quit (if (zerop *falhas*) 0 1))
