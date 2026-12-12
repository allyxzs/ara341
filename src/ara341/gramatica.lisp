;;;; gramatica.lisp — gramáticas livres de contexto e o algoritmo CYK.
;;;;
;;;; Uma gramática livre de contexto gera linguagens que nenhum autômato
;;;; finito reconhece — por exemplo { a^n b^n : n >= 1 }, que exige
;;;; "contar" os a's para conferir com os b's.
;;;;
;;;; Trabalhamos com gramáticas na forma normal de Chomsky (FNC): toda
;;;; produção é A -> B C (dois não terminais) ou A -> a (um terminal).
;;;; Nessa forma, o algoritmo CYK decide se uma palavra pertence à
;;;; linguagem em tempo cúbico: ele preenche uma tabela em que a célula
;;;; (i, j) guarda os não terminais que derivam o trecho palavra[i..j],
;;;; combinando trechos menores já resolvidos (programação dinâmica).

(in-package #:ara341)

(defstruct (gramatica (:constructor %criar-gramatica))
  "Gramática na forma normal de Chomsky. PRODUCOES é uma lista de
(lhs . rhs): rhs com um caractere é produção terminal; rhs com dois
símbolos é produção binária."
  nome producoes inicial)

(defun criar-gramatica (nome producoes inicial)
  "Cria uma gramática. PRODUCOES usa a notação (A B C) para A -> B C e
(A #\\a) para A -> a. Não terminais são símbolos (S, A, B, ...)."
  (%criar-gramatica :nome nome
                    :producoes (mapcar (lambda (producao)
                                         (cons (first producao)
                                               (rest producao)))
                                       producoes)
                    :inicial inicial))

(defun cyk-aceita-p (gramatica palavra)
  "Algoritmo CYK: verdadeiro se PALAVRA é gerada pela GRAMATICA.
A palavra vazia nunca é aceita (a FNC sem produção S -> ε não a gera).
Símbolos fora dos terminais da gramática também são rejeitados."
  (let ((n (length palavra)))
    (when (zerop n)
      (return-from cyk-aceita-p nil))
    ;; tabela[i][j] = não terminais que derivam palavra[i..j] (inclusive).
    (let ((tabela (make-array (list n n) :initial-element nil)))
      ;; Trechos de tamanho 1: produções terminais.
      (loop for i below n
            do (dolist (producao (gramatica-producoes gramatica))
                 (when (and (= (length (cdr producao)) 1)
                            (eql (second producao) (char palavra i)))
                   (pushnew (car producao) (aref tabela i i)))))
      ;; Trechos maiores: A -> B C com corte k entre i e j.
      (loop for tamanho from 2 to n
            do (loop for i from 0 to (- n tamanho)
                     for j = (+ i tamanho -1)
                     do (loop for k from i below j
                              do (dolist (producao
                                          (gramatica-producoes gramatica))
                                   (when (and (= (length (cdr producao)) 2)
                                              (member (second producao)
                                                      (aref tabela i k))
                                              (member (third producao)
                                                      (aref tabela (1+ k) j)))
                                     (pushnew (car producao)
                                              (aref tabela i j)))))))
      (and (member (gramatica-inicial gramatica) (aref tabela 0 (1- n)))
           t))))

;;; ------------------------------------------------------------------
;;; Gramáticas embutidas
;;; ------------------------------------------------------------------

(defparameter *gramatica-anbn*
  (criar-gramatica
   "a^n b^n"
   '((s a c) (s a b)      ; S -> A C | A B
     (c s b)              ; C -> S B
     (a #\a)              ; A -> a
     (b #\b))             ; B -> b
   's)
  "Gera { a^n b^n : n >= 1 }: o mesmo número de a's e de b's, nessa ordem.
Na forma clássica seria S -> a S b | a b; aqui está na FNC.")

(defparameter *gramatica-palindromos-pares*
  (criar-gramatica
   "palíndromos pares"
   '((s a x) (x s a)      ; S -> A X, X -> S A   (a ... a)
     (s b y) (y s b)      ; S -> B Y, Y -> S B   (b ... b)
     (s a a)              ; S -> A A             (aa)
     (s b b)              ; S -> B B             (bb)
     (a #\a)
     (b #\b))
   's)
  "Gera os palíndromos de comprimento par e não vazio sobre {a, b}:
aa, bb, abba, baab, aaaa, ... Na forma clássica seria
S -> a S a | b S b | a a | b b; aqui está na FNC.")
