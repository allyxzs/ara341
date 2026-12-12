;;;; regex.lisp — expressões regulares e a construção de Thompson.
;;;;
;;;; Sintaxe suportada (parser próprio, descida recursiva):
;;;;
;;;;   alternância := concatenação ("|" concatenação)*
;;;;   concatenação := repetição*
;;;;   repetição    := átomo ("*" | "+" | "?")*
;;;;   átomo        := "(" alternância ")" | "\" caractere | literal
;;;;
;;;; Ou seja: concatenação implícita, alternância com |, estrela de Kleene
;;;; *, uma-ou-mais +, opcional ?, parênteses e literais. A barra invertida
;;;; escapa o caractere seguinte (para casar um "*" literal, escreva \*).
;;;;
;;;; A construção de Thompson transforma a árvore sintática num NFA com um
;;;; único estado final, ligando fragmentos com transições-ε. Depois, a
;;;; construção de subconjuntos (automatos.lisp) e a minimização de Moore
;;;; produzem o DFA mínimo da mesma linguagem — é assim que motores de
;;;; regex sérios compilam um padrão.

(in-package #:ara341)

;;; ------------------------------------------------------------------
;;; Parser: texto -> árvore sintática
;;; Nós da árvore: (:vazio) (:literal c) (:concat a b) (:alt a b)
;;;                (:estrela a) (:mais a) (:opcional a)
;;; ------------------------------------------------------------------

(defstruct analisador-regex
  texto (posicao 0))

(defun regex-espiar (analisador)
  "Caractere atual do padrão, ou NIL no fim."
  (let ((texto (analisador-regex-texto analisador))
        (posicao (analisador-regex-posicao analisador)))
    (when (< posicao (length texto))
      (char texto posicao))))

(defun regex-consumir (analisador)
  "Consome e devolve o caractere atual."
  (prog1 (regex-espiar analisador)
    (incf (analisador-regex-posicao analisador))))

(defun regex-analisar-alternancia (analisador)
  (let ((esquerda (regex-analisar-concatenacao analisador)))
    (loop while (eql (regex-espiar analisador) #\|)
          do (regex-consumir analisador)
             (setf esquerda
                   (list :alt esquerda
                         (regex-analisar-concatenacao analisador))))
    esquerda))

(defun regex-analisar-concatenacao (analisador)
  (let ((nos '()))
    (loop for caractere = (regex-espiar analisador)
          while (and caractere (not (member caractere '(#\| #\)))))
          do (push (regex-analisar-repeticao analisador) nos))
    (cond ((null nos) (list :vazio))
          ((null (rest nos)) (first nos))
          (t (reduce (lambda (a b) (list :concat a b))
                     (nreverse nos))))))

(defun regex-analisar-repeticao (analisador)
  (let ((no (regex-analisar-atomo analisador)))
    (loop for caractere = (regex-espiar analisador)
          while (member caractere '(#\* #\+ #\?))
          do (regex-consumir analisador)
             (setf no (list (case caractere
                              (#\* :estrela)
                              (#\+ :mais)
                              (#\? :opcional))
                            no)))
    no))

(defun regex-analisar-atomo (analisador)
  (let ((caractere (regex-espiar analisador)))
    (cond
      ((null caractere)
       (error "Expressão regular incompleta: fim inesperado do padrão."))
      ((eql caractere #\()
       (regex-consumir analisador)
       (let ((no (regex-analisar-alternancia analisador)))
         (unless (eql (regex-espiar analisador) #\))
           (error "Expressão regular inválida: falta fechar o parêntese."))
         (regex-consumir analisador)
         no))
      ((member caractere '(#\* #\+ #\?))
       (error "Expressão regular inválida: '~c' sem nada antes para repetir."
              caractere))
      ((eql caractere #\\)
       (regex-consumir analisador)
       (let ((escapado (regex-consumir analisador)))
         (unless escapado
           (error "Expressão regular inválida: barra invertida no fim."))
         (list :literal escapado)))
      (t
       (regex-consumir analisador)
       (list :literal caractere)))))

(defun regex-analisar (padrao)
  "Analisa o padrão textual e devolve a árvore sintática.
Sinaliza um erro em pt-BR se o padrão for inválido."
  (let ((analisador (make-analisador-regex :texto padrao)))
    (let ((arvore (regex-analisar-alternancia analisador)))
      (when (regex-espiar analisador)
        (error "Expressão regular inválida: '~c' inesperado na posição ~d."
               (regex-espiar analisador)
               (analisador-regex-posicao analisador)))
      arvore)))

;;; ------------------------------------------------------------------
;;; Construção de Thompson: árvore -> NFA
;;; Cada fragmento tem um estado inicial e um final; ligamos fragmentos
;;; com transições-ε. Os estados são inteiros 0, 1, 2, ...
;;; ------------------------------------------------------------------

(defvar *contador-estados-regex* 0
  "Próximo número de estado livre durante a construção de Thompson.")

(defun novo-estado-regex ()
  (prog1 *contador-estados-regex*
    (incf *contador-estados-regex*)))

(defun thompson (no transicoes)
  "Constrói o fragmento de NO, acumulando transições em TRANSICOES (uma
lista passada por referência via caixa cons). Devolve (inicial . final)."
  (case (first no)
    (:vazio
     (let ((inicio (novo-estado-regex))
           (fim (novo-estado-regex)))
       (push (list inicio nil fim) (car transicoes))
       (cons inicio fim)))
    (:literal
     (let ((inicio (novo-estado-regex))
           (fim (novo-estado-regex)))
       (push (list inicio (second no) fim) (car transicoes))
       (cons inicio fim)))
    (:concat
     (let ((a (thompson (second no) transicoes))
           (b (thompson (third no) transicoes)))
       (push (list (cdr a) nil (car b)) (car transicoes))
       (cons (car a) (cdr b))))
    (:alt
     (let ((inicio (novo-estado-regex))
           (fim (novo-estado-regex))
           (a (thompson (second no) transicoes))
           (b (thompson (third no) transicoes)))
       (push (list inicio nil (car a)) (car transicoes))
       (push (list inicio nil (car b)) (car transicoes))
       (push (list (cdr a) nil fim) (car transicoes))
       (push (list (cdr b) nil fim) (car transicoes))
       (cons inicio fim)))
    (:estrela
     (let ((inicio (novo-estado-regex))
           (fim (novo-estado-regex))
           (a (thompson (second no) transicoes)))
       (push (list inicio nil (car a)) (car transicoes))
       (push (list inicio nil fim) (car transicoes))
       (push (list (cdr a) nil (car a)) (car transicoes))
       (push (list (cdr a) nil fim) (car transicoes))
       (cons inicio fim)))
    (:mais
     ;; a+ é a seguido de a*: reaproveitamos os nós da árvore.
     (thompson (list :concat (second no) (list :estrela (second no)))
               transicoes))
    (:opcional
     ;; a? é a|ε.
     (thompson (list :alt (second no) (list :vazio)) transicoes))
    (otherwise
     (error "Nó de expressão regular desconhecido: ~s" no))))

(defun regex-alfabeto (no)
  "Conjunto ordenado de literais que aparecem na árvore."
  (let ((literais '()))
    (labels ((visitar (no)
               (case (first no)
                 (:literal (pushnew (second no) literais))
                 ((:concat :alt)
                  (visitar (second no))
                  (visitar (third no)))
                 ((:estrela :mais :opcional)
                  (visitar (second no))))))
      (visitar no))
    (sort literais #'char<)))

(defun regex-compilar (padrao)
  "Compila o padrão num NFA pela construção de Thompson."
  (let* ((arvore (regex-analisar padrao))
         (*contador-estados-regex* 0)
         (transicoes (cons '() nil))
         (fragmento (thompson arvore transicoes)))
    (criar-nfa (loop for i below *contador-estados-regex* collect i)
               (regex-alfabeto arvore)
               (car transicoes)
               (car fragmento)
               (list (cdr fragmento)))))

(defun regex-aceita-p (padrao palavra)
  "Verdadeiro se PALAVRA casa INTEIRAMENTE com o padrão (como num autômato:
a palavra toda precisa ser consumida)."
  (nfa-aceita-p (regex-compilar padrao) palavra))

(defun regex->dfa-minimo (padrao)
  "O caminho completo de um motor de regex: padrão -> NFA de Thompson ->
DFA por subconjuntos -> DFA mínimo de Moore."
  (minimizar-dfa (nfa->dfa (regex-compilar padrao))))
