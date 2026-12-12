;;;; lambda.lisp — cálculo lambda sem tipos.
;;;;
;;;; O cálculo lambda de Church (1936) é uma das definições formais de
;;;; "computável": só há variáveis, abstração (λx. corpo, uma função) e
;;;; aplicação (f a). Mesmo assim ele computa tudo que uma máquina de
;;;; Turing computa — inclusive o fatorial, via combinador de ponto fixo Y.
;;;;
;;;; Representação dos termos:
;;;;   variável  -> um símbolo Lisp (X, Y, SOMA, ...)
;;;;   abstração -> (:abs variável corpo)
;;;;   aplicação -> (:app função argumento)
;;;;
;;;; A redução é a beta em ORDEM NORMAL (o redex mais à esquerda e mais
;;;; externo primeiro), que é a estratégia que encontra a forma normal
;;;; sempre que ela existe — é ela que faz o combinador Y funcionar.
;;;; A substituição evita captura de variáveis com alfa-conversão:
;;;; (λx. λy. x) y reduz para λy1. y, e não para λy. y.

(in-package #:ara341)

;;; ------------------------------------------------------------------
;;; Parser: texto -> termo
;;;   termo     := abstração | aplicação
;;;   abstração := ("λ" | "\") variável+ "." termo
;;;   aplicação := átomo+            (associativa à esquerda)
;;;   átomo     := variável | número | "(" termo ")"
;;; Um número vira o numeral de Church correspondente.
;;; ------------------------------------------------------------------

(defstruct analisador-lambda
  texto (posicao 0))

(defun lambda-espiar (analisador)
  (let ((texto (analisador-lambda-texto analisador))
        (posicao (analisador-lambda-posicao analisador)))
    (when (< posicao (length texto))
      (char texto posicao))))

(defun lambda-pular-espacos (analisador)
  (loop while (let ((caractere (lambda-espiar analisador)))
                (and caractere (member caractere '(#\Space #\Tab #\Newline))))
        do (incf (analisador-lambda-posicao analisador))))

(defun caractere-de-nome-p (caractere)
  (and caractere
       (or (alpha-char-p caractere)
           (digit-char-p caractere)
           (member caractere '(#\_ #\- #\')))))

(defun lambda-ler-nome (analisador)
  "Lê um identificador e devolve o símbolo correspondente. Os nomes são
sensíveis a maiúsculas: a variável y é diferente do combinador Y."
  (let ((inicio (analisador-lambda-posicao analisador)))
    (loop while (caractere-de-nome-p (lambda-espiar analisador))
          do (incf (analisador-lambda-posicao analisador)))
    (when (= inicio (analisador-lambda-posicao analisador))
      (error "Expressão lambda inválida: esperado um nome na posição ~d."
             inicio))
    (intern (subseq (analisador-lambda-texto analisador)
                    inicio (analisador-lambda-posicao analisador))
            :ara341)))

(defun lambda-analisar-termo (analisador)
  (lambda-pular-espacos analisador)
  (let ((caractere (lambda-espiar analisador)))
    (if (and caractere (member caractere '(#\λ #\\)))
        (progn
          (incf (analisador-lambda-posicao analisador))
          (let ((variaveis '()))
            (loop do (lambda-pular-espacos analisador)
                  while (let ((c (lambda-espiar analisador)))
                          (and c (alpha-char-p c)))
                  do (push (lambda-ler-nome analisador) variaveis))
            (when (null variaveis)
              (error "Expressão lambda inválida: λ sem variável."))
            (lambda-pular-espacos analisador)
            (unless (eql (lambda-espiar analisador) #\.)
              (error "Expressão lambda inválida: esperado '.' depois da variável."))
            (incf (analisador-lambda-posicao analisador))
            (let ((corpo (lambda-analisar-termo analisador)))
              ;; λx y. corpo é açúcar para λx. λy. corpo.
              (reduce (lambda (variavel termo) (list :abs variavel termo))
                      (nreverse variaveis)
                      :initial-value corpo
                      :from-end t))))
        (lambda-analisar-aplicacao analisador))))

(defun lambda-analisar-aplicacao (analisador)
  (let ((termo (lambda-analisar-atomo analisador)))
    (loop do (lambda-pular-espacos analisador)
          while (let ((caractere (lambda-espiar analisador)))
                  (and caractere
                       (or (alpha-char-p caractere)
                           (digit-char-p caractere)
                           (eql caractere #\())))
          do (setf termo (list :app termo
                               (lambda-analisar-atomo analisador))))
    termo))

(defun lambda-analisar-atomo (analisador)
  (lambda-pular-espacos analisador)
  (let ((caractere (lambda-espiar analisador)))
    (cond
      ((null caractere)
       (error "Expressão lambda incompleta: fim inesperado."))
      ((eql caractere #\()
       (incf (analisador-lambda-posicao analisador))
       (let ((termo (lambda-analisar-termo analisador)))
         (lambda-pular-espacos analisador)
         (unless (eql (lambda-espiar analisador) #\))
           (error "Expressão lambda inválida: falta fechar o parêntese."))
         (incf (analisador-lambda-posicao analisador))
         termo))
      ((digit-char-p caractere)
       (let ((inicio (analisador-lambda-posicao analisador)))
         (loop while (let ((c (lambda-espiar analisador)))
                       (and c (digit-char-p c)))
               do (incf (analisador-lambda-posicao analisador)))
         (church (parse-integer (analisador-lambda-texto analisador)
                                :start inicio
                                :end (analisador-lambda-posicao analisador)))))
      ((alpha-char-p caractere)
       (lambda-ler-nome analisador))
      (t
       (error "Expressão lambda inválida: '~c' inesperado na posição ~d."
              caractere (analisador-lambda-posicao analisador))))))

(defun lambda-analisar (texto)
  "Analisa TEXTO como um termo lambda. Aceita λ ou \\ para abstração e
números como numerais de Church. Erros são sinalizados em pt-BR."
  (let ((analisador (make-analisador-lambda :texto texto)))
    (let ((termo (lambda-analisar-termo analisador)))
      (lambda-pular-espacos analisador)
      (when (lambda-espiar analisador)
        (error "Expressão lambda inválida: '~c' inesperado na posição ~d."
               (lambda-espiar analisador)
               (analisador-lambda-posicao analisador)))
      termo)))

;;; ------------------------------------------------------------------
;;; Impressão: termo -> texto
;;; ------------------------------------------------------------------

(defun nome-impresso (variavel)
  (symbol-name variavel))

(defun lambda-imprimir (termo)
  "Representação textual do termo, com parênteses só onde são necessários."
  (cond
    ((symbolp termo) (nome-impresso termo))
    ((eq (first termo) :abs)
     (format nil "λ~a. ~a" (nome-impresso (second termo))
             (lambda-imprimir (third termo))))
    ((eq (first termo) :app)
     (let ((funcao (second termo))
           (argumento (third termo)))
       (format nil "~a ~a"
               (if (and (consp funcao) (eq (first funcao) :abs))
                   (format nil "(~a)" (lambda-imprimir funcao))
                   (lambda-imprimir funcao))
               (if (symbolp argumento)
                   (lambda-imprimir argumento)
                   (format nil "(~a)" (lambda-imprimir argumento))))))
    (t (error "Termo lambda desconhecido: ~s" termo))))

;;; ------------------------------------------------------------------
;;; Variáveis livres, alfa-conversão e substituição sem captura
;;; ------------------------------------------------------------------

(defun variaveis-livres (termo)
  "Lista das variáveis que ocorrem livres (não ligadas por um λ) no termo."
  (cond
    ((symbolp termo) (list termo))
    ((eq (first termo) :abs)
     (remove (second termo) (variaveis-livres (third termo))))
    ((eq (first termo) :app)
     (union (variaveis-livres (second termo))
            (variaveis-livres (third termo))))))

(defun todas-variaveis (termo)
  "Todas as variáveis do termo, livres ou ligadas."
  (cond
    ((symbolp termo) (list termo))
    ((eq (first termo) :abs)
     (adjoin (second termo) (todas-variaveis (third termo))))
    ((eq (first termo) :app)
     (union (todas-variaveis (second termo))
            (todas-variaveis (third termo))))))

(defun variavel-fresca (base evitar)
  "Um nome novo derivado de BASE (y, y1, y2, ...) que não está em EVITAR.
Determinístico: sempre o menor sufixo livre."
  (let ((nome-base (string-right-trim "0123456789" (symbol-name base))))
    (loop for sufixo from 1
          for candidato = (intern (format nil "~a~d" nome-base sufixo)
                                  :ara341)
          unless (member candidato evitar)
            do (return candidato))))

(defun renomear (termo antiga nova)
  "Renomeia as ocorrências LIVRES de ANTIGA para NOVA no termo."
  (cond
    ((symbolp termo) (if (eq termo antiga) nova termo))
    ((eq (first termo) :abs)
     (if (eq (second termo) antiga)
         termo ; um λ interno religa o nome: parar aqui
         (list :abs (second termo)
               (renomear (third termo) antiga nova))))
    ((eq (first termo) :app)
     (list :app (renomear (second termo) antiga nova)
           (renomear (third termo) antiga nova)))))

(defun alfa-converter (termo novo-nome)
  "Alfa-conversão: renomeia a variável ligada pelo λ mais externo de TERMO
para NOVO-NOME, sem mudar o significado. Ex.: λx. x vira λy. y."
  (unless (and (consp termo) (eq (first termo) :abs))
    (error "Alfa-conversão só se aplica a uma abstração (λx. corpo)."))
  (list :abs novo-nome
        (renomear (third termo) (second termo) novo-nome)))

(defun substituir (termo variavel substituicao)
  "Substitui as ocorrências livres de VARIÁVEL por SUBSTITUIÇÃO em TERMO,
renomeando variáveis ligadas quando necessário para não capturar nenhuma
variável livre da substituição."
  (cond
    ((symbolp termo)
     (if (eq termo variavel) substituicao termo))
    ((eq (first termo) :app)
     (list :app (substituir (second termo) variavel substituicao)
           (substituir (third termo) variavel substituicao)))
    ((eq (first termo) :abs)
     (let ((ligada (second termo))
           (corpo (third termo)))
       (cond
         ;; O λ religa a variável: nada a substituir aqui dentro.
         ((eq ligada variavel) termo)
         ;; A variável nem aparece livre no corpo: nada a fazer.
         ((not (member variavel (variaveis-livres corpo))) termo)
         ;; Perigo de captura: a ligada aparece livre na substituição.
         ;; Alfa-convertemos o λ para um nome fresco antes de substituir.
         ((member ligada (variaveis-livres substituicao))
          (let ((fresca (variavel-fresca
                         ligada
                         (union (todas-variaveis corpo)
                                (todas-variaveis substituicao)))))
            (list :abs fresca
                  (substituir (renomear corpo ligada fresca)
                              variavel substituicao))))
         (t
          (list :abs ligada
                (substituir corpo variavel substituicao))))))))

;;; ------------------------------------------------------------------
;;; Redução beta em ordem normal
;;; ------------------------------------------------------------------

(defun passo-beta (termo)
  "Um passo de redução beta em ordem normal (redex mais à esquerda e mais
externo). Devolve dois valores: o novo termo e se houve redução."
  (cond
    ((symbolp termo) (values termo nil))
    ((eq (first termo) :abs)
     (multiple-value-bind (corpo reduziu) (passo-beta (third termo))
       (values (list :abs (second termo) corpo) reduziu)))
    ((eq (first termo) :app)
     (let ((funcao (second termo))
           (argumento (third termo)))
       (if (and (consp funcao) (eq (first funcao) :abs))
           ;; O redex mais externo: (λx. corpo) argumento.
           (values (substituir (third funcao) (second funcao) argumento) t)
           (multiple-value-bind (nova-funcao reduziu) (passo-beta funcao)
             (if reduziu
                 (values (list :app nova-funcao argumento) t)
                 (multiple-value-bind (novo-argumento reduziu-argumento)
                     (passo-beta argumento)
                   (values (list :app funcao novo-argumento)
                           reduziu-argumento)))))))))

(defun normalizar (termo &key (limite 10000))
  "Reduz o termo até a forma normal, no máximo LIMITE passos beta.
Devolve três valores: o termo final, o número de passos e se a forma
normal foi alcançada (NIL se o limite estourou — termo sem forma normal,
como o combinador Ω = (λx. x x) (λx. x x))."
  (let ((atual termo)
        (passos 0))
    (loop
      (multiple-value-bind (proximo reduziu) (passo-beta atual)
        (cond ((not reduziu)
               (return (values atual passos t)))
              ((>= passos limite)
               (return (values atual passos nil)))
              (t
               (setf atual proximo)
               (incf passos)))))))

;;; ------------------------------------------------------------------
;;; Numerais de Church e ambiente com definições úteis
;;; ------------------------------------------------------------------

(defun church (n)
  "O numeral de Church de N: λf. λx. f aplicado N vezes a x."
  (let ((f (intern "f" :ara341))
        (x (intern "x" :ara341)))
    (labels ((aplicar (k)
               (if (zerop k)
                   x
                   (list :app f (aplicar (1- k))))))
      (list :abs f (list :abs x (aplicar n))))))

(defun church-numero (termo)
  "Se TERMO é um numeral de Church (λf. λx. f^k x), devolve k; senão NIL."
  (when (and (consp termo) (eq (first termo) :abs)
             (consp (third termo)) (eq (first (third termo)) :abs))
    (let ((f (second termo))
          (x (second (third termo)))
          (corpo (third (third termo)))
          (contagem 0))
      (when (eq f x)
        (return-from church-numero nil))
      (loop while (and (consp corpo) (eq (first corpo) :app)
                       (eq (second corpo) f))
            do (incf contagem)
               (setf corpo (third corpo)))
      (when (eq corpo x)
        contagem))))

(defparameter *ambiente-lambda*
  (mapcar (lambda (definicao)
            (cons (intern (first definicao) :ara341)
                  (lambda-analisar (second definicao))))
          '(("verdadeiro" "\\a. \\b. a")
            ("falso" "\\a. \\b. b")
            ("soma" "\\m. \\n. \\f. \\x. m f (n f x)")
            ("mult" "\\m. \\n. \\f. m (n f)")
            ("pred" "\\n. \\f. \\x. n (\\g. \\h. h (g f)) (\\u. x) (\\u. u)")
            ("iszero" "\\n. n (\\x. falso) verdadeiro")
            ("Y" "\\f. (\\x. f (x x)) (\\x. f (x x))")
            ("fatorial"
             "Y (\\f. \\n. iszero n 1 (mult n (f (pred n))))")))
  "Definições nomeadas disponíveis na CLI e na API: booleanos de Church,
soma, multiplicação, predecessor, teste de zero, o combinador Y e o
fatorial recursivo via Y.")

(defun expandir-ambiente (termo &optional (ambiente *ambiente-lambda*))
  "Substitui as variáveis livres que têm definição no ambiente pelo termo
correspondente (recursivamente), respeitando variáveis ligadas por λ."
  (cond
    ((symbolp termo)
     (let ((definicao (assoc termo ambiente)))
       (if definicao
           (expandir-ambiente (cdr definicao) ambiente)
           termo)))
    ((eq (first termo) :abs)
     (list :abs (second termo)
           (expandir-ambiente (third termo)
                              (remove (second termo) ambiente
                                      :key #'car))))
    ((eq (first termo) :app)
     (list :app (expandir-ambiente (second termo) ambiente)
           (expandir-ambiente (third termo) ambiente)))))
