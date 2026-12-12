;;;; turing.lisp — máquina de Turing, busy beavers e o problema da parada.
;;;;
;;;; Uma máquina de Turing tem uma fita infinita nos dois sentidos, uma
;;;; cabeça de leitura/escrita e um conjunto finito de estados. A cada
;;;; passo, olhando o estado atual e o símbolo sob a cabeça, a máquina
;;;; escreve um símbolo, move a cabeça uma casa (esquerda ou direita) e
;;;; troca de estado. Ela para ao entrar num estado de aceitação ou de
;;;; rejeição — ou nunca para, e é aí que mora o problema da parada.
;;;;
;;;; Convenções deste módulo (documentadas para os números baterem):
;;;;   - a fita é infinita nos dois sentidos; casas nunca visitadas têm o
;;;;     símbolo branco #\_ (nas máquinas busy beaver, branco vale 0);
;;;;   - um PASSO é uma transição executada, incluindo a que entra no
;;;;     estado de parada;
;;;;   - a fita devolvida é o trecho entre a primeira e a última casa não
;;;;     branca.

(in-package #:ara341)

(defstruct (maquina-turing (:constructor %criar-maquina-turing))
  "Máquina de Turing. TRANSICOES é uma tabela hash cuja chave é
(estado . símbolo) e cujo valor é (novo-estado novo-símbolo direção),
com direção :esquerda ou :direita."
  nome descricao transicoes inicial aceita rejeita branco)

(defun criar-maquina-turing (nome descricao transicoes inicial aceita rejeita
                             &key (branco #\_))
  "Cria uma máquina de Turing. TRANSICOES é uma lista de quintuplas
(estado símbolo novo-estado novo-símbolo direção)."
  (let ((tabela (make-hash-table :test #'equal)))
    (dolist (quintupla transicoes)
      (destructuring-bind (estado simbolo novo-estado novo-simbolo direcao)
          quintupla
        (setf (gethash (cons estado simbolo) tabela)
              (list novo-estado novo-simbolo direcao))))
    (%criar-maquina-turing :nome nome :descricao descricao
                           :transicoes tabela :inicial inicial
                           :aceita aceita :rejeita rejeita
                           :branco branco)))

(defun executar-turing (maquina entrada &key (max-passos 10000))
  "Executa a MÁQUINA sobre a ENTRADA (escrita na fita a partir da casa 0,
cabeça na casa 0), parando após MAX-PASSOS passos se ela não parar antes.
Devolve uma lista de propriedades:
  :status  :aceita, :rejeita, :sem-transicao ou :limite
  :passos  número de transições executadas
  :fita    trecho não branco da fita ao parar
  :uns     quantidade de símbolos #\\1 na fita"
  (let ((fita (make-hash-table :test #'eql))
        (cabeca 0)
        (estado (maquina-turing-inicial maquina))
        (passos 0)
        (branco (maquina-turing-branco maquina)))
    (loop for simbolo across entrada
          for posicao from 0
          do (setf (gethash posicao fita) simbolo))
    (labels ((simbolo-atual ()
               (gethash cabeca fita branco))
             (resultado (status)
               (let ((posicoes (loop for posicao being the hash-keys of fita
                                     when (not (eql (gethash posicao fita)
                                                    branco))
                                       collect posicao)))
                 (list :status status
                       :passos passos
                       :fita (if (null posicoes)
                                 ""
                                 (let ((inicio (reduce #'min posicoes))
                                       (fim (reduce #'max posicoes)))
                                   (coerce (loop for posicao
                                                   from inicio to fim
                                                 collect (gethash posicao
                                                                  fita branco))
                                           'string)))
                       :uns (loop for simbolo being the hash-values of fita
                                  count (eql simbolo #\1))))))
      (loop
        (cond
          ((member estado (maquina-turing-aceita maquina) :test #'equal)
           (return (resultado :aceita)))
          ((member estado (maquina-turing-rejeita maquina) :test #'equal)
           (return (resultado :rejeita)))
          ((>= passos max-passos)
           (return (resultado :limite)))
          (t
           (let ((transicao (gethash (cons estado (simbolo-atual))
                                     (maquina-turing-transicoes maquina))))
             (unless transicao
               (return (resultado :sem-transicao)))
             (destructuring-bind (novo-estado novo-simbolo direcao) transicao
               (setf (gethash cabeca fita) novo-simbolo)
               (incf cabeca (if (eq direcao :direita) 1 -1))
               (setf estado novo-estado)
               (incf passos)))))))))

;;; ------------------------------------------------------------------
;;; Máquinas embutidas
;;; ------------------------------------------------------------------

(defun maquina-incremento-binario ()
  "Soma 1 a um número binário: vai até o fim, depois propaga o vai-um."
  (criar-maquina-turing
   "incremento"
   "soma 1 a um número binário (ex.: 1011 vira 1100)"
   '(("q0" #\0 "q0" #\0 :direita)
     ("q0" #\1 "q0" #\1 :direita)
     ("q0" #\_ "q1" #\_ :esquerda)
     ("q1" #\1 "q1" #\0 :esquerda)
     ("q1" #\0 "fim" #\1 :direita)
     ("q1" #\_ "fim" #\1 :direita))
   "q0" '("fim") '()))

(defun maquina-palindromo ()
  "Reconhece palíndromos sobre {a, b} marcando as pontas com X, uma de
cada vez, até sobrar no máximo um símbolo no meio."
  (criar-maquina-turing
   "palindromo"
   "aceita palíndromos sobre {a, b} (ex.: abba, aba)"
   '(;; q0: procura a ponta esquerda ainda não marcada.
     ("q0" #\X "q0" #\X :direita)
     ("q0" #\a "qa" #\X :direita)
     ("q0" #\b "qb" #\X :direita)
     ("q0" #\_ "aceita" #\_ :direita)
     ;; qa: a ponta esquerda era 'a'; corre até a ponta direita.
     ("qa" #\a "qa" #\a :direita)
     ("qa" #\b "qa" #\b :direita)
     ("qa" #\X "qa2" #\X :esquerda)
     ("qa" #\_ "qa2" #\_ :esquerda)
     ;; qa2: a ponta direita precisa ser 'a' (ou já estar marcada: meio).
     ("qa2" #\a "volta" #\X :esquerda)
     ("qa2" #\b "rejeita" #\b :direita)
     ("qa2" #\X "aceita" #\X :direita)
     ;; qb/qb2: o mesmo, esperando 'b' na ponta direita.
     ("qb" #\a "qb" #\a :direita)
     ("qb" #\b "qb" #\b :direita)
     ("qb" #\X "qb2" #\X :esquerda)
     ("qb" #\_ "qb2" #\_ :esquerda)
     ("qb2" #\b "volta" #\X :esquerda)
     ("qb2" #\a "rejeita" #\a :direita)
     ("qb2" #\X "aceita" #\X :direita)
     ;; volta: retorna à ponta esquerda e recomeça.
     ("volta" #\a "volta" #\a :esquerda)
     ("volta" #\b "volta" #\b :esquerda)
     ("volta" #\X "volta" #\X :esquerda)
     ("volta" #\_ "q0" #\_ :direita))
   "q0" '("aceita") '("rejeita")))

(defun transicoes-busy-beaver (tabela)
  "Converte uma tabela busy beaver compacta em transições. TABELA é uma
lista por estado (A, B, C, ...) com duas entradas (lendo 0, lendo 1), cada
uma (escreve direção próximo), direção :esquerda/:direita e próximo um
estado ou \"para\". O branco #\\_ é tratado como 0."
  (let ((transicoes '()))
    (loop for entradas in tabela
          for estado in '("A" "B" "C" "D" "E")
          do (loop for (escreve direcao proximo) in entradas
                   for simbolo in (list #\0 #\1)
                   do (push (list estado simbolo proximo escreve direcao)
                            transicoes)
                      (when (eql simbolo #\0)
                        (push (list estado #\_ proximo escreve direcao)
                              transicoes))))
    (nreverse transicoes)))

(defun maquina-busy-beaver-2 ()
  "BB(2): a campeã de 2 estados — 6 passos e 4 uns, o máximo possível."
  (criar-maquina-turing
   "busy-beaver-2"
   "busy beaver de 2 estados: 6 passos, 4 uns (máximo possível)"
   (transicoes-busy-beaver
    '(((#\1 :direita "B") (#\1 :esquerda "B"))     ; A
      ((#\1 :esquerda "A") (#\1 :direita "para")))) ; B
   "A" '("para") '()))

(defun maquina-busy-beaver-3 ()
  "BB(3) campeã em uns, Σ(3) = 6: deixa 6 uns na fita em 13 passos.
Nenhuma máquina de 3 estados deixa mais uns que isso."
  (criar-maquina-turing
   "busy-beaver-3"
   "busy beaver de 3 estados campeã em uns: 6 uns em 13 passos"
   (transicoes-busy-beaver
    '(((#\1 :direita "B") (#\1 :esquerda "C"))     ; A
      ((#\1 :esquerda "A") (#\1 :direita "B"))     ; B
      ((#\1 :esquerda "B") (#\1 :esquerda "para")))) ; C
   "A" '("para") '()))

(defun maquina-busy-beaver-3-lenta ()
  "BB(3) campeã em passos, S(3) = 21: demora 21 passos para parar
(deixando 5 uns). Nenhuma máquina de 3 estados que para demora mais."
  (criar-maquina-turing
   "busy-beaver-3-lenta"
   "busy beaver de 3 estados campeã em passos: 21 passos, 5 uns"
   (transicoes-busy-beaver
    '(((#\1 :direita "B") (#\1 :direita "para"))   ; A
      ((#\1 :esquerda "B") (#\0 :direita "C"))     ; B
      ((#\1 :esquerda "C") (#\1 :esquerda "A"))))  ; C
   "A" '("para") '()))

(defun maquina-infinita ()
  "Escreve 1 e anda para a direita, para sempre. Serve para mostrar o
limite de passos — e por que nenhum programa decide a parada em geral."
  (criar-maquina-turing
   "infinita"
   "nunca para: escreve 1 e anda para a direita para sempre"
   '(("q0" #\_ "q0" #\1 :direita)
     ("q0" #\1 "q0" #\1 :direita))
   "q0" '("fim") '()))

(defparameter *maquinas-turing*
  (list (maquina-incremento-binario)
        (maquina-palindromo)
        (maquina-busy-beaver-2)
        (maquina-busy-beaver-3)
        (maquina-busy-beaver-3-lenta)
        (maquina-infinita))
  "Todas as máquinas embutidas, na ordem em que são apresentadas.")

(defun nomes-maquinas-turing ()
  "Nomes das máquinas embutidas."
  (mapcar #'maquina-turing-nome *maquinas-turing*))

(defun maquina-turing-por-nome (nome)
  "A máquina embutida chamada NOME, ou NIL se não existir."
  (find nome *maquinas-turing*
        :key #'maquina-turing-nome :test #'string=))

;;; ------------------------------------------------------------------
;;; O problema da parada (demonstração diagonal didática)
;;; ------------------------------------------------------------------

(defun demonstracao-parada ()
  "O argumento diagonal de Turing, passo a passo, como lista de linhas.
Não executa nada que trave: é a prova de que um decisor geral da parada
não pode existir, contada como uma história."
  (list
   "Suponha que exista um programa PARA?(programa, entrada) que sempre"
   "responde, em tempo finito, se o programa para ou entra em loop."
   "Construímos então o programa paradoxal D:"
   "  D(p): se PARA?(p, p) disser \"para\", entre em loop para sempre;"
   "        se disser \"loop\", pare imediatamente."
   "Agora rode D sobre ele mesmo, D(D). Só há duas possibilidades:"
   "  - se D(D) para, é porque PARA?(D, D) disse \"loop\" — contradição;"
   "  - se D(D) entra em loop, é porque PARA?(D, D) disse \"para\" —"
   "    contradição de novo."
   "Logo, PARA? não pode existir: a parada é indecidível. É por isso que"
   "o simulador deste projeto usa um limite de passos em vez de prometer"
   "uma resposta para qualquer máquina."))
