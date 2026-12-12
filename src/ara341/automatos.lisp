;;;; automatos.lisp — autômatos finitos determinísticos e não determinísticos.
;;;;
;;;; Um DFA (autômato finito determinístico) lê uma palavra símbolo a
;;;; símbolo; de cada estado, cada símbolo leva a no máximo um próximo
;;;; estado. A palavra é aceita se, ao final da leitura, o autômato estiver
;;;; num estado final.
;;;;
;;;; Um NFA (não determinístico) pode ter várias transições para o mesmo
;;;; símbolo e também transições-ε, que mudam de estado sem consumir
;;;; símbolo. A palavra é aceita se EXISTE um caminho de leitura que termina
;;;; num estado final.
;;;;
;;;; Este módulo implementa, passo a passo:
;;;;   1. simulação e aceitação em DFA e NFA (com fecho-ε);
;;;;   2. conversão NFA -> DFA pela construção de subconjuntos;
;;;;   3. minimização de DFA pelo algoritmo de Moore (refino de partição);
;;;;   4. equivalência de DFAs pelo produto cartesiano (com testemunha).

(in-package #:ara341)

;;; ------------------------------------------------------------------
;;; DFA
;;; ------------------------------------------------------------------

(defstruct (dfa (:constructor %criar-dfa))
  "Autômato finito determinístico. TRANSICOES é uma tabela hash cuja chave
é (estado . símbolo) e cujo valor é o estado de destino."
  estados alfabeto transicoes inicial finais)

(defun criar-dfa (estados alfabeto transicoes inicial finais)
  "Cria um DFA. TRANSICOES é uma lista de triplas (de símbolo para), com
SÍMBOLO sendo um caractere, por exemplo (\"q0\" #\a \"q1\")."
  (let ((tabela (make-hash-table :test #'equal)))
    (dolist (tripla transicoes)
      (destructuring-bind (de simbolo para) tripla
        (setf (gethash (cons de simbolo) tabela) para)))
    (%criar-dfa :estados estados :alfabeto alfabeto :transicoes tabela
                :inicial inicial :finais finais)))

(defun dfa-transicao (dfa estado simbolo)
  "Estado de destino de ESTADO lendo SÍMBOLO, ou NIL se não houver transição."
  (gethash (cons estado simbolo) (dfa-transicoes dfa)))

(defun dfa-simular (dfa palavra)
  "Simula o DFA sobre PALAVRA. Devolve dois valores: o estado final da
leitura (NIL se a leitura travar por falta de transição) e o caminho
percorrido, do estado inicial até o último estado alcançado."
  (let ((atual (dfa-inicial dfa))
        (caminho (list (dfa-inicial dfa))))
    (loop for simbolo across palavra
          do (let ((proximo (dfa-transicao dfa atual simbolo)))
               (unless proximo
                 (return-from dfa-simular (values nil (nreverse caminho))))
               (setf atual proximo)
               (push atual caminho)))
    (values atual (nreverse caminho))))

(defun dfa-aceita-p (dfa palavra)
  "Verdadeiro se o DFA aceita PALAVRA."
  (let ((final (dfa-simular dfa palavra)))
    (and final (member final (dfa-finais dfa) :test #'equal) t)))

;;; ------------------------------------------------------------------
;;; NFA
;;; ------------------------------------------------------------------

(defstruct (nfa (:constructor %criar-nfa))
  "Autômato finito não determinístico. TRANSICOES é uma tabela hash cuja
chave é (estado . símbolo) — símbolo NIL significa transição-ε — e cujo
valor é a lista de estados de destino."
  estados alfabeto transicoes inicial finais)

(defun criar-nfa (estados alfabeto transicoes inicial finais)
  "Cria um NFA a partir de uma lista de triplas (de símbolo para); símbolo
NIL representa uma transição-ε."
  (let ((tabela (make-hash-table :test #'equal)))
    (dolist (tripla transicoes)
      (destructuring-bind (de simbolo para) tripla
        (pushnew para (gethash (cons de simbolo) tabela) :test #'equal)))
    (%criar-nfa :estados estados :alfabeto alfabeto :transicoes tabela
                :inicial inicial :finais finais)))

(defun ordenar-estados (estados)
  "Ordena estados de forma determinística (pela representação impressa),
para que subconjuntos iguais tenham sempre a mesma forma canônica."
  (sort (copy-list estados) #'string<
        :key (lambda (estado) (format nil "~a" estado))))

(defun fecho-epsilon (nfa estados)
  "Fecho-ε de um conjunto de estados: todos os estados alcançáveis a partir
deles usando apenas transições-ε (incluindo os próprios)."
  (let ((alcancados (copy-list estados))
        (pilha (copy-list estados)))
    (loop while pilha
          do (let ((atual (pop pilha)))
               (dolist (destino (gethash (cons atual nil)
                                          (nfa-transicoes nfa)))
                 (unless (member destino alcancados :test #'equal)
                   (push destino alcancados)
                   (push destino pilha)))))
    (ordenar-estados alcancados)))

(defun nfa-mover (nfa estados simbolo)
  "Estados alcançáveis a partir de ESTADOS lendo SÍMBOLO (sem fecho-ε)."
  (let ((destinos '()))
    (dolist (estado estados)
      (dolist (destino (gethash (cons estado simbolo) (nfa-transicoes nfa)))
        (pushnew destino destinos :test #'equal)))
    destinos))

(defun nfa-aceita-p (nfa palavra)
  "Verdadeiro se o NFA aceita PALAVRA: simulamos o CONJUNTO de estados em
que o autômato pode estar, aplicando o fecho-ε a cada passo."
  (let ((atuais (fecho-epsilon nfa (list (nfa-inicial nfa)))))
    (loop for simbolo across palavra
          do (setf atuais
                   (fecho-epsilon nfa (nfa-mover nfa atuais simbolo)))
             (when (null atuais)
               (return-from nfa-aceita-p nil)))
    (and (intersection atuais (nfa-finais nfa) :test #'equal) t)))

;;; ------------------------------------------------------------------
;;; Construção de subconjuntos: NFA -> DFA
;;; ------------------------------------------------------------------

(defun nfa->dfa (nfa)
  "Converte o NFA num DFA equivalente pela construção de subconjuntos:
cada estado do DFA é o conjunto de estados em que o NFA pode estar.
Os estados do DFA recebem nomes \"S0\", \"S1\", ... na ordem em que são
descobertos (busca em largura). Devolve dois valores: o DFA e uma tabela
que associa cada nome ao subconjunto correspondente."
  (let ((nomes (make-hash-table :test #'equal)) ; subconjunto -> nome
        (subconjuntos (make-hash-table :test #'equal)) ; nome -> subconjunto
        (contador 0)
        (transicoes '())
        (finais '())
        (fila '()))
    (labels ((nome-de (subconjunto)
               (or (gethash subconjunto nomes)
                   (let ((nome (format nil "S~d" contador)))
                     (incf contador)
                     (setf (gethash subconjunto nomes) nome
                           (gethash nome subconjuntos) subconjunto)
                     (setf fila (append fila (list subconjunto)))
                     (when (intersection subconjunto (nfa-finais nfa)
                                         :test #'equal)
                       (push nome finais))
                     nome))))
      (let ((inicial (nome-de (fecho-epsilon nfa (list (nfa-inicial nfa))))))
        (loop while fila
              do (let* ((subconjunto (pop fila))
                        (nome (gethash subconjunto nomes)))
                   (dolist (simbolo (nfa-alfabeto nfa))
                     (let ((destino (fecho-epsilon
                                     nfa (nfa-mover nfa subconjunto simbolo))))
                       (when destino
                         (push (list nome simbolo (nome-de destino))
                               transicoes))))))
        (values (criar-dfa (loop for nome being the hash-keys of subconjuntos
                                 collect nome)
                           (nfa-alfabeto nfa)
                           (nreverse transicoes)
                           inicial
                           finais)
                subconjuntos)))))

;;; ------------------------------------------------------------------
;;; Minimização de DFA (algoritmo de Moore)
;;; ------------------------------------------------------------------

(defun completar-dfa (dfa)
  "Devolve um DFA equivalente e COMPLETO (toda transição definida),
acrescentando um estado sumidouro \"lixo\" se necessário. A minimização e
a equivalência trabalham sobre DFAs completos."
  (let ((faltando nil))
    (dolist (estado (dfa-estados dfa))
      (dolist (simbolo (dfa-alfabeto dfa))
        (unless (dfa-transicao dfa estado simbolo)
          (setf faltando t))))
    (if (not faltando)
        dfa
        (let ((transicoes '()))
          (dolist (estado (append (dfa-estados dfa) (list "lixo")))
            (dolist (simbolo (dfa-alfabeto dfa))
              (push (list estado simbolo
                          (or (dfa-transicao dfa estado simbolo) "lixo"))
                    transicoes)))
          (criar-dfa (append (dfa-estados dfa) (list "lixo"))
                     (dfa-alfabeto dfa)
                     transicoes
                     (dfa-inicial dfa)
                     (dfa-finais dfa))))))

(defun estados-alcancaveis (dfa)
  "Conjunto de estados alcançáveis a partir do estado inicial."
  (let ((vistos (list (dfa-inicial dfa)))
        (pilha (list (dfa-inicial dfa))))
    (loop while pilha
          do (let ((atual (pop pilha)))
               (dolist (simbolo (dfa-alfabeto dfa))
                 (let ((destino (dfa-transicao dfa atual simbolo)))
                   (when (and destino
                              (not (member destino vistos :test #'equal)))
                     (push destino vistos)
                     (push destino pilha))))))
    vistos))

(defun bloco-de (particao estado)
  "Índice do bloco da PARTIÇÃO que contém ESTADO."
  (position-if (lambda (bloco) (member estado bloco :test #'equal)) particao))

(defun minimizar-dfa (dfa)
  "Minimiza o DFA pelo algoritmo de Moore: começamos separando estados
finais de não finais e refinamos a partição enquanto dois estados do
mesmo bloco levarem, com algum símbolo, a blocos diferentes. No fim, cada
bloco vira um estado do DFA mínimo, nomeado \"q0\", \"q1\", ... em ordem de
descoberta a partir do estado inicial. Estados inalcançáveis são
descartados antes do refino."
  (let* ((completo (completar-dfa dfa))
         (alcancaveis (estados-alcancaveis completo))
         (finais (intersection alcancaveis (dfa-finais completo)
                               :test #'equal))
         (nao-finais (set-difference alcancaveis finais :test #'equal))
         (particao (remove nil (list finais nao-finais))))
    ;; Refino de Moore até a partição estabilizar.
    (loop
      (let ((nova '()))
        (dolist (bloco particao)
          (let ((grupos (make-hash-table :test #'equal)))
            (dolist (estado bloco)
              (let ((assinatura
                      (mapcar (lambda (simbolo)
                                (bloco-de particao
                                          (dfa-transicao completo estado
                                                         simbolo)))
                              (dfa-alfabeto completo))))
                (push estado (gethash assinatura grupos))))
            (maphash (lambda (assinatura estados)
                       (declare (ignore assinatura))
                       (push estados nova))
                     grupos)))
        (if (= (length nova) (length particao))
            (return)
            (setf particao nova))))
    ;; Monta o DFA quociente nomeando os blocos por busca em largura.
    (let ((nomes (make-hash-table :test #'eql)) ; índice do bloco -> nome
          (contador 0)
          (transicoes '())
          (novos-finais '())
          (fila '()))
      (labels ((nome-do-bloco (indice)
                 (or (gethash indice nomes)
                     (let ((nome (format nil "q~d" contador)))
                       (incf contador)
                       (setf (gethash indice nomes) nome)
                       (setf fila (append fila (list indice)))
                       (when (intersection (nth indice particao)
                                           (dfa-finais completo)
                                           :test #'equal)
                         (push nome novos-finais))
                       nome))))
        (let ((inicial (nome-do-bloco
                        (bloco-de particao (dfa-inicial completo)))))
          (loop while fila
                do (let* ((indice (pop fila))
                          (representante (first (nth indice particao)))
                          (nome (gethash indice nomes)))
                     (dolist (simbolo (dfa-alfabeto completo))
                       (let ((destino (bloco-de
                                       particao
                                       (dfa-transicao completo representante
                                                      simbolo))))
                         (push (list nome simbolo (nome-do-bloco destino))
                               transicoes)))))
          (criar-dfa (loop for nome being the hash-values of nomes collect nome)
                     (dfa-alfabeto completo)
                     (nreverse transicoes)
                     inicial
                     novos-finais))))))

;;; ------------------------------------------------------------------
;;; Equivalência de DFAs (produto cartesiano)
;;; ------------------------------------------------------------------

(defun dfa-equivalentes-p (dfa1 dfa2)
  "Verdadeiro se os dois DFAs aceitam exatamente a mesma linguagem.
Percorremos o produto cartesiano dos estados em largura: se algum par
alcançável tiver um estado final e outro não, as linguagens diferem e a
palavra que leva até esse par é uma TESTEMUNHA da diferença.
Devolve dois valores: o booleano e a testemunha (NIL se equivalentes).
Pressupõe o mesmo alfabeto nos dois DFAs."
  (let ((a (completar-dfa dfa1))
        (b (completar-dfa dfa2))
        (vistos (make-hash-table :test #'equal))
        (fila '()))
    (labels ((final-p (dfa estado)
               (and (member estado (dfa-finais dfa) :test #'equal) t))
             (visitar (par palavra)
               (unless (gethash par vistos)
                 (setf (gethash par vistos) t)
                 (setf fila (append fila (list (cons par palavra)))))))
      (visitar (cons (dfa-inicial a) (dfa-inicial b)) "")
      (loop while fila
            do (destructuring-bind ((estado-a . estado-b) . palavra)
                   (pop fila)
                 (when (not (eq (final-p a estado-a) (final-p b estado-b)))
                   (return-from dfa-equivalentes-p (values nil palavra)))
                 (dolist (simbolo (dfa-alfabeto a))
                   (visitar (cons (dfa-transicao a estado-a simbolo)
                                  (dfa-transicao b estado-b simbolo))
                            (concatenate 'string palavra (string simbolo)))))))
      (values t nil))))

;;; ------------------------------------------------------------------
;;; Exemplos embutidos
;;; ------------------------------------------------------------------

(defparameter *dfa-termina-em-ab*
  (criar-dfa '("q0" "q1" "q2")
             (list #\a #\b)
             '(("q0" #\a "q1") ("q0" #\b "q0")
               ("q1" #\a "q1") ("q1" #\b "q2")
               ("q2" #\a "q1") ("q2" #\b "q0"))
             "q0"
             '("q2"))
  "DFA que aceita as palavras sobre {a, b} terminadas em \"ab\":
q0 = nada útil lido, q1 = último símbolo foi a, q2 = terminou em ab.")

(defparameter *dfa-paridade-a-redundante*
  (criar-dfa '("q0" "q1" "q2" "q3")
             (list #\a #\b)
             '(("q0" #\a "q1") ("q0" #\b "q2")
               ("q1" #\a "q0") ("q1" #\b "q3")
               ("q2" #\a "q3") ("q2" #\b "q0")
               ("q3" #\a "q2") ("q3" #\b "q1"))
             "q0"
             '("q0" "q2"))
  "DFA com 4 estados que aceita as palavras com número PAR de a's.
q0 e q2 fazem o mesmo papel (par), assim como q1 e q3 (ímpar): a
minimização reduz o autômato a 2 estados.")
