;;;; web.lisp — servidor HTTP próprio, só em 127.0.0.1.
;;;;
;;;; Servidor mínimo sobre sb-bsd-sockets (contrib que acompanha o SBCL;
;;;; é o único ponto do projeto com código específico de implementação).
;;;; Escuta SOMENTE em 127.0.0.1, porta padrão 3410, e responde:
;;;;
;;;;   GET /                              página HTML em pt-BR
;;;;   GET /api/automato?palavra=abab     DFA "termina em ab"
;;;;   GET /api/regex?padrao=..&palavra=..  regex de Thompson
;;;;   GET /api/turing?maquina=..&entrada=..  máquina de Turing
;;;;   GET /api/lambda?expressao=..       cálculo lambda
;;;;   GET /api/grafico.svg               diagrama de estados
;;;;
;;;; Contrato: parâmetro ausente ou inválido -> 400; rota desconhecida ->
;;;; 404; método diferente de GET -> 405. JSON montado à mão (json.lisp),
;;;; charset=utf-8 em todas as respostas.

(in-package #:ara341)

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-bsd-sockets))

;;; ------------------------------------------------------------------
;;; Decodificação de URL (percent-encoding + sinal de mais)
;;; ------------------------------------------------------------------

(defun decodificar-url (texto)
  "Decodifica um trecho de URL: %XX vira o byte correspondente (a sequência
é interpretada como UTF-8) e + vira espaço."
  (let ((bytes '())
        (i 0)
        (n (length texto)))
    (loop while (< i n)
          do (let ((caractere (char texto i)))
               (cond
                 ((and (eql caractere #\%)
                       (< (+ i 2) n)
                       (digit-char-p (char texto (+ i 1)) 16)
                       (digit-char-p (char texto (+ i 2)) 16))
                  (push (parse-integer texto :start (+ i 1) :end (+ i 3)
                                       :radix 16)
                        bytes)
                  (incf i 3))
                 ((eql caractere #\+)
                  (push (char-code #\Space) bytes)
                  (incf i))
                 (t
                  ;; Caractere comum: entra como seus bytes UTF-8.
                  (loop for byte across
                        (sb-ext:string-to-octets (string caractere)
                                                 :external-format :utf-8)
                        do (push byte bytes))
                  (incf i)))))
    (sb-ext:octets-to-string
     (coerce (nreverse bytes) '(vector (unsigned-byte 8)))
     :external-format :utf-8)))

(defun analisar-consulta (consulta)
  "Transforma \"a=1&b=2\" numa lista de associação com valores decodificados."
  (when (and consulta (plusp (length consulta)))
    (let ((pares '()))
      (dolist (trecho (uiop:split-string consulta :separator "&"))
        (let ((igual (position #\= trecho)))
          (if igual
              (push (cons (decodificar-url (subseq trecho 0 igual))
                          (decodificar-url (subseq trecho (1+ igual))))
                    pares)
              (push (cons (decodificar-url trecho) "") pares))))
      (nreverse pares))))

(defun parametro (parametros nome)
  (cdr (assoc nome parametros :test #'string=)))

;;; ------------------------------------------------------------------
;;; Respostas das rotas (cada uma devolve código, tipo e corpo)
;;; ------------------------------------------------------------------

(defun resposta-erro (codigo mensagem)
  (values codigo "application/json; charset=utf-8"
          (json-objeto (list (cons "erro" (json-texto mensagem))))))

(defun rota-automato (parametros)
  (let ((palavra (parametro parametros "palavra")))
    (cond
      ((null palavra)
       (resposta-erro 400 "Parâmetro 'palavra' é obrigatório."))
      ((notevery (lambda (c) (member c '(#\a #\b))) palavra)
       (resposta-erro 400 "A palavra só pode conter os símbolos a e b."))
      (t
       (multiple-value-bind (final caminho)
           (dfa-simular *dfa-termina-em-ab* palavra)
         (declare (ignore final))
         (values 200 "application/json; charset=utf-8"
                 (json-objeto
                  (list (cons "palavra" (json-texto palavra))
                        (cons "aceita"
                              (json-booleano
                               (dfa-aceita-p *dfa-termina-em-ab* palavra)))
                        (cons "caminho" (json-lista-textos caminho))))))))))

(defun rota-regex (parametros)
  (let ((padrao (parametro parametros "padrao"))
        (palavra (parametro parametros "palavra")))
    (cond
      ((null padrao)
       (resposta-erro 400 "Parâmetro 'padrao' é obrigatório."))
      ((null palavra)
       (resposta-erro 400 "Parâmetro 'palavra' é obrigatório."))
      (t
       (handler-case
           (values 200 "application/json; charset=utf-8"
                   (json-objeto
                    (list (cons "padrao" (json-texto padrao))
                          (cons "palavra" (json-texto palavra))
                          (cons "aceita"
                                (json-booleano
                                 (regex-aceita-p padrao palavra))))))
         (error (condicao)
           (resposta-erro 400 (format nil "~a" condicao))))))))

(defun rota-turing (parametros)
  (let ((nome (parametro parametros "maquina"))
        (entrada (or (parametro parametros "entrada") "")))
    (cond
      ((null nome)
       (resposta-erro 400 "Parâmetro 'maquina' é obrigatório."))
      ((null (maquina-turing-por-nome nome))
       (resposta-erro 400
                      (format nil "Máquina desconhecida: ~a. Disponíveis: ~{~a~^, ~}."
                              nome (nomes-maquinas-turing))))
      (t
       (let ((resultado (executar-turing (maquina-turing-por-nome nome)
                                         entrada)))
         (values 200 "application/json; charset=utf-8"
                 (json-objeto
                  (list (cons "maquina" (json-texto nome))
                        (cons "entrada" (json-texto entrada))
                        (cons "status"
                              (json-texto
                               (string-downcase
                                (symbol-name (getf resultado :status)))))
                        (cons "passos"
                              (json-numero (getf resultado :passos)))
                        (cons "fita" (json-texto (getf resultado :fita)))
                        (cons "uns"
                              (json-numero (getf resultado :uns)))))))))))

(defun rota-lambda (parametros)
  (let ((expressao (parametro parametros "expressao")))
    (if (null expressao)
        (resposta-erro 400 "Parâmetro 'expressao' é obrigatório.")
        (handler-case
            (multiple-value-bind (resultado passos terminou)
                (normalizar (expandir-ambiente (lambda-analisar expressao)))
              (let ((pares (list (cons "expressao" (json-texto expressao))
                                 (cons "resultado"
                                       (json-texto
                                        (lambda-imprimir resultado)))
                                 (cons "passos" (json-numero passos))
                                 (cons "terminou"
                                       (json-booleano terminou))))
                    (numero (and terminou (church-numero resultado))))
                (when numero
                  (setf pares (append pares
                                      (list (cons "numero"
                                                  (json-numero numero))))))
                (values 200 "application/json; charset=utf-8"
                        (json-objeto pares))))
          (error (condicao)
            (resposta-erro 400 (format nil "~a" condicao)))))))

(defun pagina-inicial ()
  (with-output-to-string (saida)
    (flet ((linha (formato &rest argumentos)
             (apply #'format saida formato argumentos)
             (terpri saida)))
      (linha "<!DOCTYPE html>")
      (linha "<html lang=\"pt-BR\">")
      (linha "<head><meta charset=\"utf-8\">")
      (linha "<title>ARA 341 — Teoria da Computação</title></head>")
      (linha "<body style=\"font-family: monospace; background: #0d1117; color: #e6edf3; padding: 2em;\">")
      (linha "<h1>ARA 341 — Teoria da Computação em Common Lisp</h1>")
      (linha "<p><em>\"O que pode ser computado?\"</em></p>")
      (linha "<p>Autômatos finitos, expressões regulares, gramáticas livres")
      (linha "de contexto, máquina de Turing e cálculo lambda.</p>")
      (linha "<h2>API</h2>")
      (linha "<ul>")
      (linha "<li><a href=\"/api/automato?palavra=abab\">/api/automato?palavra=abab</a></li>")
      (linha "<li><a href=\"/api/regex?padrao=(a|b)*abb&amp;palavra=abb\">/api/regex?padrao=(a|b)*abb&amp;palavra=abb</a></li>")
      (linha "<li><a href=\"/api/turing?maquina=incremento&amp;entrada=1011\">/api/turing?maquina=incremento&amp;entrada=1011</a></li>")
      (linha "<li><a href=\"/api/lambda?expressao=soma%202%203\">/api/lambda?expressao=soma 2 3</a></li>")
      (linha "<li><a href=\"/api/grafico.svg\">/api/grafico.svg</a></li>")
      (linha "</ul>")
      (linha "<img src=\"/api/grafico.svg\" alt=\"Diagrama de estados do DFA\">")
      (linha "<p>Feito por allyxzs.</p>")
      (linha "</body></html>"))))

(defun rotear (metodo caminho parametros)
  "Despacha a requisição. Devolve código HTTP, tipo de conteúdo e corpo."
  (cond
    ((not (string= metodo "GET"))
     (resposta-erro 405 "Método não permitido: use GET."))
    ((string= caminho "/")
     (values 200 "text/html; charset=utf-8" (pagina-inicial)))
    ((string= caminho "/api/automato") (rota-automato parametros))
    ((string= caminho "/api/regex") (rota-regex parametros))
    ((string= caminho "/api/turing") (rota-turing parametros))
    ((string= caminho "/api/lambda") (rota-lambda parametros))
    ((string= caminho "/api/grafico.svg")
     (values 200 "image/svg+xml; charset=utf-8" (gerar-grafico-svg)))
    (t
     (resposta-erro 404 (format nil "Rota desconhecida: ~a" caminho)))))

;;; ------------------------------------------------------------------
;;; O servidor em si
;;; ------------------------------------------------------------------

(defun texto-status (codigo)
  (case codigo
    (200 "OK")
    (400 "Bad Request")
    (404 "Not Found")
    (405 "Method Not Allowed")
    (otherwise "Erro")))

(defun atender-cliente (socket-cliente)
  "Lê uma requisição HTTP, responde e fecha a conexão."
  (let ((fluxo (sb-bsd-sockets:socket-make-stream
                socket-cliente
                :input t :output t
                :external-format :utf-8
                :buffering :none)))
    (unwind-protect
         (handler-case
             (let ((linha-requisicao (read-line fluxo nil nil)))
               (when linha-requisicao
                 ;; Descarta os cabeçalhos até a linha vazia.
                 (loop for linha = (read-line fluxo nil nil)
                       while (and linha
                                  (plusp (length
                                          (string-right-trim
                                           '(#\Return) linha)))))
                 (let* ((partes (uiop:split-string
                                 (string-right-trim '(#\Return)
                                                    linha-requisicao)
                                 :separator " "))
                        (metodo (first partes))
                        (alvo (or (second partes) "/"))
                        (interrogacao (position #\? alvo))
                        (caminho (if interrogacao
                                     (subseq alvo 0 interrogacao)
                                     alvo))
                        (consulta (when interrogacao
                                    (subseq alvo (1+ interrogacao)))))
                   (multiple-value-bind (codigo tipo corpo)
                       (rotear metodo caminho (analisar-consulta consulta))
                     (format fluxo "HTTP/1.1 ~d ~a~c~c"
                             codigo (texto-status codigo)
                             #\Return #\Newline)
                     (format fluxo "Content-Type: ~a~c~c"
                             tipo #\Return #\Newline)
                     (format fluxo "Content-Length: ~d~c~c"
                             (length (sb-ext:string-to-octets
                                      corpo :external-format :utf-8))
                             #\Return #\Newline)
                     (format fluxo "Connection: close~c~c~c~c"
                             #\Return #\Newline #\Return #\Newline)
                     (write-string corpo fluxo)
                     (finish-output fluxo)))))
           (error () nil))
      (close fluxo)
      (sb-bsd-sockets:socket-close socket-cliente))))

(defun servir (&key (porta 3410))
  "Sobe o servidor HTTP escutando SOMENTE em 127.0.0.1:PORTA.
Bloqueia até ser interrompido (Ctrl+C)."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) porta)
    (sb-bsd-sockets:socket-listen socket 16)
    (format t "ARA 341 servindo em http://127.0.0.1:~d/ (Ctrl+C para parar)~%"
            porta)
    (finish-output)
    (loop
      (let ((cliente (sb-bsd-sockets:socket-accept socket)))
        (when cliente
          (atender-cliente cliente))))))
