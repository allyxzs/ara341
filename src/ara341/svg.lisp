;;;; svg.lisp — o diagrama de estados de assets/grafico.svg, gerado à mão.
;;;;
;;;; O SVG é montado como texto, com coordenadas fixas: a saída é
;;;; determinística byte a byte em qualquer versão do SBCL. Um teste
;;;; compara o arquivo versionado com esta função, e o CI regenera o
;;;; arquivo e confere com git diff. O texto termina com quebra de linha
;;;; (o editor web do GitHub sempre acrescenta uma ao salvar).
;;;;
;;;; O diagrama mostra o DFA que aceita palavras terminadas em "ab":
;;;; q0 (inicial), q1 (último símbolo foi a) e q2 (final, círculo duplo).

(in-package #:ara341)

(defun gerar-grafico-svg ()
  "O diagrama de estados do DFA \"termina em ab\" como texto SVG."
  (with-output-to-string (saida)
    (flet ((linha (formato &rest argumentos)
             (apply #'format saida formato argumentos)
             (terpri saida)))
      (linha "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"760\" height=\"400\" viewBox=\"0 0 760 400\">")
      (linha "  <rect width=\"760\" height=\"400\" fill=\"#0d1117\"/>")
      (linha "  <text x=\"380\" y=\"48\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"22\" text-anchor=\"middle\">DFA: palavras terminadas em ab</text>")
      (linha "  <defs>")
      (linha "    <marker id=\"seta\" markerWidth=\"10\" markerHeight=\"10\" refX=\"8\" refY=\"3\" orient=\"auto\">")
      (linha "      <path d=\"M0,0 L8,3 L0,6 z\" fill=\"#58a6ff\"/>")
      (linha "    </marker>")
      (linha "  </defs>")
      ;; Seta de entrada no estado inicial.
      (linha "  <line x1=\"40\" y1=\"200\" x2=\"92\" y2=\"200\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"40\" y=\"185\" fill=\"#8b949e\" font-family=\"monospace\" font-size=\"14\">início</text>")
      ;; Transições retas: q0 -a-> q1, q1 -b-> q2.
      (linha "  <line x1=\"186\" y1=\"200\" x2=\"328\" y2=\"200\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"257\" y=\"188\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">a</text>")
      (linha "  <line x1=\"426\" y1=\"200\" x2=\"568\" y2=\"200\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"497\" y=\"188\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">b</text>")
      ;; Laços: q0 -b-> q0, q1 -a-> q1.
      (linha "  <path d=\"M 118 158 C 90 95, 190 95, 162 158\" fill=\"none\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"140\" y=\"100\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">b</text>")
      (linha "  <path d=\"M 358 158 C 330 95, 430 95, 402 158\" fill=\"none\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"380\" y=\"100\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">a</text>")
      ;; Retornos por baixo: q2 -a-> q1, q2 -b-> q0.
      (linha "  <path d=\"M 590 242 C 540 320, 440 320, 398 246\" fill=\"none\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"497\" y=\"325\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">a</text>")
      (linha "  <path d=\"M 600 240 C 480 375, 260 375, 158 246\" fill=\"none\" stroke=\"#58a6ff\" stroke-width=\"2\" marker-end=\"url(#seta)\"/>")
      (linha "  <text x=\"380\" y=\"372\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"18\" text-anchor=\"middle\">b</text>")
      ;; Estados.
      (linha "  <circle cx=\"140\" cy=\"200\" r=\"46\" fill=\"#161b22\" stroke=\"#58a6ff\" stroke-width=\"2\"/>")
      (linha "  <text x=\"140\" y=\"208\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"22\" text-anchor=\"middle\">q0</text>")
      (linha "  <circle cx=\"380\" cy=\"200\" r=\"46\" fill=\"#161b22\" stroke=\"#58a6ff\" stroke-width=\"2\"/>")
      (linha "  <text x=\"380\" y=\"208\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"22\" text-anchor=\"middle\">q1</text>")
      (linha "  <circle cx=\"620\" cy=\"200\" r=\"46\" fill=\"#161b22\" stroke=\"#3fb950\" stroke-width=\"2\"/>")
      (linha "  <circle cx=\"620\" cy=\"200\" r=\"38\" fill=\"none\" stroke=\"#3fb950\" stroke-width=\"2\"/>")
      (linha "  <text x=\"620\" y=\"208\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"22\" text-anchor=\"middle\">q2</text>")
      (linha "  <text x=\"380\" y=\"392\" fill=\"#8b949e\" font-family=\"monospace\" font-size=\"13\" text-anchor=\"middle\">ARA 341 — Teoria da Computação em Common Lisp</text>")
      (linha "</svg>"))))
