# Changelog

Todas as mudanças importantes do ARA 341 são registradas aqui.

## [1.0.0] - 2026-12-12

### Adicionado

- Autômatos finitos: DFA (simulação e aceitação), NFA com transições-ε e
  fecho-ε, conversão NFA → DFA pela construção de subconjuntos,
  minimização de DFA pelo algoritmo de Moore e equivalência de DFAs pelo
  produto cartesiano, com palavra testemunha quando diferem.
- Expressões regulares com parser próprio (concatenação, `|`, `*`, `+`,
  `?`, parênteses e escapes) compiladas pela construção de Thompson.
- Gramáticas livres de contexto na forma normal de Chomsky com o
  algoritmo CYK: `a^n b^n` e palíndromos pares.
- Máquina de Turing com fita infinita nos dois sentidos e limite de
  passos: incremento binário, reconhecedor de palíndromos, busy beavers
  BB(2) e BB(3) (campeãs em uns e em passos) e a demonstração diagonal
  do problema da parada.
- Cálculo lambda sem tipos: parser com `λ` ou `\\`, alfa-conversão,
  substituição sem captura, redução beta em ordem normal, numerais de
  Church (soma e multiplicação) e fatorial recursivo via combinador Y.
- Hierarquia de Chomsky ligando os módulos, com classificação de exemplos.
- CLI em pt-BR (`demo`, `automato`, `regex`, `turing`, `lambda`, `serve`)
  e servidor web próprio só em `127.0.0.1:3410`, com API JSON montada à
  mão e contrato 400/404/405.
- README detalhado, logo, diagrama de estados gerado pelo próprio código,
  GIF e print do terminal, testes com harness próprio e CI no GitHub.
