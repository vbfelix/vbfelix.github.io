---
version: "alpha"
name: "Caderno estatístico em lousa"
description: "Identidade editorial de Vinícius Félix: investigação, método e clareza sobre uma superfície de lousa verde."
colors:
  primary: "#16261D"
  on-primary: "#EEF2EC"
  surface: "#111E17"
  surface-deep: "#0D1812"
  text: "#EEF2EC"
  text-muted: "#9EB0A5"
  line: "#648477"
  link: "#B8D9DF"
  accent: "#E6D47A"
  selection: "#46685B"
typography:
  display:
    fontFamily: "Georgia, Times New Roman, serif"
    fontSize: "clamp(2.5rem, 5vw, 4rem)"
    fontWeight: 400
    lineHeight: 1.1
    letterSpacing: "-0.04em"
  heading:
    fontFamily: "Georgia, Times New Roman, serif"
    fontSize: "1.75rem"
    fontWeight: 400
    lineHeight: 1.2
    letterSpacing: "-0.04em"
  body:
    fontFamily: "Segoe UI, Arial, sans-serif"
    fontSize: "1rem"
    fontWeight: 400
    lineHeight: 1.7
  label:
    fontFamily: "Consolas, Courier New, monospace"
    fontSize: "0.75rem"
    fontWeight: 400
    lineHeight: 1.5
    letterSpacing: "0.11em"
rounded:
  none: 0px
  card: 6px
  logo: 4px
spacing:
  xs: 0.45rem
  sm: 0.7rem
  md: 1rem
  lg: 2rem
  xl: 3rem
components:
  card:
    backgroundColor: "{colors.surface}"
    textColor: "{colors.text}"
    rounded: "{rounded.card}"
    padding: "{spacing.md}"
  link:
    textColor: "{colors.link}"
  link-hover:
    textColor: "{colors.accent}"
  utility-link:
    backgroundColor: "transparent"
    textColor: "{colors.text}"
    rounded: "{rounded.none}"
    padding: "0.65rem 1rem"
---

## Overview

O site deve parecer um caderno de campo de estatística: sóbrio, investigativo e humano. A base é uma lousa verde profunda, com poeira de giz e diagramas estatísticos discretos. O conteúdo tem prioridade sobre a decoração. Cada elemento visual deve ajudar a leitura, revelar método ou orientar a navegação.

## Colors

`primary` é a lousa e domina a página. `surface` é o verde sólido mais escuro da barra de navegação, de cartões, faixas e rodapé, e separa esses blocos sem romper o campo visual. `text` é um branco-giz, nunca branco puro. `link` é azul de giz para referências e navegação. `accent` é amarelo de giz e fica reservado para hover, foco e ênfase de interação. `line` estrutura tabelas, cartões e divisões com baixo contraste.

Mantenha contraste AA em textos e controles. Use a textura de giz apenas como fundo de baixa opacidade, fixa na tela: a poeira é ruído procedural e as fórmulas ficam numa camada acima dela. Onde as fórmulas cruzariam uma lista de títulos, como o arquivo do Blog, um painel `surface` com 72% de opacidade e borda de giz suave protege a leitura. Nunca a aplique sobre blocos de código, tabelas ou imagens informativas.

## Typography

Títulos usam a serif editorial, com peso normal e leve compressão de letras. O corpo usa uma sans serif de sistema para leitura contínua. Metadados, rótulos e referências curtas usam a mono, em caixa alta somente quando forem rótulos de seção. Não use fontes decorativas, pesos pesados ou títulos em caixa alta.

## Layout

Em páginas de leitura, a coluna de conteúdo tem no máximo 900px. Todas as páginas usam a mesma largura útil de 1120px, alinhada à esquerda pela mesma linha: nos artigos ela se divide entre a coluna de texto e o sumário lateral de 240px; no Blog, cada entrada do arquivo fica limitada a 72 caracteres por linha. Use a escala de espaçamento e separadores de uma linha para formar ritmo, em vez de caixas empilhadas. Em telas estreitas, uma coluna é a regra para blocos editoriais e para a apresentação pessoal.

## Elevation & Depth

Não use sombras. A profundidade vem de tons de verde, bordas `line` e da textura de fundo. Cartões permanecem planos e só revelam interação por mudança de borda, cor de link ou foco visível.

## Shapes

As formas são essencialmente retangulares. A borda arredondada de 6px é exclusiva de cartões e mídia de portfólio. Links utilitários, tabelas e divisores não recebem cantos arredondados.

## Components

Cartões de portfólio usam `surface`, borda `line` e título serif. Imagens de capa usam proporção 16:9 e preservam sua composição, sem corte automático. Links têm sublinhado fino e afastado do texto; títulos de listas e trilhas de navegação ficam sem sublinhado e o ganham, em `accent`, no hover e no foco. Em páginas internas, o bloco de título segue a ordem trilha, título e subtítulo, com a trilha em rótulo mono e o subtítulo em `text-muted`, limitado a 65 caracteres por linha. O foco usa contorno de 2px em `accent` ou `link`, com espaço externo suficiente. Controles de navegação devem continuar legíveis sobre a lousa e respeitar o mesmo estado de foco. Menus suspensos usam `surface-deep` com borda `line`; o item sob o cursor, em foco ou ativo recebe fundo `surface` e texto `accent`, nunca uma faixa clara.

## Do's and Don'ts

Faça:

* Use gráficos, eixos, distribuições e textura de giz como vocabulário visual quando forem relevantes ao conteúdo.
* Preserve bastante espaço para a prosa e para a evidência.
* Trate acessibilidade como parte da identidade: contraste, foco visível e texto alternativo são obrigatórios.

Não faça:

* Não introduza gradientes chamativos, sombras, vidro fosco ou cores saturadas fora da paleta. A única exceção é o desfoque de 2px do painel do arquivo do Blog, aprovado pelo autor em 09/12/2026.
* Não use azul ou amarelo como grandes superfícies decorativas.
* Não transforme o fundo em ilustração concorrente do conteúdo.
