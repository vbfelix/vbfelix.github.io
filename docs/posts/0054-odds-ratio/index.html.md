# O que todo cliente que cancelou tem em comum pode não explicar o churn

Fonte: https://vbfelix.github.io/posts/0054-odds-ratio/index.html

### A característica mais comum entre quem saiu era a mais comum entre quem ficou

Numa análise recente de *churn*, a saída de clientes, nenhuma característica era muito frequente entre os clientes que cancelaram, e as poucas que eram apareciam em proporção parecida entre os clientes ativos. A pergunta era quais variáveis, olhadas uma a uma, mais pesavam no *churn* da empresa, e o caminho que já se usava era contar o que aparecia com mais frequência entre quem tinha saído. Com uma base pequena, essa contagem não me levou a lugar nenhum, porque uma característica que aparece na mesma proporção nos dois grupos não ajuda a indicar quem vai sair. O que resolveu foi trocar a pergunta: em vez de contar o que os clientes que saíram têm, comparar a chance de cada característica entre quem saiu e quem ficou. Essa comparação se chama razão de chances, ou *odds ratio*.

*"Para entender o churn, olhe o que os clientes que cancelaram têm em comum."* É o conselho que aparece em quase toda reunião sobre retenção, e ele tem um defeito que não aparece na hora: descreve um grupo sem compará-lo com nada. Chamo isso de retrato sem contraste, o perfil montado só com quem saiu. A minha posição, formada nessa análise, é que o retrato sem contraste mostra o que é comum na base, e que o sinal de saída só aparece na comparação com quem ficou. Para chegar à razão de chances, porém, é preciso separar duas palavras que o dia a dia trata como sinônimos.

### A casa de apostas já sabia

Probabilidade pode ser estimada a partir da fração de vezes em que um evento específico acontece. Se 20 de 100 clientes cancelaram no último ano, a probabilidade de cancelar é de 20%:

$$
p = \frac{\text{eventos}}{\text{total}}
$$

Chance é outra conta. Ela divide a probabilidade de o evento acontecer pela probabilidade de não acontecer:

$$
\text{odds} = \frac{p}{1 - p}
$$

Com $p = 0{,}2$, a chance é $0{,}2 / 0{,}8 = 0{,}25$; ou seja, para cada cliente que cancela, quatro ficam. É o jeito como as casas de apostas falam, só que do ponto de vista de quem aposta contra. Um cavalo "3 para 1" é aquele que, a cada quatro corridas, perderia três e venceria uma: a chance de ele perder é 3, a de vencer é 1/3, e a probabilidade de vitória é de 25%. As duas medidas carregam a mesma informação em escalas diferentes: a probabilidade vai de 0 a 1, e a chance vai de 0 até quase o infinito, vale 1 quando o evento é tão provável quanto o seu contrário e cresce rápido quando $p$ se aproxima de 1. Com $p = 0{,}5$ a chance é 1; com $p = 0{,}9$ ela já é 9.

A razão de chances é a divisão de duas chances. Ela compara a chance de algo num grupo com a chance da mesma coisa em outro grupo, e por isso ela não existe sem os dois grupos. O exemplo mais conhecido de para que isso serve vem da medicina.

### Quase todo homem fumava, e mesmo assim

Em 1950, Richard Doll e Austin Bradford Hill publicaram no *British Medical Journal* um estudo sobre cigarro e câncer de pulmão ([Doll e Hill, *Smoking and Carcinoma of the Lung*, *British Medical Journal*](https://pmc.ncbi.nlm.nih.gov/articles/PMC2038856/)). Foram entrevistados pacientes com câncer de pulmão e, para cada um, um paciente do mesmo hospital, do mesmo sexo e da mesma faixa de idade, internado por outra doença.

Esse delineamento, em que os grupos são montados pelo desfecho, doente ou não doente, e depois se pergunta pela exposição, que aqui é fumar, se chama estudo caso-controle. Os pacientes com câncer são os casos, e os outros, os controles.

Entre os homens, 647 dos 649 pacientes com câncer de pulmão fumavam (99,7%). Olhar só para esse número é o retrato sem contraste na forma mais pura: você conclui que quase todos os doentes fumavam, e a conclusão está certa, mas não prova nada, porque entre os 649 controles 622 também fumavam (95,8%).

No fim dos anos 1940, entre os homens internados em Londres, fumar era o comum, e uma característica comum tende a aparecer em qualquer grupo que você montar. Quando se põem os dois números lado a lado, aparece um segundo problema: perto de 100%, as porcentagens ficam espremidas, e 99,7% e 95,8% parecem quase iguais.

A razão de chances olha a mesma comparação na escala da chance. Os números cabem numa tabela de duas linhas e duas colunas, a tabela 2x2, com a exposição nas linhas e o desfecho nas colunas.

|  | Casos (com câncer) | Controles (sem câncer) |
|---|---|---|
| Fumantes | $a = 647$ | $b = 622$ |
| Não fumantes | $c = 2$ | $d = 27$ |

A chance de ter fumado entre os casos é $a/c = 647/2$, e entre os controles é $b/d = 622/27$. A razão entre as duas é:

$$
\text{OR} = \frac{a/c}{b/d} = \frac{ad}{bc}
$$ {#eq-or}

Com os números de Doll e Hill, $\text{OR} = (647 \times 27)/(622 \times 2) \approx 14$. **As porcentagens de fumantes parecem próximas, 99,7% e 95,8%, mas a chance de ter fumado é 14 vezes maior entre os homens com câncer de pulmão do que entre os que não tinham a doença.**

O estudo também mostra por que a razão de chances se tornou a medida dos estudos caso-controle. Como os pesquisadores escolheram quantos doentes e quantos controles entrariam, a proporção de doentes na amostra não diz nada sobre a proporção de doentes na população, e a probabilidade de ter câncer sendo fumante não pode ser calculada só com os dados da amostra.

### Todo cliente que cancelou respira

A análise de *churn* começa com o mesmo delineamento do estudo de Doll e Hill: os grupos são definidos pelo desfecho. Você tem um grupo que já viveu o desfecho, os clientes que cancelaram, e um grupo que não viveu, os clientes ativos, e quer saber que características discriminam os dois, isto é, separam quem saiu de quem ficou. A diferença é que, no *churn*, você costuma ter a base inteira, a população, coisa que o contexto acadêmico raramente permite. O retrato sem contraste falha aqui por três motivos, que aparecem juntos quando a base é pequena:

- a característica mais frequente entre quem saiu costuma ser frequente na base inteira, como o cigarro entre os homens internados de 1950;
- uma característica que separa bem os dois grupos pode ser rara, e por isso some na contagem de frequência;
- com poucos clientes que cancelaram, nenhuma característica chega a ser muito frequente, e a lista do que eles têm em comum fica vazia ou óbvia.

O primeiro motivo engana pela presença, e o segundo, pela ausência. O que separa uma característica útil de uma inútil é a comparação entre os grupos, que a contagem não faz.

### O fator que a contagem jogou fora

Imagine uma base com 40 clientes que cancelaram num ano e 400 ativos, um *churn* de 9,1%, e duas características candidatas, que vou chamar de fatores. O fator A, digamos estar no plano mensal, aparece em 24 dos 40 clientes que saíram e em 220 dos 400 ativos. O fator B, digamos ter aberto três chamados ou mais no último trimestre, aparece em 6 dos 40 que saíram e em 8 dos 400 ativos. Na contagem por frequência, o fator A é o achado: está em 60% dos clientes que cancelaram, contra 15% para o fator B.

Com o fator no lugar da exposição e o cancelamento no lugar do desfecho, a tabela 2x2 do fator B tem:

| Fator | Entre os que cancelaram | Entre os ativos | Razão de chances |
|---|---|---|---|
| A | 24 de 40 (60%) | 220 de 400 (55%) | 1,23 |
| B | 6 de 40 (15%) | 8 de 400 (2%) | 8,65 |

Pela @eq-or, $\text{OR} = (6 \times 392)/(8 \times 34) \approx 8{,}65$. A tabela acima traz a mesma conta para os dois fatores.

O fator A aparece em 60% de quem saiu e em 55% de quem ficou, e a razão de chances de 1,23 diz que ele mal distingue os dois grupos. O fator B, que a contagem deixaria de lado, tem chance 8,65 vezes maior entre os clientes que cancelaram. A leitura do número é simples: razão de chances igual a 1 significa que a característica aparece com a mesma chance nos dois grupos; acima de 1, ela está associada ao *churn*; abaixo de 1, está associada a ficar).

A razão de chances tem uma propriedade que justifica a ideia de fixar o *churn* e comparar as duas bases. Por isso você pode partir do desfecho e ainda assim dizer quantas vezes a chance de cancelar é maior entre quem tem a característica, que é o que interessa a quem vai agir sobre ela. E o número não muda se você usar todos os ativos ou só uma amostra deles, o que ajuda quando a base ativa é grande e a que cancelou é pequena.

### Oito vezes mais chance, cinco vezes mais churn

O primeiro cuidado é com a palavra "chance". Uma razão de chances de 8,65 não quer dizer que o cliente com o fator B tem 8,65 vezes mais probabilidade de cancelar. Na base do exemplo, 6 dos 14 clientes com o fator B cancelaram, ou 42,9%, e 34 dos 426 sem o fator cancelaram, ou 8,0%.

O risco relativo, a razão entre as duas probabilidades, é 5,37. A razão de chances se aproxima do risco relativo quando o evento é raro nos grupos comparados e se afasta dele, para cima, quando o evento é comum. Mesmo com *churn* geral de 9%, entre os clientes com o fator B ele chega a 42,9%, e é aí que a razão de chances se descola do risco relativo. Quem apresenta "8,65 vezes mais chance" como "8,65 vezes mais provável" exagera o efeito sem perceber.

O segundo cuidado é com o tamanho da base. Com poucos clientes em alguma das quatro células da tabela, o número pode ser gigantesco.

O terceiro cuidado é que, ao analisar desta forma, a razão de chances de uma variável olha uma variável de cada vez. Porém, separar o efeito de cada fator com os outros mantidos fixos é um trabalho possível, que vai exigir uma modelagem mais complexa. Escrevi sobre uma delas, a regressão logística, em inglês e com os passageiros do Titanic, em [An intro to: Logistic Regression](https://vbfelix.github.io/posts/0010-logistic-regression/).

O quarto cuidado é com a quantidade de testes. Quando você calcula a razão de chances de dezenas de variáveis, uma a uma, algumas vão parecer associadas ao *churn* por acaso.

### Compare antes de contar

O retrato sem contraste descreve a sua base, e não o seu *churn*. A razão de chances resolve isso porque obriga a comparação.

Essa leitura é o primeiro passo, uma triagem de sinais, e não o modelo de retenção. Depois dela vêm os modelos que consideram vários fatores ao mesmo tempo e o tempo até o cancelamento, e eles podem ser muito mais complexos, mas começam melhor quando a triagem já separou o que é comum do que é discriminante.
