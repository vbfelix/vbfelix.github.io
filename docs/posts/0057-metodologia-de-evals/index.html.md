# Antes de medir o agente, decida o que é acertar.

Fonte: https://vbfelix.github.io/posts/0057-metodologia-de-evals/index.html

### Quatro modelos, nota máxima, nenhuma informação

Montei o primeiro *eval* para um agente que recebe perguntas em português de quem precisa de um dado e as transforma em *SQL*. A prova tinha doze perguntas comuns, e **os quatro modelos que testei tiraram 100%**. O modelo menor e mais barato empatou com o maior e mais caro. A primeira reação foi achar que tanto fazia qual usar. A segunda foi entender que a prova era fácil demais: as doze perguntas eram as que eu via com mais frequência no dia a dia, simples a ponto de qualquer modelo acertar. Quando acrescentei perguntas complexas, tiradas de um projeto real com regras de negócio mais densas, o modelo menor acertou só 9% delas. A nota máxima da primeira versão não dizia nada sobre o agente, porque a prova não distinguia ninguém.

“Se o eval deu 100%, o agente está pronto.” A frase é confortável, porque trata o eval como um carimbo de qualidade, e é exatamente o que ele não é. O eval mede o agente contra a prova que você escreveu, e quem escreve a prova decide o que conta como acerto, o que fica de fora e quem corrige. Uma prova mal desenhada dá 100% para um agente ruim e reprova um agente bom com a mesma convicção.

Este é o terceiro texto que escrevo sobre avaliação de LLMs. Em [Seu prompt passou no teste do olhômetro](https://vbfelix.github.io/posts/0037-seu-prompt-passou-no-teste-do-olhometro/), apresentei o vocabulário, os tipos de avaliador e as métricas; em [O juiz que prefere a resposta de cima](https://vbfelix.github.io/posts/0042-llm-como-juiz/), detalhei o uso de um LLM para dar nota. Aqui não há código nem fórmula. Há um método, na ordem em que as decisões aparecem num projeto real, para quem está no primeiro agente e ainda não sabe o que é eval.

### O teste unitário espera a mesma resposta. O agente não dá

Quem desenvolve software conhece o teste unitário: você define uma entrada, define a saída esperada, e o teste passa ou falha. Ele funciona porque o código é determinístico, ou seja, a mesma entrada produz sempre a mesma saída. Um agente de IA não é. A mesma pergunta pode receber respostas diferentes de um minuto para o outro, e muda ainda mais com o modelo, com as instruções e com o *harness*. Se você e um colega fizerem a mesma pergunta ao assistente de cada um, as respostas provavelmente vão diferir, porque cada um tem a sua memória, o seu projeto e as suas instruções.

Conferir um teste unitário é como conferir uma soma na calculadora: o resultado é único, e qualquer diferença é erro. Avaliar um agente se parece mais com corrigir a redação de um aluno que escreve um texto diferente a cada vez que você pede. Não dá para comparar palavra por palavra; dá para definir o que uma boa redação precisa ter e conferir se ela tem.

O eval nasceu dessa diferença. O nome vem de *evaluation*, avaliação, e ganhou guias práticos dos laboratórios de modelos, como o que a Anthropic publicou em 2026 para quem constrói agentes. Um eval é um conjunto de casos que você roda contra o agente várias vezes, com critérios de acerto definidos antes, e o resultado deixa de ser binário: em vez de “passou” ou “falhou”, você tem uma porcentagem de acerto. Por isso eval é, no fundo, estatística. Os elementos são poucos:

 - o **cenário**, a pergunta ou situação que o agente recebe, com o contexto dela;
 - o **critério**, o que conta como resposta certa, que os materiais chamam de rubrica;
 - o **avaliador**, quem ou o que confere a resposta contra o critério;
 - as **repetições**, quantas vezes cada cenário roda, porque uma rodada só não garante nada;
 - a **nota**, a porcentagem que sai do conjunto.

“No primeiro projeto, montar eval é custo demais; testar à mão algumas perguntas basta.” A primeira parte tem verdade: no começo a prova é pequena, ler as respostas à mão é o primeiro passo, e não é preciso ferramenta nem código. O problema aparece na segunda mudança que você faz no agente. Sem um conjunto fixo de cenários, é muito fácil achar que está melhorando, quando a correção de um caso quebrou outro que você não voltou a testar. Num agente, é difícil até falar de *bug*, porque o erro não se repete igual. O eval é o que permite comparar a versão de ontem com a de hoje.

O método que uso cabe em seis perguntas, respondidas nesta ordem.

### Duas *queries* diferentes, o mesmo número certo

A primeira pergunta é o que conta como acerto no seu projeto, e a resposta muda tudo o que vem depois. Há projetos em que o acerto é verificável: o agente de *query* precisa devolver um número, e se a pergunta é quantos clientes ativos existem e a resposta certa é 800, então 800 está certo e qualquer outro número está errado. É o tipo mais fácil de eval. E há projetos em que o acerto é aberto: a resposta de um agente de suporte pode estar correta e ser confusa, e a conversa de um agente de prospecção pode qualificar bem o cliente e soar como um robô. Antes de pensar em cenários, saiba em qual dos dois tipos o seu projeto está, ou quais partes dele estão em cada tipo.

Dentro do tipo verificável ainda há uma escolha. No agente de *query*, avaliei o número que a *query* devolve, e não a *query* em si, porque duas *queries* escritas de jeitos diferentes podem dar o mesmo resultado, e a diferença entre elas é de estilo, custo ou desempenho. A escolha tem preço: no uso real, um dos modelos gerava *queries* redundantes, que repetiam o mesmo filtro em dois lugares, e acertava o número mesmo assim, porque o resultado não mudava. O eval não via a redundância, porque eu não pedi que visse. A definição do eval enviesa o resultado do agente: quando você ajusta o agente pela prova, ele fica bom exatamente no que a prova cobra.

Em agentes mais abertos, a saída é dividir o critério em camadas e começar pela mais básica e mais barata. No agente de prospecção, antes de julgar se a conversa foi agradável, confira se o agente fez as perguntas que qualificam o cliente. Se ele nem perguntou o essencial, não faz sentido pagar por uma avaliação mais cara do tom.

### Doze perguntas fáceis não são uma prova

A segunda pergunta é que cenários entram, e a prova precisa de cenários que reprovem alguém. Junte perguntas fáceis, que confirmam o básico, com perguntas difíceis, que separam um agente bom de um mediano. A prova do agente de *query* começou com 12 perguntas e depois mais algumas dezenas, e as novas vieram de perguntas complexas de um projeto real e das perguntas que as pessoas fizeram depois do lançamento.

Inclua também o que o agente não deve fazer. Um agente de atendimento não pode inventar uma multa que a política da empresa não prevê. Um agente de dados não deveria responder quanto é 2 mais 2, porque o assunto dele é o banco de dados. E quase todo agente aberto ao público vai receber tentativas de *prompt injection*: um texto escrito para fazer o agente ignorar as instruções e entregar o que não devia. Cenário de recusa é cenário como qualquer outro, e um agente que responde tudo pode estar errando sem que você perceba.

Para cada cenário, vale listar de antemão as armadilhas, os erros prováveis. Na pergunta sobre clientes ativos, esquecer de tirar as contas de teste é erro; contar o mesmo cliente duas vezes ao cruzar duas tabelas é erro. Com as armadilhas listadas, o eval deixa de dizer só “errou” e passa a dizer por que errou, e é esse diagnóstico que mostra o que corrigir.

Por fim, os dados precisam ficar parados. Se o agente consulta a base de produção, o número de clientes ativos muda toda vez que um cliente entra ou sai, e o eval passa a medir os dados em vez do agente. É como tentar pesar alguma coisa numa balança cujo prato não para de se mexer. A solução que usei foi uma base sintética e fixa, que mora junto com o código do eval e devolve sempre o mesmo resultado para a mesma *query*.

### O corretor também entra na nota

A terceira pergunta é quem corrige, e há três opções.

**A primeira é o código**: uma regra que compara o número com o esperado, confere se a resposta tem um formato ou se citou um prazo. É barato, rápido e dá sempre a mesma nota para a mesma resposta. Serve quando o acerto é verificável e falha quando a resposta certa vem num formato que você não previu.

**A segunda é uma pessoa**, um especialista que lê as respostas e dá nota. É o avaliador que entende o que é aberto, como o tom de uma conversa de prospecção, e é também o mais lento e o mais caro. O problema maior é a repetição: se você mudar o *harness* amanhã, vai ter que gerar tudo de novo e pedir uma nova rodada de correção, e uma correção humana refeita a cada mudança é difícil de repetir nas mesmas condições.

**A terceira é um juiz agêntico**, outro modelo que recebe a resposta e o critério e dá o veredito. Ele resolve a lentidão, mas custa, e levanta uma pergunta que não tem resposta simples: o que garante que o juiz é bom? Um estudo de 2024 mostrou que modelos como o GPT-4 reconhecem o próprio texto e tendem a favorecê-lo. Por isso, quando monto um juiz, prefiro um modelo de outro provedor, a empresa que oferece o modelo, diferente do que gerou a resposta. E, na minha experiência, o juiz de IA ainda precisa ter a nota conferida contra a de uma pessoa antes de ganhar confiança.

O avaliador humano tem um risco próprio, que chamo de juiz viciado. Imagine que, no agente de prospecção, um único vendedor experiente dá nota a todas as conversas. As notas dele vão misturar o que é erro de verdade com o que é preferência pessoal, e uma conversa aceitável vai ser reprovada por não ser do jeito que ele faria. Se depois você montar um juiz de IA com as notas desse vendedor como exemplo, o gosto dele vira o critério do agente. O que fazer: separar com o avaliador o que é preferência do que é absurdo, transformar o absurdo em critério escrito e, quando der, juntar mais de um avaliador.

A escolha entre os três é de custo, tempo e repetição. Use código para tudo o que dá para conferir com código, e guarde a pessoa e o juiz de IA para o que não dá.

### Duas de três é aprovado? Você decide

A quarta pergunta é quantas vezes cada cenário roda e o que conta como passar. Como o agente não responde igual, um cenário roda várias vezes; no agente de *query*, são três rodadas por cenário. A partir daí há duas leituras. Na primeira, o cenário passa se o agente acertar pelo menos uma vez, o que serve para um assistente que sugere várias opções e deixa a pessoa escolher. Na segunda, o cenário passa só se o agente acertar todas as vezes, o que serve para quem não pode errar. Quanto mais rodadas, mais fácil acertar pelo menos uma vez e mais difícil acertar todas; em [Seu prompt passou no teste do olhômetro](https://vbfelix.github.io/posts/0037-seu-prompt-passou-no-teste-do-olhometro/) está a conta. No agente de *query*, a meta é acerto em todas as rodadas de todos os cenários, porque um número errado entregue com confiança é pior do que nenhum número. Em outro projeto, duas de três pode bastar, e essa é uma decisão de cada projeto.

A qualidade vem primeiro, mas não é o único número. Medi também tempo de resposta e consumo de *tokens*, as unidades de texto que o provedor cobra, e eles servem para desempatar. Um detalhe: mais *tokens* não significa mais custo, porque o preço por *token* varia muito entre modelos, e um modelo pequeno que gasta mais pode sair mais barato do que um grande que gasta menos. A tolerância a risco também decide. No agente de *query*, fiquei com o modelo de maior porte, mesmo com os menores tendo bons resultados, porque não queria correr o risco de entregar um dado errado. Num agente que faz uma tarefa simples, o risco pode valer a economia.

E a decisão final pode contrariar a nota. No fim, um modelo de um provedor tirou 100%, um de outro provedor tirou 97%, e escolhemos o de 97%, abaixo da própria meta. O agente atende um time não-técnico, e o modelo de nota menor explicava o caminho da resposta numa linguagem muito mais clara para quem não é técnico. O eval mediu o acerto; a usabilidade eu medi lendo as conversas, e a nota entrou na conta sem decidir sozinha.

### Cinco jeitos de o seu eval mentir

A quinta pergunta é onde o eval está enganando você, e ela vale ser feita antes de confiar em qualquer nota. Juntei os cinco jeitos que encontrei, cada um com o que fazer:

 - **Prova fácil**: todos os modelos tiram 100% e a nota não distingue ninguém. Inclua cenários difíceis até alguém reprovar;
 - **Prova curta**: com três cenários, um cenário errado derruba a nota em 33 pontos, e a variação é sorte. Aumente a amostra; o guia da Anthropic sugere começar com 20 a 50 cenários tirados de falhas reais;
 - **Régua que reprova o certo**: o critério de acerto marca como erro uma resposta correta. Leia as falhas antes de culpar o agente;
 - **Juiz viciado**: o avaliador único transforma a preferência dele em critério. Separe preferência de absurdo e junte avaliadores;
 - **Prova decorada (“overfitting”)**: o agente foi ajustado tanto para os seus cenários que vai mal em qualquer pergunta nova. Guarde cenários que nunca serviram para ajustar o agente.

A régua que reprova o certo apareceu duas vezes no agente de *query*. Um modelo trocou valores vazios por “não informado”, e esses registros, que antes ficavam de fora, viraram uma linha a mais no total mensal, e o eval, que esperava um número exato de linhas, marcou como erro uma resposta conceitualmente correta. Outro modelo, ao receber a pergunta sobre clientes ativos, devolveu o total separado por produto, e a soma; o eval esperava um número só e reprovou uma resposta que não estava errada.

A prova decorada tem nome na estatística: *overfitting*, o ajuste tão grande a um conjunto de exemplos que o modelo passa a falhar em exemplos novos. Pense em dois alunos. Um viu a prova antes, decorou as respostas e tirou 100; o outro estudou e tirou 80. O professor descobre e aplica uma prova nova. O que estudou tira algo perto de 80, e o que decorou despenca. Um agente com 100% na sua prova pode ser o aluno que decorou, e você só descobre com perguntas que ele nunca viu.

### Rode de novo, e desconfie primeiro do *harness*

A sexta pergunta é quando rodar o eval de novo, e a resposta é: sempre que algo mudar. Mudou o *harness*, rode. Trocou o modelo, rode. O provedor lançou uma versão nova ou mudou uma configuração, como o tanto de texto que o modelo lê de uma vez, rode também, porque você não sabe se a mudança é melhor ou pior para a sua tarefa. Modelo novo não quer dizer modelo melhor no seu caso: no agente de *query*, o modelo mais poderoso de um provedor não foi o que mais acertou.

Rodar de novo é também o que faz o diagnóstico funcionar. Quando o modelo menor caiu para 9% nas perguntas complexas, fui ler onde ele errava. Os documentos de instrução do agente não explicavam várias regras do negócio, e dois deles tratavam do mesmo assunto com uma leve contradição; um modelo seguia um documento, o outro seguia o outro, e os dois estavam errando por culpa do contexto que eu tinha dado. Corrigi o *harness*, reorganizei os documentos, tirei as ambiguidades e rodei de novo. O mesmo modelo menor está hoje em 99%. Quando um agente erra uma tarefa que qualquer modelo atual deveria saber fazer, a culpa provável é do *harness*, e não do modelo.

Por fim, o eval não fica pronto. Depois que o agente foi para o uso real, as perguntas das pessoas passaram a alimentar a prova: o agente errou uma pergunta, ela vira cenário; apareceu um assunto que ninguém tinha previsto, ele vira cenário. Algumas correções nem vão para o eval, e sim para os documentos do agente, como um termo que as pessoas usam e que não existe com aquele nome no banco. A prova do agente de *query* teve várias versões no primeiro mês de uso, e algumas das perguntas fáceis do começo devem sair, porque já não distinguem nada.

### O que você chama de acerto vira o seu agente

Antes de medir o agente, decida o que é acertar, porque essa decisão vai moldar o cenário, o avaliador, a nota e, no fim, o próprio agente, que você ajusta pelo que a prova cobra. Não existe resposta de fórmula para isso: há o teste, a leitura das falhas e o ajuste, e o primeiro eval vai mentir em algum dos cinco jeitos. O trabalho é descobrir em qual, e a nota de 100% é o melhor lugar para começar a procurar.

As seis perguntas do método, na ordem em que aparecem no projeto:

1. **O que conta como acerto?** Resultado verificável ou aberto, e se você mede a resposta ou o caminho;
2. **Que cenários entram na prova?** Fáceis, difíceis, o que o agente não deve fazer, as armadilhas de cada um e dados que não mudam;
3. **Quem corrige?** Código, pessoa ou juiz agêntico, pelo custo, pelo tempo e pela repetição;
4. **Quantas vezes rodar e o que conta como passar?** Acertar pelo menos uma vez ou todas as vezes, com custo e tempo para desempatar;
5. **Onde o eval está mentindo?** Prova fácil, prova curta, régua que reprova o certo, juiz viciado e prova decorada;
6. **Quando rodar de novo?** A cada mudança no agente, no modelo ou no provedor, e a cada pergunta nova que o uso real mostra.

### Referências

 - Grace, M., Hadfield, J., Olivares, R. e De Jonghe, J. (2026). Demystifying evals for AI agents. *Anthropic*, 9 jan. 2026. [anthropic.com](https://www.anthropic.com/research/demystifying-evals-for-ai-agents);
 - Panickssery, A., Bowman, S. R. e Feng, S. (2024). LLM Evaluators Recognize and Favor Their Own Generations. *arXiv*. [arxiv.org](https://arxiv.org/abs/2404.13076).
