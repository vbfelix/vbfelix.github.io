# Se a IA já escreve o código, para que serve o engenheiro?

Fonte: https://vbfelix.github.io/posts/0059-engenheiro-de-ia/index.html

### O código ficou barato. A confiança, não

Para que o código que a IA escreve seja confiável. Escrevo este blog com um sistema de agentes que eu mesmo montei, e a parte menos minha dele é o modelo, o mesmo que qualquer pessoa assina por uma mensalidade. Em volta dele há 22 *skills*, instruções salvas que o agente segue num padrão; sete agentes revisores com papéis que não se sobrepõem; *hooks* que recusam a edição de arquivo fora da regra; um portão de verificação antes de cada *commit*, o registro de uma versão no repositório; e uma base de conhecimento com cerca de 4.200 páginas, que o agente consulta antes de afirmar qualquer coisa. Este texto, por exemplo, só pôde ser escrito depois que eu aprovei um plano dele. **O modelo pesa, mas quem pega o erro que qualquer modelo comete é o sistema em volta dele: sem ele, um texto que inventa fonte, repete post antigo ou afirma o que ninguém conferiu passaria direto.**

A execução já mudou de dono, e eu escrevi sobre isso nos últimos meses. Em [O que o gestor que eu sou traria ao meu eu executor?](https://vbfelix.github.io/posts/0053-gestor-e-high-ic-na-era-da-ia/), falei da escolha que sobra quando a IA executa; em [Seus 90% caíram para zero](https://vbfelix.github.io/posts/0056-novo-profissional-na-era-da-ia/), da experiência de ofício que perdeu valor; e em [Ser AI first não significa delegar tudo a ela](https://vbfelix.github.io/posts/0058-ai-first/), de começar pela IA sem entregar a ela a responsabilidade. Os três textos falam de quem usa a IA. Este fala de quem constrói o lugar em que ela trabalha.

E o desenvolvedor, morreu? Na minha visão, não: ele mudou de papel. Se eu vou delegar à IA e confiar no que ela entrega, alguém precisa construir em volta dela um ecossistema que a torne confiável, por mais tecnologia que os provedores lancem a cada mês. Essa pessoa é o engenheiro de IA, e o trabalho dele é mais engenharia, não menos.

### Mais um nome bonito do LinkedIn?

Duas frases circulam sobre esse profissional, e elas parecem opostas. "A IA vai substituir o programador" é a primeira. "Engenheiro de IA é só um nome novo para quem escreve *prompt*" é a segunda. As duas supõem a mesma coisa, que o trabalho técnico era digitar código: a primeira conclui que, se a máquina digita, o trabalho acabou; a segunda, que o cargo novo é raso, porque digitar um pedido em linguagem natural é mais fácil do que digitar código.

O nome tem história. Em junho de 2023, um texto de uma newsletter de engenharia propôs o engenheiro de IA como uma nova subdisciplina da engenharia de *software*, como antes tinham surgido o engenheiro de confiabilidade (SRE), o DevOps e o engenheiro de dados. A linha que separava o engenheiro de IA do engenheiro de *machine learning* era a API, ainda que a linha fosse tênue: quem treina modelos é pesquisador ou engenheiro de *machine learning*; quem constrói produto sobre modelos prontos, chamando-os por API, é engenheiro de IA. O mesmo texto previu que esse seria o cargo de engenharia mais demandado da década, e já recusava a ideia de que o papel fosse só *prompt*.

De 2023 para cá, o objeto do trabalho mudou. O engenheiro de IA daquele texto construía uma aplicação em volta de um modelo; o de 2026 constrói o ambiente em que agentes escrevem, revisam e entregam trabalho. Os engenheiros de IA de uma empresa de *software* pararam de escrever código, atribuem trabalho aos agentes, esperam, revisam, sugerem melhorias e respondem pela qualidade, e a responsabilidade não passa para o agente que fez o primeiro rascunho.

### Rápido, confiante e às vezes errado

Confiar na IA vira um problema de engenharia por quatro restrições que nenhum lançamento de modelo resolve sozinho:

 - o modelo não sabe nada do seu sistema além do que você entrega a ele;
 - a saída varia de uma execução para outra, e o teste que espera sempre a mesma resposta não serve, como contei em [Antes de medir o agente, decida o que é acertar](https://vbfelix.github.io/posts/0057-metodologia-de-evals/);
 - o agente entrega trabalho errado com a mesma confiança do certo;
 - o que funciona muda a cada lançamento, então não há senioridade acumulada para copiar.

Pense numa cozinha profissional com um cozinheiro excelente que chega todo dia sem lembrar de nada do dia anterior. Ele cozinha bem qualquer prato que você pedir, mas não sabe o cardápio da casa, não sabe que a mesa 4 tem alergia a camarão e não prova o prato antes de mandar para o salão. O trabalho do engenheiro de IA é a *mise en place* e a prova: deixar a bancada pronta antes de ele chegar, com a receita certa e os ingredientes separados, e provar o prato antes que ele saia da cozinha.

### O modelo vem pronto. O resto é com você

São seis as habilidades que eu espero desse profissional, e cada uma resolve uma parte do problema da confiança. As cinco primeiras estão na ordem em que aparecem numa tarefa, do pedido à prova, e a sexta sustenta as outras.

#### Antes do código, o porquê

*Spec-driven development*, o desenvolvimento guiado por especificação, é definir o que se quer construir e por quê, e só então transformar essa especificação em plano, tarefas e código. O agente que recebe um pedido vago preenche a lacuna com o que é provável, e o provável raramente é o que você queria. No sistema com que escrevo, a especificação é o plano, com tese, recorte, público e o que o texto não pode afirmar. O risco que eu vejo é a especificação crescer até virar burocracia, escrita para compensar o agente que não tem contexto. Por isso ela anda junto com a próxima habilidade.

#### Contexto demais também atrapalha

*Context engineering*, a engenharia de contexto, é escolher o que o agente recebe a cada passo: instruções do projeto, *skills*, memória, ferramentas e referências. A *context window*, o espaço que o modelo lê de uma vez, é finita, e cada coisa a mais compete com o que importa; a recomendação de quem faz os modelos é procurar o menor conjunto de informação que maximize a chance do resultado certo.

A minha base de conhecimento é consultada em três níveis, do mais barato ao mais caro: primeiro a busca devolve o trecho, depois o resumo da página, e só então a seção inteira. Escrevi sobre esse lado em [Seu agente talvez não precise de mais um prompt](https://vbfelix.github.io/posts/0032-glossario-para-repositorios-de-agentes-de-ia/) e em [Como criar um segundo cérebro](https://vbfelix.github.io/posts/0047-llm-wiki/).

#### A regra que o agente não consegue ignorar

*Harness engineering* é construir tudo o que não é o modelo: o laço de execução, as ferramentas, os limites que o agente não pode ultrapassar e o que acontece quando algo dá errado. A fórmula mais curta é "agente é modelo mais *harness*". A palavra é a do arreio do cavalo, e já a usei como lição de gestão no [post sobre o gestor e o executor](https://vbfelix.github.io/posts/0053-gestor-e-high-ic-na-era-da-ia/): não culpe o cavalo, melhore o *harness*.

No meu sistema, um *hook* impede o agente de editar um arquivo que é gerado por *script*, porque a edição seria apagada na próxima geração e ninguém perceberia. O agente não decide se respeita a regra: o *harness* não deixa.

#### Mais agentes, conta maior

*Agent orchestration*, a orquestração de agentes, é decidir quando dividir o trabalho entre vários agentes, com papéis separados, e como eles passam informação de um para o outro. Dividir tem custo: no relato de 2025 de um fabricante de modelos, um agente gasta cerca de quatro vezes os *tokens*, os pedaços de texto pelos quais o uso do modelo é cobrado, de uma conversa comum, e um sistema com vários agentes, cerca de quinze vezes. Por isso o arranjo só compensa quando o valor da tarefa paga a conta, como discuti em [Agent swarm: mais agentes fazem melhor que um?](https://vbfelix.github.io/posts/0041-agent-swarm/). Num blog, quatro dos meus revisores leem cada texto, em rodadas de no máximo dois, e cada um lê uma coisa só: um lê a voz, outro confere as fontes, outro ataca o argumento, e outro lê o texto sem nenhum contexto para dizer se ele se explica sozinho.

#### Cem por cento numa prova fácil

Verificação confere se o sistema faz o que a especificação diz; validação confere se ele resolve o problema certo.

Com agentes, as duas mudam de lugar, porque quase ninguém consegue ler cada linha que eles escrevem, e a resposta é trocar a leitura por evidência executável: testes que rodam para o que é determinístico e *evals*, as avaliações que dão nota à resposta, para o que não é.

Um *eval* é um conjunto de casos que roda várias vezes contra o agente, com o critério de acerto definido antes, e devolve uma porcentagem de acerto em vez de um passou ou falhou. A própria prova também precisa ser verificada.

No primeiro *eval* que montei, para um agente que transforma perguntas em *SQL*, os quatro modelos que testei tiraram 100%, porque as perguntas eram fáceis demais; quando entraram perguntas complexas, o modelo menor acertou só 9% delas. Quem desenha o *eval* decide o que conta como acerto, e uma prova que não reprova ninguém não diz nada sobre o agente.

Do meu lado, o portão roda antes de cada *commit*, e os revisores não editam arquivo nenhum: apontam, e eu decido.

#### A velharia que decide a segunda mudança

Arquitetura de *software* fecha a lista e é a mais antiga das seis, e as outras cinco dependem dela, porque todas são decisões sobre um componente novo, que não é determinístico. Acoplamento, fronteira entre partes, contrato entre elas e custo de cada decisão continuam dizendo se o sistema aguenta a segunda mudança. O agente escreve um serviço inteiro numa tarde, e é justamente por isso que a decisão de onde ele começa e termina pesa mais do que antes.

Nenhuma das seis é escrever *prompt*. Especificação para agente, contexto, *harness* e orquestração são novas o bastante para que ninguém tenha muitos anos nelas, e a verificação é antiga, mas mudou de forma quando o código deixou de ser lido linha a linha.

### Cinco anos de experiência numa coisa de três

"Os provedores estão embutindo tudo isso no produto. O próximo modelo lê o contexto sozinho, o agente já vem com *harness*, com subagentes e com testes, e daqui a um ano esse engenheiro vira *commodity* também."

A parte verdadeira da objeção é grande: muito do que hoje é artesanal vai virar recurso de prateleira, e boa parte já virou. Onde a objeção falha é no que o provedor não tem como entregar. Ele entrega o *harness* genérico, mas não o contexto da sua empresa, a especificação do seu produto nem o critério do que é certo no seu domínio. Quem decide o que o agente precisa saber, o que ele pode fazer e como provar que acertou continua sendo quem conhece o sistema, e uma ferramenta melhor torna essa pessoa mais produtiva.

O mesmo raciocínio responde à pergunta sobre quem pode virar esse profissional. Arquitetura e verificação já eram o ofício de quem vem de área técnica, do desenvolvedor ao engenheiro de dados. No resto, quase todos começam perto do zero, porque ninguém tem cinco anos de experiência numa disciplina, a engenharia de IA, que tem pouco mais de três. É ruim para quem mede senioridade pelo calendário, como discuti em [Tempo de casa não é senioridade](https://vbfelix.github.io/posts/0046-senioridade/), e bom para quem aprende rápido. Já se exige muito desse profissional, e acredito que muita gente que vem de área técnica pode chegar lá.

### Pare de digitar, comece a merecer confiança

A IA já escreve o código, e o engenheiro serve para que esse código mereça confiança. Hoje você consegue confiar de olhos fechados na IA que usa? Se não, provavelmente a falha está no ecossistema em torno dela.

### Referências

 - Bonefeste, A. (2026). What AI engineers do in the age of agentic code. *Amplitude Blog*, 1 out. 2026. [amplitude.com](https://amplitude.com/blog/what-ai-engineers-do);
 - Hadfield, J., Zhang, B., Lien, K., Scholz, F., Fox, J. e Ford, D. (2025). How we built our multi-agent research system. *Anthropic Engineering*, 13 jun. 2025. [anthropic.com](https://www.anthropic.com/engineering/multi-agent-research-system);
 - Rajasekaran, P., Dixon, E., Ryan, C. e Hadfield, J. (2025). Effective context engineering for AI agents. *Anthropic Engineering*, 29 set. 2025. [anthropic.com](https://www.anthropic.com/engineering/effective-context-engineering-for-ai-agents);
 - Trivedy, V. (2026). The Anatomy of an Agent Harness. *LangChain Blog*, 10 mar. 2026. [langchain.com](https://www.langchain.com/blog/the-anatomy-of-an-agent-harness);
 - Wang, S. (2023). The Rise of the AI Engineer. *Latent Space*, 30 jun. 2023. [latent.space](https://latent.space/p/ai-engineer).
