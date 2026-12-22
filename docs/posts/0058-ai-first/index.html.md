# Ser AI first não significa delegar tudo a ela

Fonte: https://vbfelix.github.io/posts/0058-ai-first/index.html

### Cinquenta e seis *bugs* e nenhuma tela aberta

Achei 56 *bugs* num sistema cujo código eu nunca tinha lido, em cerca de duas horas, e não abri uma tela sequer. Depois, um desenvolvedor me perguntou como eu tinha reproduzido os erros na tela. Respondi que não tinha reproduzido nenhum. Eu tinha pedido à IA que procurasse dados estranhos na base inteira, que investigasse o código-fonte que gerava cada um deles e que contasse quantas vezes cada *bug* aparecia na base. O pessoal do time de desenvolvimento disse que nunca tinha pensado em achar *bug* por esse lado.

Nada do que eu fiz ali foi sofisticado, e eu não escrevi uma linha de código. Até aquele dia, o meu time, de dados, encontrava os problemas nos dados um por um, olhando registro a registro, e eu fiz a mesma pergunta de outro jeito: pedi a varredura de tudo, cruzada com o histórico do código. **Dos mais de 70 pontos de atenção que a varredura levantou, 56 eram *bugs* do sistema**, e no método que a gente usava eu levaria, na minha estimativa, dias ou semanas de mapeamento sem a certeza de chegar a esse número. O que nos limitava era o lugar em que o trabalho começava.

### O Google que conversa

"IA serve para tirar dúvida." É assim que muita gente ainda descreve o uso que faz dela, e no começo era assim que quase todo mundo usava. Quando o ChatGPT surgiu, o chat era um Google que conversava: você digitava a pergunta que antes ia para a busca e recebia a resposta em prosa, mais bem escrita. O ganho era o de uma busca conversacional, e o trabalho em volta continuava do mesmo jeito.

Ali por meados de 2023, eu assumi um projeto que já estava em andamento e entrei num grupo de WhatsApp com meses de conversa entre o fornecedor e o cliente. Em vez de ler tudo, copiei as mensagens, colei no chat e pedi que a IA me dissesse o que tinha acontecido e quem era quem. Para os meus colegas, aquilo foi disruptivo. Hoje ninguém se impressionaria, e é isso que me interessa: a ferramenta daquele dia já tinha potencial; faltava alguém pedir.

Chamo de criatividade essa percepção: a de que a ferramenta permite trabalhar de outro jeito, seguida da decisão de mudar o jeito em vez de encaixá-la no trabalho de sempre, mesmo quando o resultado não tem nada de inédito. É a diferença entre usar a IA para executar uma tarefa e usá-la como parte do novo processo de fazer o trabalho.

Essa prática é o *AI first*: ao pé da letra, começar pela IA. Antes da reunião, para chegar com o assunto mapeado, antes de chamar um colega, para descobrir se a pergunta precisa mesmo dele, e antes de rascunhar, de trocar uma ideia ou de investigar um problema. E, por incrível que pareça, vejo pouca gente fazendo isso, porque é novo.

### Reproduza na tela, depois a gente conversa

Começar pela IA parece fácil de decidir e é difícil de praticar, porque o trabalho já tem um jeito de começar e esse jeito não foi desenhado para ela. No episódio dos 56 *bugs*, quatro coisas empurravam o trabalho para o caminho antigo:

 - o hábito, porque a primeira reação diante de um problema é abrir a ferramenta de sempre ou chamar quem conhece o sistema;
 - o ritual herdado, como o de que *bug* só existe depois de reproduzido na tela, que faz sentido para quem testa a interface e nenhum para quem parte do dado;
 - o trabalho individual, em que cada pessoa acha o problema que o olho dela alcança, e o que ninguém olhou não aparece;
 - a falta de domínio do sistema, que antes travava qualquer investigação de quem não era do time que o mantinha.

Nenhuma delas pede técnica nova para cair. E o ganho que se perde por não começar pela IA pode ser medido, pelo menos no tipo de tarefa em que a IA vai bem.

### Quatro pedidos e nenhuma linha de código minha

Fiz quatro pedidos, cada um apoiado no resultado do anterior:

 - varrer todos os dados atrás de divergência de valor, como *outlier* (o valor fora do padrão do resto), campo nulo onde não poderia haver nulo e valor que mudou com o tempo quando não deveria mudar;
 - cruzar os campos divergentes com o histórico de alteração do código-fonte, o registro de cada mudança feita no código, e com as regras que geram aqueles dados, atrás de regra incoerente ou ausente;
 - reportar cada *bug* num padrão curto e prático, com uma *skill*;
 - classificar a complexidade de cada correção e, nos casos fáceis, trazer a proposta de correção pronta para o desenvolvedor.

O meu time pescava de anzol: um peixe por vez, cada um fisgado por quem estava com a vara na mão. A varredura é a rede de arrasto, que traz o cardume inteiro e, junto, tudo o que não é peixe.

Nenhum dos quatro pedidos exigia que eu soubesse ler aquele código, e eu não sabia. O sistema era dividido em vários serviços, em tecnologias que eu nunca tinha usado, e a IA o percorreu por mim. É o lado da IA de que menos se fala: ela te dá acesso a um mundo que você não domina, com um arsenal de habilidades que você não tem. O que ela não me deu foram a sequência e os critérios. Varrer tudo em vez de olhar um caso, cruzar com o histórico do código em vez de só com a regra atual e pedir a complexidade junto com o *bug* foram escolhas minhas, feitas sem conhecer o sistema.

### Assinatura em branco

Mas um cuidado: o limiar do *AI first* é o *AI blind*, fazer tudo com a IA sem revisar nem criticar o que ela devolve.

No próprio episódio havia dois caminhos para ele. O primeiro era repassar a lista sem ler. Nem todos os pontos da varredura eram *bugs*, e alguém teve de separar uma coisa da outra antes de mandar a lista adiante. Quem pula essa leitura entrega a lista inteira ao time de desenvolvimento como verdade, e o time passa a desmentir a IA em vez de corrigir o sistema. O segundo era deixar a IA corrigir os *bugs*, e esse eu não segui. Ela já trazia a correção dos casos fáceis, mas o time de desenvolvimento ainda não tinha uma estrutura em que a correção feita por IA passasse por revisão e por testes. Corrigir sem essa estrutura seria assumir um risco.

Já chamei de assinatura em branco o hábito de entregar o que a IA escreveu sem ler: quem repassa o que não leu não acelerou o trabalho, entregou junto a responsabilidade por ele. Aqui quem paga é o time que recebe a lista.

A objeção que eu mesmo faria a este texto é esta: "Se a IA varre os dados, lê o código e ainda propõe a correção, o que resta para mim?" A parte verdadeira é dura: se a IA faz tudo e você não tem impacto nenhum no resultado, você deixa de ser necessário.

### Comece pela IA, assine por último

Ser *AI first* não significa delegar tudo à IA: significa que a primeira pergunta do trabalho vai para ela, e que a última decisão continua sendo sua. Na próxima tarefa que você faria um a um, pergunte e discuta primeiro com a IA, aprimore e, aí sim, mande ela executar.
