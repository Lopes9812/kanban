# Demonstração do Kanban

## Problema

O site está quase pronto. Já podemos começar os testes em dispositivos móveis?
O quadro responde a partir do estado das tarefas de que os testes dependem.
Permite ainda perceber o que falta para publicar o site e em que ordem se
pode trabalhar.

## Demonstração no terminal

Na raiz do projeto, executar `runghc -isrc app/Main.hs`. Introduzir cada valor
da tabela seguido de Enter. Usar um nome de ficheiro livre para a gravação.

| Ação | Entradas pela ordem indicada | Resultado a mostrar |
| --- | --- | --- |
| Abrir o exemplo | `14`, `data/demo.txt`, `13` | Há 10 tarefas, 3 concluídas, 3 prontas e 4 bloqueadas. A conclusão é de 30%. |
| Explicar as dependências | `12`, `9` | A publicação depende diretamente de 6, 7 e 8. A tarefa 4 surge em dois ramos da árvore e uma só vez na lista transitiva. |
| Ver o plano | `18`, `3` | As primeiras tarefas são 4, 5 e 6. A prioridade alta de 8 não lhe permite ultrapassar 4 e 5. |
| Tentar começar os testes | `4`, `8`, `2` | O programa recusa a mudança para Doing. |
| Concluir a página inicial | `4`, `4`, `3`, depois `9` | A tarefa 8 continua bloqueada porque ainda falta o formulário. |
| Concluir o formulário | `4`, `5`, `3`, depois `10` | A tarefa 8 já aparece nas prontas. |
| Começar os testes | `4`, `8`, `2`, depois `13` | A alteração é aceite. Há 5 tarefas concluídas e a taxa passou para 50%. |
| Guardar e recuperar | `15`, `ensaio.csv`, `20`, `14`, `ensaio.csv`, `6`, `8` | A tarefa 8 regressa em Doing com as dependências 4 e 5. |

Para mostrar um ciclo, editar a tarefa 7 com `5`, `7`. Premir Enter três
vezes para manter título, prioridade e prazo. Introduzir `9` na lista de
dependências. A publicação já depende da tarefa 7, pelo que a nova ligação
criaria o ciclo 7 → 9 → 7. Consultar `6`, `7` e confirmar que a dependência
continua a ser 4.

## Código a mostrar

| Pergunta | Onde mostrar a resposta |
| --- | --- |
| Como se representa uma tarefa? | Em [Model](../src/Model.hs), `Task` é um registo. `Status` tem três alternativas. `Maybe String` permite distinguir uma data de um prazo ausente. |
| Onde se decide se a tarefa 8 pode avançar? | Em [Domain](../src/Domain.hs), `dependenciesDone` usa `all`. Com 4 concluída e 5 pendente, o resultado ainda é falso. Sem dependências, `all` devolve verdadeiro. |
| Como se deteta o ciclo? | Em [Dependencies](../src/Dependencies.hs), `orderTasks` separa as tarefas livres das restantes com `partition`. Retira os IDs livres das listas pendentes e repete. Se sobram tarefas sem nenhuma livre, existe um ciclo. A existência dos IDs é verificada antes. |
| Como se evita perder o quadro quando há um erro? | Em [Parsing](../src/Parsing.hs), `parseBoard` devolve `Either String Board`. Em [Main](../app/Main.hs), o ramo `Left` mostra o erro e mantém os dados anteriores. Só o ramo `Right` aceita o novo quadro. |
| Que código tem efeitos externos? | [Persistence](../src/Persistence.hs) lê e escreve ficheiros. O menu obtém a data e interage com o utilizador. As consultas e [Reports](../src/Reports.hs) recebem dados e devolvem valores puros. |

## Perguntas para a defesa

**Porque se usa uma lista de IDs e também uma árvore?** Os IDs permitem
partilhar tarefas entre vários caminhos. A árvore mostra os caminhos a partir
de uma tarefa. O mesmo ID pode surgir em ramos diferentes sem formar um ciclo.

**Como funciona o fold da árvore?** Em cada nó, `foldTree` aplica a função
recebida à tarefa e aos resultados dos filhos. Para calcular a profundidade,
uma folha vale 1 e cada pai acrescenta 1 à maior profundidade dos filhos.
Para imprimir, o pai acrescenta a sua linha e indenta as dos filhos.

**Qual é a diferença entre Maybe e Either?** Uma pesquisa pode não encontrar
uma tarefa e devolver `Nothing`. Uma edição recusada deve explicar a razão ao
utilizador, por exemplo `Left "Board contains a dependency cycle"`.

**Onde se vê a avaliação preguiçosa?** `nextTaskId` procura em `[1..]` e
para no primeiro ID livre. `renderPlan` usa `take` para limitar as tarefas
apresentadas e `takeWhile` para identificar as que já podem avançar.
A validação do quadro completo continua a ser necessária para excluir ciclos.

**O que fazem as classes de tipos?** `Ord Priority` define a comparação entre
prioridades. `Show Task` apresenta os detalhes de uma tarefa. `ReportGroup`
permite usar a mesma função de apresentação para filtrar por estado e por
prioridade.

**Porque se pode comparar o prazo como texto?** Todos os valores aceites
têm ano, mês e dia de largura fixa, por esta ordem. O programa confirma a
data no calendário antes da comparação. Uma tarefa que vence hoje só estará
atrasada amanhã se ainda estiver em aberto.

**Qual é o custo de usar listas?** Procurar um ID pode exigir percorrer o
quadro. Num quadro pequeno, o algoritmo é fácil de seguir. Numa árvore
com muitos caminhos partilhados, a apresentação pode crescer muito mais
depressa do que o número de tarefas. Por isso, o terminal limita a pré-visualização
da árvore a 200 linhas.

Para terminar, executar `cabal test all --test-show-details=direct` ou os
dois comandos de teste do [README](../README.md). Mostrar um teste da
regra de Doing e a recuperação de um quadro gravado em ficheiro.
