# Demonstração do Kanban

Neste exemplo, os testes em dispositivos móveis (tarefa 8) dependem da página
inicial (4) e do formulário de contacto (5). A publicação (9) depende dos testes.

## Operações no terminal

Na raiz do projeto, executar `runghc -isrc app/Main.hs`. Introduzir cada valor
da tabela seguido de Enter. Usar um nome de ficheiro livre para a gravação.

| Ação | Entradas pela ordem indicada | Resultado esperado |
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

## Verificação

A opção 18 calcula o plano sem alterar o quadro. Em cada passo, `orderTasks`
separa as tarefas livres, retira os respetivos IDs das dependências pendentes
e repete a operação. Se sobram tarefas e nenhuma está livre, existe um ciclo.

A lista de dependências transitivas contém cada ID uma vez. A árvore mostra
todos os caminhos até uma dependência. Por isso, a tarefa 4 aparece em dois
ramos sem que exista um ciclo.

Os testes de [domínio e ficheiros](../test/Spec.hs) verificam as mudanças de
estado, a deteção de ciclos e a recuperação dos dados. Os testes de
[apresentação](../test/ReportsSpec.hs) verificam as listagens e as estatísticas.

```sh
cabal test all --test-show-details=direct
```
