# Lite XL: teclas de atalho

Atalhos do Lite XL 2.1 com esta configuração. Os marcados com **\*** foram
adicionados aqui (`init.lua` e `plugins/claude.lua`); os outros são padrão.
Qualquer comando também está na paleta, `Ctrl+Shift+P`.

O Lite XL não aceita sequências de teclas (como `Ctrl+K Ctrl+B` do Sublime),
então todo atalho é uma combinação só.

## Claude

Agem no trecho selecionado ou, sem seleção, no arquivo inteiro.

| Atalho | Comando | O que faz |
|---|---|---|
| `Ctrl+Alt+A` **\*** | `claude:ask` | Pergunta livre; resposta no painel *Claude* à direita |
| `Ctrl+Alt+X` **\*** | `claude:explain` | Explica o código |
| `Ctrl+Alt+V` **\*** | `claude:review` | Revisa: bugs e casos de borda, com linhas |
| `Ctrl+Alt+E` **\*** | `claude:edit` | Reescreve seguindo uma instrução, no lugar (`Ctrl+Z` desfaz) |
| `Ctrl+Alt+C` **\*** | `claude:cancel` | Interrompe a resposta em andamento |

## Arquivos e projeto

| Atalho | O que faz |
|---|---|
| `Ctrl+Shift+P` | Paleta de comandos |
| `Ctrl+P` | Abrir arquivo do projeto (busca fuzzy) |
| `Ctrl+O` | Abrir arquivo |
| `Ctrl+N` | Novo arquivo |
| `Ctrl+S` / `Ctrl+Shift+S` | Salvar / salvar como |
| `Ctrl+Shift+O` | Abrir pasta como projeto |
| `Ctrl+B` **\*** / `Ctrl+\` | Mostrar/esconder a árvore de arquivos |
| `Ctrl+Shift+F` | Buscar no projeto |

## Edição

| Atalho | O que faz |
|---|---|
| `Ctrl+D` | Seleciona a palavra; de novo, adiciona a próxima ocorrência (multi-cursor) |
| `Ctrl+Shift+L` | Seleciona todas as ocorrências |
| `Ctrl+Clique` | Adiciona um cursor |
| `Ctrl+Shift+↑` / `↓` | Cursor na linha de cima / de baixo |
| `Ctrl+L` | Seleciona a linha |
| `Ctrl+Shift+D` | Duplica a linha |
| `Ctrl+Shift+K` | Apaga a linha |
| `Ctrl+↑` / `Ctrl+↓` | Move a linha para cima / baixo |
| `Ctrl+J` | Junta linhas |
| `Ctrl+Enter` / `Ctrl+Shift+Enter` | Nova linha abaixo / acima |
| `Ctrl+/` | Comenta/descomenta linhas |
| `Ctrl+Shift+/` | Comentário de bloco |
| `Tab` / `Shift+Tab` | Indenta / desindenta |
| `Ctrl+Z` / `Ctrl+Y` | Desfazer / refazer |
| `Ctrl+Shift+Q` | Reflow do parágrafo no limite de colunas |
| `Ctrl+Shift+;` / `Ctrl+;` | Grava / executa macro |

## Busca e navegação

| Atalho | O que faz |
|---|---|
| `Ctrl+F` / `Ctrl+R` | Buscar / substituir |
| `F3` / `Shift+F3` | Próxima / anterior |
| `Ctrl+I` / `Ctrl+Shift+I` | Alterna maiúsculas/minúsculas / regex na busca |
| `Ctrl+G` | Ir para a linha |
| `Ctrl+[` / `Ctrl+]` | Início / fim do bloco |
| `Ctrl+Home` / `Ctrl+End` | Início / fim do arquivo |

## Abas, painéis e janela

| Atalho | O que faz |
|---|---|
| `Ctrl+Tab` / `Ctrl+Shift+Tab` | Próxima / aba anterior |
| `Alt+1` … `Alt+9` | Vai para a aba N |
| `Ctrl+W` | Fecha a aba |
| `Alt+Shift+J/L/I/K` | Divide à esquerda / direita / acima / abaixo |
| `Alt+J/L/I/K` | Foca o painel à esquerda / direita / acima / abaixo |
| `Alt+Z` **\*** / `F10` | Quebra de linha automática |
| `Ctrl+=` / `Ctrl+-` / `Ctrl+0` | Aumenta / diminui / reseta o zoom |
| `F11` | Tela cheia |
| `Ctrl+Alt+R` | Reinicia o editor (recarrega a configuração) |
