# Lite XL: todos os atalhos

Lista extraída do `keymap` do Lite XL 2.1 em execução, com a configuração deste
repositório e todos os plugins carregados. Ficam de fora
só as teclas básicas de movimento (setas, `Home`/`End`, `PageUp`/`PageDown`
sozinhas ou com `Shift`, `Backspace`, `Delete`) e os cliques do mouse, exceto
os da última tabela. Os marcados com **\*** foram adicionados por esta
configuração (`.config/lite-xl/init.lua` e `plugins/claude.lua`); os outros são
padrão do Lite XL e dos plugins dele.

## Claude **\***

| Atalho | Comando |
|---|---|
| `Ctrl+Alt+A` | `claude:ask`: pergunta livre |
| `Ctrl+Alt+X` | `claude:explain`: explica o código |
| `Ctrl+Alt+V` | `claude:review`: revisa o código |
| `Ctrl+Alt+E` | `claude:edit`: reescreve seguindo uma instrução |
| `Ctrl+Alt+C` | `claude:cancel`: interrompe a resposta |

## LSP: Python, Bash e Markdown

| Atalho | Comando |
|---|---|
| `Ctrl+Space` | Autocompletar |
| `Ctrl+Shift+Space` | Assinatura da função |
| `Alt+A` / `Alt+Shift+A` | Documentação do símbolo (popup / aba) |
| `Alt+D` / `Alt+Shift+D` | Ir para a definição / implementação |
| `Alt+F` | Referências |
| `Alt+R` | Renomear o símbolo |
| `Alt+S` / `Alt+Shift+S` | Símbolos do arquivo / do projeto |
| `Alt+C` | Hierarquia de chamadas |
| `Alt+Shift+F` | Formatar o documento |
| `Alt+E` / `Ctrl+Alt+Shift+E` **\*** | Erros do arquivo / de todos os arquivos |
| `Alt+Shift+E` | Liga/desliga os erros |

## Geral e arquivos

| Atalho | Comando |
|---|---|
| `Ctrl+Shift+P` | Paleta de comandos |
| `Ctrl+P` | Abrir arquivo do projeto (busca fuzzy) |
| `Ctrl+O` | Abrir arquivo |
| `Ctrl+N` | Novo documento |
| `Ctrl+S` / `Ctrl+Shift+S` | Salvar / salvar como |
| `Ctrl+Shift+O` | Abrir pasta como projeto |
| `Ctrl+Shift+C` | Trocar a pasta do projeto |
| `Ctrl+Alt+R` | Reiniciar o editor |
| `F11` / `Alt+Enter` | Tela cheia |
| `Menu` (tecla) | Menu de contexto |

## Edição

| Atalho | Comando |
|---|---|
| `Ctrl+Z` / `Ctrl+Y` | Desfazer / refazer |
| `Ctrl+X` / `Ctrl+C` / `Ctrl+V` | Recortar / copiar / colar |
| `Ctrl+A` | Selecionar tudo |
| `Ctrl+L` | Selecionar a linha |
| `Ctrl+D` | Selecionar a palavra; repetido, adiciona a próxima ocorrência |
| `Ctrl+Shift+L` | Selecionar todas as ocorrências |
| `Ctrl+Shift+↑` / `↓` | Novo cursor na linha de cima / de baixo |
| `Ctrl+Shift+D` | Duplicar linha |
| `Ctrl+Shift+K` | Apagar linha |
| `Ctrl+↑` / `Ctrl+↓` | Mover linha para cima / baixo |
| `Ctrl+J` | Juntar linhas |
| `Ctrl+Enter` / `Ctrl+Shift+Enter` | Nova linha abaixo / acima |
| `Ctrl+/` | Comentar linhas |
| `Ctrl+Shift+/` | Comentário de bloco |
| `Ctrl+Backspace` / `Ctrl+Delete` | Apagar a palavra anterior / seguinte |
| `Ctrl+'` | Transformar o texto em string com aspas (plugin `quote`) |
| `Ctrl+Shift+Q` | Reflow do parágrafo |
| `Ctrl+Shift+;` / `Ctrl+;` | Gravar / executar macro |
| `Tab` / `Shift+Tab` | Indentar / desindentar |

## Navegação

| Atalho | Comando |
|---|---|
| `Ctrl+G` | Ir para a linha |
| `Ctrl+←` / `Ctrl+→` | Palavra anterior / seguinte |
| `Ctrl+[` / `Ctrl+]` | Início / fim do bloco |
| `Ctrl+Home` / `Ctrl+End` | Início / fim do arquivo |
| Os mesmos com `Shift` | Selecionam até esse ponto |

## Busca

| Atalho | Comando |
|---|---|
| `Ctrl+F` / `Ctrl+R` | Buscar / substituir |
| `F3` / `Shift+F3` | Próxima / anterior |
| `Ctrl+F3` / `Ctrl+Shift+F3` | Selecionar a próxima / anterior ocorrência |
| `Ctrl+I` | Alternar maiúsculas/minúsculas |
| `Ctrl+Shift+I` | Alternar regex |
| `Ctrl+Shift+F` | Buscar no projeto |

## Abas e painéis

| Atalho | Comando |
|---|---|
| `Ctrl+W` | Fechar aba |
| `Ctrl+Tab` / `Ctrl+Shift+Tab` | Próxima / aba anterior |
| `Ctrl+PageUp` / `Ctrl+PageDown` | Mover a aba para a esquerda / direita |
| `Alt+1` … `Alt+9` | Ir para a aba N |
| `Alt+Shift+J` / `L` / `I` / `K` | Dividir à esquerda / direita / acima / abaixo |
| `Alt+J` / `L` / `I` / `K` | Focar o painel à esquerda / direita / acima / abaixo |

## Visual

| Atalho | Comando |
|---|---|
| `Ctrl+B` **\*** / `Ctrl+\` | Mostrar/esconder a árvore de arquivos |
| `Alt+Z` **\*** / `F10` | Quebra de linha automática |
| `Ctrl+=` / `Ctrl+-` / `Ctrl+0` | Aumentar / diminuir / resetar o zoom (ou `Ctrl+roda do mouse`) |

## Só em contextos específicos

| Onde | Atalhos |
|---|---|
| **Árvore de arquivos** | `↑`/`↓` navegar, `←`/`→` recolher/expandir, `Enter` abrir, `Delete` apagar, `Ctrl+Enter` nova pasta, `Esc` desmarcar |
| **Resultados da busca no projeto** | `↑`/`↓` navegar, `Enter` abrir, `F5` atualizar, `Home`/`End`/`PageUp`/`PageDown` rolar |
| **Autocompletar** | `Tab` completar, `↑`/`↓` escolher, `Esc` cancelar |
| **Paleta / prompts** | `Tab` completar, `↑`/`↓` escolher, `Enter` confirmar, `Esc` sair |
| **Mouse** | `Ctrl+clique` adiciona cursor, `Shift+clique` seleciona até o ponto, duplo/triplo clique seleciona palavra/linha |
