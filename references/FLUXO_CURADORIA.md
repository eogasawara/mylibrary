# Curadoria de referências em dez etapas

O projeto é conciliado fora do Zotero. Os metadados já curados prevalecem sobre a entrada
recebida; resultados corretos do Scopus corrigem somente o conjunto ainda não curado.
Você executa as buscas no Scopus a partir dos roteiros. O Zotero recebe o resultado final.

Os comandos aceitam tanto o número (`01`) quanto o nome completo (`01-preparar`).

| Etapa | Comando | Resultado |
| --- | --- | --- |
| 01 | `01-preparar` | Originais preservados, fotografia da base e referências identificadas |
| 02 | `02-conciliar` | Reutilização da base curada e identificação das pendências |
| 03 | `03-roteiro-doi` | Consultas DOI em lotes e roteiro para buscar/exportar no Scopus |
| 04 | `04-resultados-doi` | Conciliação do primeiro retorno e roteiro de busca por título |
| 05 | `05-resultados-titulo` | Conciliação do segundo retorno; extras ficam separados |
| 06 | `06-revisar` | Fila manual e aplicação das decisões com justificativa |
| 07 | `07-validar` | Conferência e BIB conciliado com chaves temporárias |
| 08 | `08-zotero` | Pacote para organizar/importar somente no final e exportar pelo Zotero |
| 09 | `09-latex` | Mapa das chaves reais, prévia e atualização do artigo com backup |
| 10 | `10-global` | Promoção das referências escolhidas e PDFs aprovados para o acervo |

## Instalação e variáveis

Python 3.11 ou posterior. Não é necessário Node para o fluxo Python nem para executar o
JavaScript dentro do Zotero. O pacote usa a API 1.x do bibtexparser, fixada em 1.4.4 para
reprodutibilidade. O parser é precedido por uma conferência dos blocos e rejeita entradas
truncadas, chaves duplicadas e referências sem título.

```powershell
# Na raiz C:\Git\eogasawara\mylibrary; instalação local, sem mudar o Python global.
python -m venv references/.venv
.\references\.venv\Scripts\python.exe -m pip install -e references

$c = "C:\Git\eogasawara\mylibrary\references\.venv\Scripts\curadoria.exe"
$p = "C:\Users\eduar\OneDrive - cefet-rj.br\paper-dev\2027_01_fuzzy_consensus"
$global = "C:\Users\eduar\OneDrive - cefet-rj.br\references"
```

Nesta máquina o ambiente já foi instalado. Caminhos relativos dos comandos numerados são
resolvidos em relação a `--projeto`. Os caminhos dos utilitários avulsos seguem o diretório atual.

## 01 — Preparar e preservar

Escolha uma fonte que você considera **já curada**. É possível fornecer vários BIBs com
`--base`, incluindo os sete BIBs temáticos. Para considerar também a base curada dos projetos,
use um snapshot das bibliotecas relevantes do Zotero:

```powershell
# Feche o Zotero para ler o SQLite, ou indique um backup consistente dele.
# Biblioteca 1: pessoal; 2: data-analytics-lab nesta instalação. IDs variam entre máquinas.
& $c base-zotero --banco "$env:USERPROFILE\Zotero\zotero.sqlite" `
    --bibliotecas 1 2 --saida "$p\.curadoria\base_zotero.json"

& $c 01 --projeto $p --bib references.bib --main main.tex `
    --base .curadoria/base_zotero.json
```

O snapshot abre o banco somente para leitura e respeita o bloqueio do Zotero. Não copia
arquivos de um banco em uso para contornar o bloqueio e nunca escreve no SQLite do aplicativo.
Os itens ativos das bibliotecas escolhidas são tratados como base curada por decisão do usuário;
não inclua uma biblioteca com importações ainda não conciliadas.

Alternativa com BIBs exportados, sem acessar o banco:

```powershell
& $c 01 --projeto $p --main main.tex --base "$global\Dados.bib" `
    "$global\Aprendizado.bib" "$global\Deteccao.bib" "$global\Visualizacao.bib" `
    "$global\Pesquisa.bib" "$global\Livros.bib" "$global\Outros.bib"
```

Esta etapa preserva o BIB e os TEX do grafo de includes em `.curadoria/00_originais/`.
Cada entrada recebe um ID estável de acompanhamento. Título, DOI e chave podem mudar na
curadoria sem perder a associação com a referência original.

`--main` pode ser omitido se houver `main.tex`. Para curar apenas um BIB sem artigo, a
etapa 01 funciona sem TEX; informe `--main` antes da etapa 09.

## 02 — Reutilizar o que já está curado

```powershell
& $c 02 --projeto $p
& $c status --projeto $p
```

Critérios: DOI normalizado com título/autoria compatíveis; depois título/ano/autores e ISBN.
O ISBN de um volume de anais não identifica sozinho um artigo. Versões, edições e candidatos
conflitantes ficam para revisão.

Quando um snapshot Zotero tem vários registros curados compatíveis para a mesma obra, o
mais antigo pela **data de inclusão do item** prevalece. Não é a data de publicação. A regra
não resolve incompatibilidades de identidade; empates com metadados divergentes continuam
ambíguos. BIBs comuns não carregam essa data e não permitem inferi-la pela chave.

`situacao.csv`, `resumo.json` e `estado.json` mostram o resultado. Esses arquivos são
operacionais, não substituem os BIBs temáticos.

## 03 — Seu primeiro roteiro Scopus

```powershell
& $c 03 --projeto $p --lote 30 --max-caracteres 6000
```

Abra `.curadoria/03_buscas_doi/roteiro.md`. Para cada TXT listado em `lotes.json`, copie a
consulta na busca avançada do Scopus e exporte em **BibTeX**, incluindo título, autores, DOI
e dados de publicação. Salve com o nome indicado, por exemplo `scopus_doi_001.bib`.

Os tamanhos são configuráveis e não representam uma garantia dos limites atuais do Scopus.
DOIs ausentes ou sintaticamente inválidos ficam reservados para a busca por título.

## 04 — Incorporar o retorno por DOI e gerar o segundo roteiro

```powershell
& $c 04 --projeto $p --scopus scopus_doi_001.bib scopus_doi_002.bib
# Se não havia DOI válido ou a busca não trouxe resultados:
# & $c 04 --projeto $p --sem-resultados
```

Resultados corretos atualizam os registros ainda não curados. Referências da base curada
permanecem protegidas. Resultados extras ou não adotados são guardados para inspeção,
sem serem importados no Zotero.

O segundo roteiro fica em `.curadoria/04_buscas_titulo/roteiro.md`. Ele inclui todas as
pendências: também aquelas cujo DOI existia, mas estava errado ou não produziu match.
Você executa essas buscas por título e exporta os resultados.

## 05 — Incorporar o retorno por título

```powershell
& $c 05 --projeto $p --scopus scopus_title_001.bib
# Ou: & $c 05 --projeto $p --sem-resultados
```

Título, ano e autoria compatíveis permitem corrigir o DOI da entrada ainda não curada.
Título apenas parecido não autoriza uma mesclagem. A busca na internet para os casos
restantes continua uma atividade de revisão, não uma raspagem automática implementada aqui.

## 06 — Resolver a fila manual

```powershell
& $c 06 --projeto $p
```

Veja `.curadoria/06_revisao/pendencias.json`, com candidatos e fontes. Copie
`decisoes.modelo.json` para `decisoes.json` e preencha apenas decisões conferidas:

```json
[
  {
    "id": "ID da referência na fila",
    "acao": "adotar",
    "arquivo": "correcoes.bib",
    "chave": "chave_da_entrada_corrigida",
    "nota": "Título, autores e DOI conferidos na página da editora"
  }
]
```

`arquivo` é relativo ao arquivo de decisões. A ação `manter` aprova explicitamente os
metadados de trabalho atuais; exige `nota` e pode incluir `fonte` com o endereço consultado.
O modelo tem notas vazias para impedir aprovação acidental de toda a fila.

```powershell
& $c 06 --projeto $p --decisoes .curadoria/06_revisao/decisoes.json
```

## 07 — Validar antes de sair do trabalho offline

```powershell
& $c 07 --projeto $p
```

Pendências, identidades conflitantes, citações ausentes e BibTeX inválido bloqueiam a
finalização (código de saída 2). Falta de autor ou ano aparece como aviso para conferência,
pois há documentos legítimos sem esses campos. Todos os registros precisam ter uma decisão
de curadoria antes de avançar.

O resultado válido fica em `.curadoria/07_validacao/references.conciliado.bib`. As chaves
`curadoria_0001` etc. são **temporárias**. As chaves definitivas serão exportadas pelo Zotero.

Entradas originais repetidas com metadados finais idênticos podem representar um único item,
preservando todos os aliases originais no mapa final.

## 08 — Só agora colocar no Zotero

```powershell
# Coleção do projeto dentro de papers na biblioteca pessoal desta máquina.
& $c 08 --projeto $p --biblioteca 1 --pai papers
```

A etapa gera `.curadoria/08_zotero/aplicar.js`, `pacote.json` e
`executar_no_zotero.txt`. **Gerar o pacote não significa que ele foi aplicado.**

Com o Zotero aberto, use **Ferramentas → Desenvolvedor → Executar JavaScript**, habilite
o modo assíncrono e cole o conteúdo de `executar_no_zotero.txt`. O comando já usa o formato
nativo do caminho Windows. A integração não depende de uma extensão nem de uma chave de API.

O aplicativo verifica o pacote e a biblioteca, interrompe ambiguidades antes de criar itens,
reutiliza os existentes compatíveis, importa somente os novos e associa-os à coleção.
Metadados de itens existentes não são sobrescritos. Importações e associações são registradas
a cada operação, permitindo retomada sem repetir importações confirmadas.

Outra edição/versão existente bloqueia por padrão. `--permitir-versoes` prepara um pacote
que pode criar um item separado; ele não executa merge nem substitui a versão anterior.
Bibliotecas pessoal e de grupos são distintas: a reutilização direta acontece dentro da
biblioteca de destino. A cópia de uma obra curada para outra biblioteca pode criar um item nela.

No final, o próprio Zotero exporta `references.zotero.bib` pelo tradutor BibTeX instalado.
O ID padrão é o do tradutor `BibTeX.js` já usado nesta biblioteca; `--tradutor` permite outro.
São essas chaves exportadas que serão aplicadas ao artigo. O resultado real fica em
`resultado.json`. Esta integração foi validada por simulação de API; sua execução real
depende do Zotero e do tradutor instalados e deve ser conferida nesse arquivo.

Se o arquivo personalizado estiver correto, mas a importação direta ainda apresentar o
comportamento anterior — por exemplo, `Cited by` aparecendo como nota filha em vez de
`rights` — siga o [procedimento de recarga e conferência dos translators](ZOTERO_TRANSLATORS.md).

O pacote não importa PDFs/anexos novos automaticamente. Anexos dos itens reutilizados
permanecem no Zotero. Se você alterar a curadoria depois de gerar o pacote, ele é bloqueado
e precisa ser gerado novamente.

## 09 — Atualizar as citações de forma controlada

```powershell
& $c 09 --projeto $p
# Examine .curadoria/09_latex/alteracoes.diff e mapa_chaves.json.
& $c 09 --projeto $p --apply
```

Por padrão usa a exportação real da etapa 08. Para uma exportação feita manualmente,
informe `--exportacao references.exportado.bib`. Um único comando atende artigo de um TEX
ou com vários includes.

Somente chaves dentro dos comandos de citação reconhecidos são substituídas, em uma única
passagem: não há troca de substrings, regex aplicada às chaves nem substituições em cascata.
Comentários, verbatim e texto normal são preservados. São resolvidos `input`, `include`,
`import`, `subimport` e `subfile` com argumentos literais. Macros dinâmicas, ciclos,
includes ausentes/fora do projeto e comandos de citação não reconhecidos exigem revisão.

`input/include` usam o diretório de compilação do arquivo principal; `import/subimport`
ajustam a base. Projetos com regras próprias de busca de arquivos devem ser conferidos antes.

A prévia contém hashes de entradas e saídas. `--apply` aplica esse plano já preparado:
se o artigo, o estado, a exportação ou uma prévia mudou, a escrita é recusada. O BIB do projeto
também é atualizado com os registros exportados selecionados. Há backup das alterações e
reversão das escritas desta operação se uma gravação falhar. Nenhuma compilação LaTeX é
executada automaticamente.

## 10 — Promover só o que merece reúso

```powershell
& $c 10 --projeto $p
```

Edite uma cópia de `.curadoria/10_global/selecoes.modelo.json`, por exemplo:

```json
[
  {
    "id": "ID da referência",
    "promover": true,
    "categoria": "Deteccao",
    "pdf": "references/Artigo.pdf"
  }
]
```

O PDF é opcional e relativo à pasta do projeto. Sua escolha pressupõe que a edição foi
conferida. A cópia usa nome baseado no título e hash para distinguir colisões; arquivos
existentes e originais nunca são sobrescritos. PDF idêntico já na categoria não é copiado outra vez.

```powershell
& $c 10 --projeto $p --acervo $global --selecoes selecoes.json --biblioteca 2
# Confira .curadoria/10_global/plano.json e previa/.
& $c 10 --projeto $p --apply
```

Só entram nos BIBs temáticos as obras escolhidas e ainda ausentes. Metadados já curados da
base global são preservados; categoria conflitante ou versão ambígua bloqueia a promoção.
Os sete BIBs, a seleção, a exportação e os PDFs de origem são reconferidos antes de aplicar.

Depois de aplicar os arquivos, execute no Zotero o comando em
`.curadoria/10_global/zotero/executar_no_zotero.txt` para concluir a associação/importação
nas coleções temáticas do grupo. Esse pacote exige que a aplicação dos arquivos esteja
registrada em `CONCLUIDO.json`. A atualização de arquivos e a do Zotero são duas operações
registradas separadamente; não há promessa de transação única entre ambos.

## Retomada e rastreabilidade

- `estado.json` guarda os registros originais, metadados de trabalho, decisões e fontes.
- Reimportar o mesmo retorno Scopus não reaplica decisões. Referências já curadas não
  participam das rodadas automáticas seguintes.
- Rerodar o pacote Zotero procura os itens antes de importar. Não apague itens manualmente
  enquanto o pacote estiver em execução.
- `status` informa onde a rodada parou. Não edite `estado.json` manualmente.
- Para uma nova rodada depois de alterar o artigo, use `--trabalho .curadoria-02` em todos
  os comandos. A rodada anterior fica preservada.
- Um `operacao.lock` impede duas escritas concorrentes. Se uma queda deixar o lock,
  confirme que nenhum comando está executando antes de remover apenas esse lock.
- Os diretórios de backup não devem ser apagados até conferir os resultados.

## Utilitários Python equivalentes aos anteriores

| Uso anterior | Entrada Python |
| --- | --- |
| `queryString()` | `query --bib ... --modo doi` ou `--modo titulo` |
| `urlDOI()` | `doi-urls --bib ...` |
| `mapRefs()` | `map-keys --antigo ... --novo ... --saida mapa.json` |
| `subMap()` / `subMaps()` | Etapa `09`, com um TEX ou seu grafo de includes |
| `cleanBib()` | `clean-bib --bib ... --saida copia_limpa.bib` |
| `unionBibs()` | `union-bibs --bibs a.bib b.bib --saida unido.bib` |
| `unusedRef()` / `unusedRefs()` | `unused-refs --projeto ... --main ... --bib ...` |
| `expand_tex_includes()` | `expand-includes --projeto ... --main ... --saida expandido.tex` |
| Conferência de BIB | `check-bib --bib ...` |
| Mesclas pairwise | Conciliação com precedência explícita nas etapas 02, 04, 05 e 06 |

A limpeza/unificação preserva os arquivos de entrada e normaliza a serialização da cópia.
Strings BibTeX são materializadas; `crossref` é resolvido antes da exportação. BibLaTeX
avançado (`xdata`, por exemplo) não tem resolução implementada. O relatório de não utilizados
não remove entradas automaticamente. A exportação Google Scholar permanece no script R legado.

## Piloto nesta máquina

O piloto em `2027_01_fuzzy_consensus` leu 28 referências e um snapshot consistente de
4.551 itens das bibliotecas pessoal e `data-analytics-lab`. Reutilizou 15 referências curadas;
12 ficaram sem correspondência e uma ficou ambígua. Foram geradas 11 consultas DOI e
separadas duas pendências sem DOI válido para a rodada por título. As consultas DOI foram
agrupadas em um lote.

O artigo e seus demais arquivos originais foram conferidos por SHA-256 e preservados.
Nenhuma busca Scopus, importação no Zotero ou aplicação ao LaTeX foi feita no piloto.
O ponto de retomada é `.curadoria/03_buscas_doi/roteiro.md` no projeto.

## Verificação e referências técnicas

```powershell
.\references\.venv\Scripts\python.exe -m unittest discover -s references/tests -p test_curadoria.py -v
```

Os testes usam bibliotecas, artigos e arquivos temporários, com casos de DOI errado,
edições diferentes, precedência de metadados, retomada, correção por título, chaves em
comentários, includes, hashes e promoção com PDF. A aplicação nativa também foi testada
com objetos simulados da API; isso não substitui a conferência de uma execução real.
O teste JavaScript está em `tests/test_zotero.cjs` e pode ser repetido com Node quando
disponível: `node references/tests/test_zotero.cjs`. Node é opcional para esse teste de
desenvolvimento e não é uma dependência do fluxo de curadoria.

- [API JavaScript do Zotero](https://www.zotero.org/support/dev/client_coding/javascript_api)
- [Coleções e bibliotecas no Zotero](https://www.zotero.org/support/collections_and_tags)
- [API do bibtexparser 1.x](https://bibtexparser.readthedocs.io/en/v1.4.0/_modules/bibtexparser/bparser.html)
