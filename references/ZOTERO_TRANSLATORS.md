# Zotero: recarregar translators personalizados

Este é o procedimento usado quando a personalização do BibTeX estava correta no arquivo,
mas a importação direta do navegador ainda apresentava o comportamento anterior.

## O padrão desta biblioteca

Na personalização usada aqui:

- O campo `note` do BibTeX é importado para `rights` no Zotero. Isso inclui os valores
  `Cited by: ...` exportados pelo Scopus.
- Na exportação BibTeX, `rights` volta para `note`.
- A contagem de citações fica no item bibliográfico, sem gerar uma nota filha só para ela.

Essa é uma convenção local de curadoria, não o comportamento padrão do Zotero. O arquivo
instalado fica em `C:\Users\eduar\Zotero\translators\BibTeX.js`. O ID desse translator é:

```text
9cb70025-a888-4a29-a210-93ec52da40d4
```

## A “mágica”: recarregar o índice interno

1. Abra o Zotero.
2. Vá em **Ferramentas → Desenvolvedor → Executar JavaScript**
   (**Tools → Developer → Run JavaScript**, na interface em inglês).
3. Habilite a execução assíncrona, se a janela apresentar essa opção.
4. Cole e execute:

```javascript
await Zotero.Translators.reinit();
return Zotero.Translators.get("9cb70025-a888-4a29-a210-93ec52da40d4").lastUpdated;
```

O comando reconstrói o índice/cache dos translators a partir dos arquivos locais. Não
importa, mescla nem apaga referências e não substitui o translator personalizado pela versão
oficial. A saída deve ser igual ao `lastUpdated` no cabeçalho do `BibTeX.js` instalado.

Depois, feche e reabra o Firefox e a página do Scopus. No fluxo de importação BibTeX,
selecione **Export → BibTeX** e permita que o navegador encaminhe o resultado ao Zotero.
Não é obrigatório salvar o BIB em disco.

Faça uma importação de conferência antes de repetir o lote. No item importado, verifique se
`Cited by: ...` foi para `rights` e se não apareceu como nota filha. Nas versões em que o
Zotero apresenta esse campo como **License**, a propriedade interna continua sendo `rights`.

## Como conferir a versão

No cabeçalho do arquivo instalado, procure:

```json
"lastUpdated": "YYYY-MM-DD HH:MM:SS"
```

Ao editar o translator, atualize esse campo com a data e hora UTC da alteração, mantendo
o formato e o ID do translator. Guarde uma cópia anterior fora da pasta ativa de translators.
Depois execute a recarga acima.

Se a saída ainda não corresponder ao arquivo, confirme a pasta de dados efetivamente usada
pelo Zotero e o arquivo instalado nessa pasta. Não continue alterando outros translators
enquanto o código carregado não tiver sido identificado.

**Não use “Reset Translators” para essa recarga.** Essa opção repõe as versões distribuídas
pelo Zotero e pode substituir a personalização. `reinit()` recarrega os arquivos locais;
resetar ou baixar atualizações oficiais é outra operação.

## Cada caminho tem seu translator

| Ação | Caminho relevante |
| --- | --- |
| Importar um BIB reconhecido como BibTeX, localmente ou encaminhado pelo navegador | `BibTeX.js` |
| Salvar diretamente a página pelo botão do Zotero Connector | Translator do site, por exemplo `Scopus.js` |
| Importar conteúdo no formato RIS | `RIS.js` |

No Zotero instalado nesta máquina, o endpoint de importação do Connector detecta o formato
do conteúdo recebido e escolhe o importador. Portanto, “veio direto do navegador” não é
suficiente para concluir que o formato era RIS ou que o `Scopus.js` foi executado.

O `Scopus.js` também pode chamar o importador RIS internamente ao capturar uma página;
isso é um caminho diferente do encaminhamento de uma exportação BibTeX.

**Não alterar o RIS por hipótese quando o fluxo em uso é BibTeX.** No diagnóstico abaixo,
uma alteração feita no RIS antes da confirmação da rota foi revertida. A personalização
do BibTeX foi preservada.

## O que foi observado no caso de 29/12/2026

1. O `BibTeX.js` instalado já continha a lógica personalizada `note → rights` e
   `rights → note` na exportação.
2. A consulta ao Zotero mostrou uma inconsistência: o código entregue ao Connector tinha
   `lastUpdated` igual a `2026-12-29 15:02:51`, enquanto o índice interno ainda anunciava
   `2026-12-11 17:15:00` para o mesmo ID.
3. Após `Zotero.Translators.reinit()`, índice e código passaram a anunciar
   `2026-12-29 15:02:51`. Essa é a versão daquele teste, não uma data fixa para versões futuras.
4. O usuário confirmou que a importação real passou a funcionar.
5. O código ativo foi testado isoladamente em cinco cenários de importação e um de
   exportação. `Cited by` foi para `rights`, nenhuma nota filha de citação foi criada nos
   testes e `rights` voltou para `note` na exportação. Os testes isolados não criaram itens
   na biblioteca real.

A confirmação da captura real veio do usuário; a verificação técnica comparou as versões e
executou o parser com uma API simulada. O episódio demonstra uma inconsistência de cache
efetivamente observada, mas não significa que toda falha de importação tenha essa causa.

Os backups e o registro detalhado desse episódio estão no acervo local, em
`references\Catalogo\ImportacaoDiretaScopus20261229120251`.

## Referências técnicas

- [API JavaScript e janela de execução do Zotero](https://www.zotero.org/support/dev/client_coding/javascript_api)
- [Desenvolvimento de translators](https://www.zotero.org/support/dev/translators)
- [Atualização e reset de translators nas preferências avançadas](https://www.zotero.org/support/preferences/advanced)
