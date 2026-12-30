# Controle interno e prestação de contas tempestiva nos municípios brasileiros

[![ORCID](https://img.shields.io/badge/ORCID-0009--0006--3594--920X-A6CE39?logo=orcid&logoColor=white)](https://orcid.org/0009-0006-3594-920X)
[![R](https://img.shields.io/badge/R-4.6.1-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![RStudio](https://img.shields.io/badge/RStudio-IDE-75AADB)](https://posit.co/products/open-source/rstudio/)

Dados e código do trabalho *A estrutura de controle interno se converte em prestação de contas tempestiva? Evidências dos municípios brasileiros* (Especialização em Auditoria e Controle Interno, Universidade Estadual do Ceará).

**Autor:** Jeancarlos da Silva Soares  
**Orientador:** Prof. Me. Messias Elmiro Gomes Loiola de Oliveira

## Conteúdo

| Pasta | Conteúdo |
|---|---|
| `dados/` | Base municipal, levantamento bibliográfico, dados do TSE e da CNM (`fontes/`), correspondência TSE–IBGE e dicionário de variáveis |
| `dados/brutos/` | Local dos arquivos originais e [onde baixá-los](dados/brutos/LEIAME.md) |
| `coleta/` | Coleta das fichas de consórcios no Observatório da CNM |
| `R/` | Scripts, na ordem de execução |
| `resultados/` | Tabelas, figuras e números do trabalho |

## Fontes

| Fonte | Dados | Acesso |
|---|---|---|
| [STN, Siconfi e Finbra](https://siconfi.tesouro.gov.br/) | Homologação do RREO e do RGF; receitas municipais | out. e dez. 2026 |
| [IBGE, MUNIC](https://www.ibge.gov.br/estatisticas/sociais/saude/10586-pesquisa-de-informacoes-basicas-municipais.html) | Controle interno, edições de 2019 e 2024 | out. e dez. 2026 |
| [CNM, Observatório de Consórcios Públicos](https://consorcios.cnm.org.br/) | Consórcios e municípios membros | 12 out. 2026 |
| TSE, candidatos de [2012](https://dadosabertos.tse.jus.br/dataset/candidatos-2012), [2016](https://dadosabertos.tse.jus.br/dataset/candidatos-2016), [2020](https://dadosabertos.tse.jus.br/dataset/candidatos-2020-subtemas) e [2024](https://dadosabertos.tse.jus.br/dataset/candidatos-2024) | Prefeitos e vices eleitos | dez. 2026 |

Os dados do TSE e da CNM acompanham o repositório, sem documentos pessoais nem contatos. Os do Siconfi, do Finbra e da MUNIC são baixados nas fontes.

`dados/levantamento_bibliografico.csv` lista os estudos encontrados na Web of Science (WoS), na Scopus, na SPELL, no Portal de Periódicos da CAPES e na SciELO: bases, ano, DOI, título (quando não há DOI) e se o estudo é citado no trabalho.

## Execução

Requer R 4.3 ou superior. Na raiz do repositório:

```
Rscript R/00_executar.R
```

Com os arquivos originais em `dados/brutos/`, todas as etapas são executadas. Sem eles, a execução parte de `dados/base_municipios.csv` e refaz os itens marcados com ●.

## Resultados

| No trabalho | Script | Arquivo em `resultados/` |
|---|---|---|
| Tabela 1 ● | `04_analise.R` | `tab_tetracorica.tex` |
| Tabela 2 ● | `04_analise.R` | `tab_descritiva.tex` |
| Tabela 3 ● | `04_analise.R` | `tab_regiao.tex` |
| Tabela 4 ● | `04_analise.R` | `tab_correlacoes.tex` |
| Tabela 5 ● | `04_analise.R` | `tab_modelos.tex` |
| Tabela 6 ● | `04_analise.R` | `tab_atributos.tex` |
| Tabela 7 ● | `04_analise.R` | `tab_troca.tex` |
| Tabela 8 | `09_transicoes.R` | `tab_transicoes.tex`, `transicoes.csv` |
| Tabela 9 | `10_carreira_painel.R` | `tab_carreira_painel.tex` |
| Tabela 10 ● | `04_analise.R` | `tab_sensibilidade.tex` |
| Figura 1 ● | `11_figura.R` | `figura1.pdf` |
| Figura 2 ● | `13_figura_transicoes.R` | `figura2.pdf` |
| Verificações de robustez ● | `05_robustez.R` | `robustez.txt` |
| Números citados no texto | `06` a `10` | `numeros_do_texto.csv` |
| Levantamento bibliográfico ● | `12_levantamento.R` | `levantamento.csv` |

## Licença e citação

Código sob [MIT](LICENSE); dados, tabelas e figuras sob [CC BY 4.0](LICENSE-DADOS). Citação em [`CITATION.cff`](CITATION.cff).
