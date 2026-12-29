# Arquivos originais

Salvar nesta pasta com os nomes abaixo. `SHA256SUMS` traz o resumo criptográfico das versões utilizadas.

| Arquivo | Origem |
|---|---|
| `Siconfi/arquivo_qtde_declaracoes_entes_*.csv` | [Siconfi](https://siconfi.tesouro.gov.br/), consulta "Quantidade de declarações por ente", municípios: RREO do 1.º, 5.º e 6.º bimestres de 2015 a 2025; RGF do 3.º quadrimestre de 2024 e 2025 |
| `finbra.csv`, `finbra2024.csv` | [Finbra](https://siconfi.tesouro.gov.br/), municípios, Receitas Orçamentárias (Anexo I-C), exercícios de 2025 e 2024 |
| `Base_MUNIC_2024_20251107.xlsx`, `Base_MUNIC_2019_20210817.xlsx` | [IBGE, MUNIC](https://www.ibge.gov.br/estatisticas/sociais/saude/10586-pesquisa-de-informacoes-basicas-municipais.html), bases de dados de 2024 e 2019 |

Necessários apenas para refazer `dados/fontes/`:

| Arquivo | Origem |
|---|---|
| `TSE/consulta_cand_<ano>.zip` | TSE, candidatos: [2012](https://cdn.tse.jus.br/estatistica/sead/odsele/consulta_cand/consulta_cand_2012.zip), [2016](https://cdn.tse.jus.br/estatistica/sead/odsele/consulta_cand/consulta_cand_2016.zip), [2020](https://cdn.tse.jus.br/estatistica/sead/odsele/consulta_cand/consulta_cand_2020.zip), [2024](https://cdn.tse.jus.br/estatistica/sead/odsele/consulta_cand/consulta_cand_2024.zip) |
| `consorcios_fichas_2026-10-12-14-58-30.json` | [CNM](https://consorcios.cnm.org.br/), com `coleta/fichas_cnm.js`; o endereço de cada ficha está em `dados/fontes/cnm_consorcios.csv` |
