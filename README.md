Bruce Trevisan                  RA 277200 <br>
João Augusto Zafallon           RA 174500 <br>
Leila Akemi de Paula Kawanishi  RA 277185 <br>
Otávio Ribeiro Mello            RA 217398 <br>
Vitor Augusto Costa             RA 267117

# Classificação Acadêmica -- Credenciamento Estatística IMECC/Unicamp

## Sobre o projeto

Este projeto foi desenvolvido para auxiliar a consulta e a avaliação da produção científica de docentes para fins de credenciamento acadêmico.

A aplicação recebe um currículo Lattes salvo em HTML e compactado em um arquivo ZIP. Em seguida, extrai os artigos, identifica os periódicos e consulta suas pontuações nas bases do SCImago Journal Rank (SJR).

O resultado apresenta a pontuação geral, a pontuação da área de Matemática, os artigos considerados no período de avaliação e a situação em relação ao critério de credenciamento.


## Origem e preparação das bases de dados

As bases utilizadas no projeto foram obtidas no site [SCImago Journal & Country Rank (SJR)](https://www.scimagojr.com/journalrank.php), considerando **todas as áreas do conhecimento**, para os anos de **2022, 2023, 2024 e 2025**.

Foram consideradas as publicações classificadas como **Journal**. Os dados foram organizados em 27 tabelas, correspondentes às diferentes áreas do conhecimento, e submetidos a procedimentos de limpeza, padronização e consolidação.

A partir dessas tabelas, foram construídas as bases de pontuação SJR geral e de Matemática, utilizadas nas consultas realizadas pela aplicação.


## Acesso ao projeto

- **Aplicação:** [Classificação Acadêmica -- IMECC/Unicamp](https://akemileila.shinyapps.io/app_notas_professores/)
- **Repositório com os códigos:** [GitHub -- ME315 Trabalho Final 2026](https://github.com/AkemiLeila/app_nota_professores_TrabalhoFinal)

## Organização dos arquivos

### Aplicação

| Arquivo | Descrição |
|---|---|
| `app.R` | Código principal da aplicação Shiny. Organiza a interface, recebe o arquivo enviado, realiza as consultas ao banco e apresenta os resultados. |
| `funcoes_lattes.R` | Reúne as funções utilizadas para extrair as informações dos artigos do currículo Lattes. |
| `processar_zip.R` | Faz a leitura e o processamento do arquivo ZIP que contém o currículo Lattes em HTML. |
| `estilo.css` | Define os estilos visuais da aplicação. |

### Preparação das bases

| Arquivo | Descrição |
|---|---|
| `cod_limpeza_inicial.R` | Faz a limpeza e a padronização das tabelas originais do SCImago, incluindo o tratamento e a validação dos ISSNs e o cálculo da pontuação acumulada. |
| `cod_tabela_por_area.R` | Reúne as tabelas anuais de uma área, por meio de junções pelo ISSN, e prepara a tabela consolidada da área. |
| `cod_tabela_final.qmd` | Reúne as tabelas das áreas e prepara a base geral utilizada no projeto. |

### Pastas e dados utilizados

| Pasta ou arquivo | Descrição |
|---|---|

| `dados/` | Contém as bases de dados utilizadas no projeto, incluindo as 27 tabelas correspondentes às diferentes áreas do SCImago, além das bases consolidadas de pontuação geral e de Matemática. |
| `database/` | Contém o banco de dados SQLite utilizado nas consultas. |
| `www/` | Armazena arquivos complementares da aplicação, como o tutorial ilustrado em PDF. |

## Como a aplicação funciona

1. O usuário acessa a aplicação e informa a senha de acesso.'Professor2026'
2. Envia o currículo Lattes compactado em um arquivo ZIP.
3. A aplicação extrai os dados dos artigos identificados no currículo.
4. As publicações são filtradas conforme o período de avaliação.
5. Os periódicos são consultados nas bases SJR, primeiro pelo ISSN e, quando necessário, pelo título.
6. A aplicação calcula as pontuações e apresenta um resumo, os artigos com maiores pontuações e a lista completa das publicações consideradas.

Para preparar o arquivo de envio, é necessário salvar o currículo Lattes em HTML, mantendo a pasta de arquivos associada, e compactar o HTML e essa pasta juntos em um único ZIP. A aplicação disponibiliza um tutorial ilustrado com as instruções.

## Critérios apresentados na aplicação

A avaliação considera as pontuações da base SJR geral e da área de Matemática.

Para o critério de credenciamento, são consideradas as quatro maiores pontuações gerais dos artigos válidos, com pontuação individual igual ou superior a 0,25. A soma das quatro maiores pontuações deve ser superior a 1,25 para que o resultado seja apresentado como apto ao credenciamento.

A pontuação da área de Matemática também é apresentada na aplicação como informação complementar.

O período de avaliação parte de quatro anos e pode ser ampliado conforme as informações complementares indicadas pelo usuário na aplicação.

## Tecnologias utilizadas

- R
- Shiny
- SQLite
- SCImago Journal Rank (SJR)
- `dplyr`
- `tidyr`
- `rvest`
- `xml2`
- `readxl`
- `bslib`


## Observação sobre valores ausentes (NA)

Alguns artigos podem apresentar valores `NA` na pontuação SJR. Isso significa que não foi possível identificar uma pontuação correspondente nas bases utilizadas pelo projeto.

Essa ausência pode ocorrer por diferentes motivos, como falhas na identificação ou leitura das informações do artigo, divergências no título ou ISSN, ou porque o periódico não estava presente nas bases do SCImago disponibilizadas para os anos de 2022 a 2025.

Portanto, a presença de `NA` não significa necessariamente que o artigo não possui classificação, mas que não foi possível obter sua pontuação nas bases consultadas.
