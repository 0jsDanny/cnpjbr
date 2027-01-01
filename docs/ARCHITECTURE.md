# Arquitetura — `cnpjbr`

Pipeline open-source em **100% R + DuckDB** para processar os Dados Abertos de CNPJ da Receita Federal (competência de referência `2026-12`: **37 ZIPs / 7,37 GB**, ~74,8 milhões de estabelecimentos) de forma determinística, reproduzível e *out-of-core*.

## Estrutura Híbrida: Pacote R + Pipeline `{targets}`

Em vez de scripts soltos, o repositório combina um pacote R enxuto (`DESCRIPTION`, `R/`, `tests/testthat/`) com um pipeline declarativo (`_targets.R` + `config.yml`):

- Funções puras reutilizáveis (`rfb_validate_cnpj()`, `rfb_mask_mei_cpf()`, `rfb_webdav_list()`, `rfb_geocode_uf()`, `rfb_buscar()`, `rfb_diff_competencias()`).
- Testes unitários com `testthat` em CI usando fixtures sintéticas (`RFB_PROFILE=fixtures`).
- `_targets.R` usa `format = "file"` nos artefatos pesados (ZIPs, Parquets), evitando serialização em `.rds` na RAM.
- Um único `config.yml` alterna entre `fixtures` (CI/testes rápidos), `pilot` (1 UF real, ex. `DF`) e `full` (Brasil inteiro, 27 UFs + `EX`).

## Fluxo de Dados (Medallion)

```mermaid
flowchart LR
    A["RFB WebDAV (37 ZIPs)"] --> B["Bronze: DuckDB latin1 -> Parquet por UF"]
    B --> C["Contratos Lazy (pointblank)"]
    C --> D1["Silver E-mails e Telefones"]
    C --> D2["Silver Endereços: geocodebr (CNEFE)"]
    B --> S["Sócios"]
    D1 --> E["Tipo de compartilhamento (cruzamento de sócios)"]
    S --> E
    E --> F["Gold consultável, LGPD-safe: rfb_buscar()"]
    D2 --> F
    F --> G["Diff entre competências"]
    D1 --> H["Grafo de vínculos, por UF ou nacional: rfb_grafo_consultar()"]
    S --> H
    E --> I["Modelo de contador (amostra rotulada)"]
```

## Camadas

1. **Ingestão (`R/01_ingest_webdav.R`)**: descoberta automática da última competência via `PROPFIND`, manifesto JSON com tamanho/ETag/SHA-256 e download retomável com `{curl}`/`{httr2}`.
2. **Bronze (`R/02_bronze_to_parquet.R`)**: descompactação 1-por-1 em diretório temporário, leitura DuckDB `latin-1` com tipagem explícita (`VARCHAR`), normalização de datas sentinelas/capital social e escrita Parquet ZSTD particionada por `uf`. Inclui tabela `data/reference/tom_ibge.csv` (`TOM/SIAFI -> IBGE`).
3. **Contratos (`R/03_validate_contracts.R`)**: validação *lazy* sobre DuckDB via `{pointblank}` (unicidade de chave, domínios válidos, quarentena de anomalias conhecidas como CNAE `8888888` e motivo `32`).
4. **Silver (`R/04_sanitize_emails.R`, `R/04b_sanitize_phones.R`, `R/04c_shared_contact.R`, `R/05_sanitize_geocode.R`)**:
   - **E-mails**: sintaxe, `{punycoder}`, DNS MX com cache Parquet e TTL de 30 dias, listas descartáveis/genéricas e contagem de raízes por e-mail.
   - **Telefones**: normalização DDD + nono dígito, detecção de preenchimentos e compartilhamento considerando `telefone_1` e `telefone_2`.
   - **Compartilhamento**: cruzamento determinístico de sócios (`qsa` + titular EI `2135`) para classificar `grupo`, `parcial`, `terceiro_provavel` ou `indeterminado`.
   - **Geocodificação**: deduplicação de endereços por UF e `{geocodebr}` (CNEFE local) isolado em processo filho via `callr::r()`.
5. **Gold (`R/06_gold.R`)**: tabela única por estabelecimento (`59` colunas, `74.791.846` linhas na `2026-12`, `6,26 GB` ZSTD), deduplicação de registro fantasma em `Empresas*.zip`, mascaramento de CPF (módulo 11) em nomes/endereços, anulação de e-mails com CPF válido, `opt_out` estrito, staging atômico e função de consulta `rfb_buscar()`.
6. **Diff (`R/07_diff_competencias.R`)**: `FULL OUTER JOIN` nacional *out-of-core* entre duas competências da Bronze com sharding, promoção atômica, suporte a *watchlist* e checagem obrigatória de conciliação de estoque (`ativos_ant + entradas - saidas == ativos_atu`).
7. **Grafo (`R/08_grafo.R`)**: rede bipartida entre empresas e os sócios, e-mails e telefones que elas compartilham, um grafo por UF de `grafo_ufs`, ou um só do Brasil com `ALL`. As ligações são montadas em DuckDB e os componentes calculados em R com vetores de inteiros; o `{igraph}` entra na consulta por CNPJ. Os nós saem só como SHA-256 com salt guardado no warehouse.
8. **Modelo de contador (`R/09_modelo_contador.R`)**: atributos do grafo para cada contato compartilhado e comparação, por validação cruzada, entre a regra de corte e quatro classificadores. Roda sob demanda, porque depende da amostra rotulada, que tem dados pessoais.

## Por que o pipeline não usa LLM

Módulos com LLM local avaliados na competência `2026-12` foram descartados após medição:

| Módulo avaliado | Medido na `2026-12` | Decisão |
|---|---|---|
| Resgate de endereços | Apenas `1,15%` dos ativos caem em `precisao = municipio` (texto geralmente legível; provável lacuna de cobertura rural no CNEFE) | Removido |
| Contador vs. grupo por domínio | `85,4%` da zona cinzenta usa provedores genéricos | Substituído pelo cruzamento de sócios |
| CNAE `8888888` | `7.683` ativos (`0,03%`) | Removido |

A validação estratificada (`n = 260` rotulados válidos, `40` `incerto`) fundamentou o corte padrão `n_raizes_total >= 10` (`is_provavel_contador`: precisão `93,79%`, FPR `0,31%`).

A Silver e a Gold continuam com a regra determinística. A regressão logística com atributos do grafo, medida na mesma amostra, mantém a precisão (`93,8%`) e sobe o recall de `44,6%` para `78,8%`, mas ainda depende de uma amostra maior para virar padrão.

## Decisões de Engenharia

- **Isolamento de processos no geocoding**: cada UF roda em um `callr::r()` próprio para evitar degradação ou queda de processos filhos em lotes longos.
- **Execução local e portátil**: `warehouse_dir` padrão relativo (`data/warehouse`), sobrescrevível em `config.local.yml` (ignorado pelo Git).
- **Um grafo por UF como padrão**: roda em segundos num computador comum, mas não vê vínculos entre UFs. O nacional (`ALL`) vê. Nele, os componentes não usam o `{igraph}`, que precisaria de uns 15 GB só para essa etapa.
- **LGPD por design**: Bronze e Silver permanecem não mascaradas e fora do Git; o grafo é pseudonimizado (hash com salt), não anônimo, e continua sujeito à LGPD; a Gold aplica staging atômico e só é promovida quando a verificação independente por módulo 11 retorna zero CPFs expostos.
