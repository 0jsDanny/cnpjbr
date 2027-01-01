# cnpjbr

[![build](https://img.shields.io/github/actions/workflow/status/0jsDanny/cnpjbr/ci.yml?branch=main&label=build&style=flat)](https://github.com/0jsDanny/cnpjbr/actions/workflows/ci.yml)
[![license](https://img.shields.io/badge/license-Apache--2.0-blue?style=flat)](LICENSE)
[![release](https://img.shields.io/github/v/release/0jsDanny/cnpjbr?style=flat)](https://github.com/0jsDanny/cnpjbr/releases)
[![R](https://img.shields.io/badge/R-%3E%3D%204.4-276DC3?style=flat)](https://www.r-project.org/)
[![DuckDB](https://img.shields.io/badge/DuckDB-out--of--core-yellow?style=flat)](https://duckdb.org/)
[![Contributor Covenant](https://img.shields.io/badge/Contributor%20Covenant-v2.1%20adopted-ff69b4?style=flat)](CODE_OF_CONDUCT.md)

Pipeline em R e DuckDB para os Dados Abertos de CNPJ da Receita Federal: baixa a competência mais recente, converte para Parquet, valida, higieniza e-mails e telefones, geocodifica os endereços e monta a rede de vínculos entre empresas no seu próprio computador.

## O que já existe

| Etapa | Situação |
|---|---|
| Download retomável dos ZIPs via WebDAV, com SHA-256 | pronto |
| Bronze: Parquet tipado, estabelecimentos particionados por UF | pronto |
| Contratos de qualidade (`{pointblank}`) | pronto |
| E-mails: sintaxe, domínio (DNS), descartáveis, genéricos, compartilhamento | pronto |
| Endereços geocodificados no CNEFE (`{geocodebr}`), com setor censitário | pronto |
| Telefones: DDD, números de preenchimento, nono dígito, compartilhamento | pronto |
| Tipo de compartilhamento (grupo ou terceiro), pelo cruzamento de sócios | pronto, validado (`n = 260`) |
| Camada Gold consultável e LGPD-safe (`rfb_gold_build()` + `rfb_buscar()`) | pronto |
| Diff entre competências (`rfb_diff_competencias()`) | pronto |
| Grafo de vínculos entre empresas (`rfb_grafo_build()` + `rfb_grafo_consultar()`) | pronto, medido no DF e no Brasil |
| Modelo para identificar contato de contador (`rfb_contador_avaliar()`) | experimental (`n = 260`) |

## Requisitos

- R 4.4 ou mais recente (testado no 4.6.1, Windows 11). Outros sistemas ainda não foram testados.
- Cerca de 36 GB livres em disco. Uma carga completa ocupa 7,4 GB de ZIPs, 5,4 GB de Bronze, 8 GB de Silver, 6,3 GB de Gold e 1,1 GB de CNEFE, além de arquivos temporários.
- Os limites padrão são 8 GB de memória e 4 threads para o DuckDB.
- Internet: ZIPs da Receita, base CNEFE (uma vez), listas de domínios e consultas DNS.

O perfil `pilot` processa só o DF, mas **também baixa os 7,4 GB**: os ZIPs da Receita são nacionais.

## Como rodar

```powershell
git clone https://github.com/0jsDanny/cnpjbr
```

```powershell
cd cnpjbr
```

```powershell
Rscript -e "renv::restore()"
```

```powershell
Rscript -e "targets::tar_make()"
```

Se o `Rscript` não estiver no `PATH`, use o caminho completo, por exemplo `& 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe'`.

Se a execução for interrompida, rode `tar_make()` de novo: etapas concluídas são reaproveitadas e downloads parciais continuam de onde pararam.

### Tempo de execução

Medido em 2026-12-25 (competência 2026-12, DuckDB com 8 GB e 4 threads), com os ZIPs e o CNEFE já em disco:

| Etapa | Tempo |
|---|---:|
| Bronze (Brasil inteiro, também no `pilot`) | 20 min |
| Contratos | 1 min |
| Geocoding, só DF | 1 min |
| Geocoding, 27 UFs | 20 min |
| E-mails, Brasil, sem contar as consultas DNS | 4 min |
| Telefones e compartilhamento, Brasil (com 28 GB e 8 threads) | 4 min |
| Gold, 27 UFs + `EX` (com 28 GB e 8 threads, `chunk_rows = 4000000L`; medido em 2026-12-26) | 12 min |

Some os downloads (7,4 GB de ZIPs e a base CNEFE) e as [consultas DNS](#consulta-dns-dos-e-mails). No `full`, conte com cerca de 1 hora além dos downloads.

## Configuração

O perfil vem da variável de ambiente `RFB_PROFILE`:

| Perfil | UFs | Uso |
|---|---|---|
| `pilot` (padrão) | DF | primeira execução |
| `full` | 27 UFs | Brasil inteiro (o exterior, `uf=EX`, entra em e-mails e telefones, mas não no geocoding) |
| `fixtures` | DF, SP sintéticos | testes: não baixa nada, e o geocoding sai sem coordenadas |

No `pilot`, o compartilhamento de e-mails e telefones é contado só dentro do DF.

```powershell
$env:RFB_PROFILE = "full"
```

Ajustes da sua máquina ficam em `config.local.yml`, que o Git ignora:

```yaml
warehouse_dir: "D:/rfb-cnpj-warehouse"
duckdb:
  memory_limit: "28GB"
  threads: 8
```

Para fixar um mês, altere `competencia` em `config.yml` para `"AAAA-MM"`.

### Consulta DNS dos e-mails

`dns_min_estab` define a partir de quantos estabelecimentos, nas UFs processadas, um domínio de e-mail tem o registro MX consultado na internet. É a etapa mais demorada de uma instalação nova. O `pilot` consulta todos os domínios do DF (cerca de 36 mil, ~4 min). No Brasil inteiro (competência 2026-12):

| `dns_min_estab` | Domínios consultados | E-mails cobertos | Sem cache |
|---|---:|---:|---:|
| `1` | 1,3 milhão | 100% | ~2 h |
| `2` | 425 mil | 98,35% | ~40 min |
| `5` (padrão do `full`) | 135 mil | 96,98% | ~13 min |

A cobertura é sobre os e-mails com sintaxe válida. Os tempos supõem cerca de 170 domínios por segundo e variam com a conexão. O resultado fica em cache por 30 dias.

Domínios abaixo do corte continuam passando pelas verificações de formato e de descartáveis. Eles usam o resultado do cache, se houver; senão ficam com `dns_ok = NA` e contam como válidos se passarem. Para consultar todos, use `dns_min_estab: 1` no perfil `full` do `config.yml`.

### CNEFE

O `{geocodebr}` grava a pasta do CNEFE como preferência do usuário. Se você o usa em outros projetos, depois de rodar o pipeline ele passará a apontar para a pasta dentro de `warehouse_dir`. O perfil `fixtures` não usa o `{geocodebr}`.

## O que sai

Tudo fica em `warehouse_dir` (padrão `data/warehouse`):

```text
raw/AAAA-MM/                       ZIPs originais e manifest.json
bronze/AAAA-MM/estabelecimentos/   uf=XX/
bronze/AAAA-MM/{empresas,socios,simples,auxiliares}/
silver/AAAA-MM/contracts/          relatório HTML e resumo JSON
silver/AAAA-MM/emails/             uf=XX/
silver/AAAA-MM/phones/             uf=XX/
silver/AAAA-MM/shared_contacts/    um Parquet
silver/AAAA-MM/geocoded/           uf=XX/
silver/AAAA-MM/*_metrics*.json     métricas de cada etapa
gold/AAAA-MM/estabelecimentos/     uf=XX/ (part-*.parquet)
gold/AAAA-MM/gold_metrics.json     métricas e verificação LGPD da Gold
diff/AAAA-MM_to_AAAA-MM/            estabelecimentos_diff/, socios_diff/ e diff_summary.json
grafo/AAAA-MM/uf=XX/                empresas.parquet e ligacoes.parquet
grafo/AAAA-MM/grafo_metrics_XX.json métricas agregadas do grafo
cache/grafo_salt.txt                segredo dos hashes do grafo (não publique)
```

As colunas da Bronze seguem o layout da Receita (veja `rfb_bronze_schema()`), mais `competencia` e, nos estabelecimentos, `cnpj` completo. A chave para juntar as tabelas é `cnpj` (estabelecimento) ou `cnpj_basico` (empresa).

### `silver/.../emails`

| Coluna | Significado |
|---|---|
| `email_raw`, `email_norm`, `email_domain` | valor original, normalizado e domínio |
| `email_sintaxe_ok` | formato válido (não garante que a caixa exista) |
| `punycode_ok`, `dns_ok` | domínio bem formado e com registro MX; `NA` quando não consultado |
| `is_disposable` | domínio de e-mail descartável |
| `email_dominio_valido` | domínio bem formado, não descartável e sem falha de DNS (inclui os não consultados) |
| `is_role_based` | caixa genérica, como `contato@` ou `financeiro@` |
| `n_raizes_por_email` | quantas empresas (raízes de CNPJ) usam o mesmo e-mail |
| `is_provavel_contador` | 10 raízes ou mais (corte validado em `n = 260`: precisão 93,8%, FPR 0,31%) |
| `is_zona_cinzenta` | de 2 a 9 raízes |

### `silver/.../phones`

| Coluna | Significado |
|---|---|
| `ddd_1_raw`, `telefone_1_raw` | valor original |
| `ddd_norm`, `telefone_norm` | DDD e número completo; celulares ganham o nono dígito, que a Receita não grava (as faixas 77 e 78, de rádio, ficam como estão) |
| `telefone_valido`, `is_placeholder` | número utilizável; ou preenchido, mas inválido (DDD, tamanho, início 0 ou 1, dígito repetido, sequência) |
| `telefone_2_norm` | segundo telefone, com as mesmas regras |
| `n_raizes_por_telefone`, `n_raizes_por_telefone_2` | quantas empresas usam o número, em qualquer um dos dois campos |
| `is_provavel_contador_tel`, `is_zona_cinzenta_tel` | sobre o primeiro telefone: 10 ou mais; de 2 a 9 |

Número válido no formato não significa linha ativa.

### `silver/.../shared_contacts`

Uma linha por e-mail ou telefone usado por duas ou mais empresas.

| Coluna | Significado |
|---|---|
| `tipo_contato`, `contato_norm` | `email` ou `telefone`, e o valor |
| `n_raizes_total`, `n_raizes_com_socio` | empresas que usam o contato; quantas têm sócio ou titular conhecido |
| `max_raizes_mesma_pessoa`, `fracao_mesma_pessoa` | em quantas empresas aparece a pessoa mais frequente |
| `tipo_compartilhamento` | `grupo` (a mesma pessoa em todas), `parcial` (em pelo menos metade), `terceiro_provavel` (em menos da metade) ou `indeterminado` (menos de duas com sócio conhecido) |
| `origem_socio` | `qsa`, `titular` (Empresário Individual), `misto` ou `nenhum` |

Nomes iguais com CPF mascarado diferente contam como pessoas diferentes. Familiares que dividem um contato tendem a cair em `terceiro_provavel`.

#### Validar a classificação

A validação foi executada sobre a competência `2026-12` em uma amostra estratificada de **300 contatos** (`n = 260` rotulados válidos e `40` `incerto` excluídos; cobertura de **100%** dos estratos, métricas ponderadas pela população). *Transparência metodológica:* a amostra foi pré-rotulada de forma cega com assistência de modelo (sem acesso ao gabarito) e revisada e editada manualmente pelo autor antes da avaliação.

**`tipo_compartilhamento == 'terceiro_provavel'` por `origem_socio`:**

| `origem_socio` | `n` | Precisão | Recall | F1 | FPR |
|---|---:|---:|---:|---:|---:|
| `ALL` | 260 | 16,97% | 86,30% | 0,2836 | 43,84% |
| `qsa` | 83 | 42,34% | 90,21% | 0,5763 | 23,84% |
| `misto` | 65 | 31,71% | 94,40% | 0,4748 | 51,75% |
| `titular` (`2135`) | 88 | 3,67% | 96,27% | 0,0707 | 46,79% |
| `nenhum` | 24 | — | 0,00% | — | 0,00% |

Por isso `terceiro_provavel` vindo de `titular` **não deve ser usado isoladamente** como marcador de contador; o cruzamento de sócios complementa `n_raizes_total`.

**Curva de corte `n_raizes_total >= threshold` (`is_provavel_contador`):**

| Corte | Precisão | Recall | F1 | FPR |
|---:|---:|---:|---:|---:|
| `5` | 81,22% | 73,04% | 0,7692 | 1,75% |
| **`10` (padrão)** | **93,79%** | **44,61%** | **0,6046** | **0,31%** |
| `15` | 97,44% | 30,44% | 0,4639 | 0,08% |
| `20` | 97,90% | 22,39% | 0,3644 | 0,05% |
| `30` | 97,61% | 12,61% | 0,2233 | 0,03% |
| `50` | 99,24% | 10,42% | 0,1887 | 0,01% |

Para reproduzir a amostra em outra competência (ajuste o mês):

```r
pkgload::load_all()
cfg <- rfb_load_config("full")
con <- rfb_duckdb_connect(memory_limit = cfg$duckdb$memory_limit, threads = cfg$duckdb$threads,
                          temp_directory = cfg$duckdb$temp_directory)
silver <- file.path(cfg$warehouse_dir, "silver", "2026-12")
amostra <- file.path(silver, "validation", "amostra.csv")
rfb_sample_shared_contacts(file.path(cfg$warehouse_dir, "bronze", "2026-12"), silver, con, amostra)
```

Preencha `rotulo_manual` em `amostra.csv` com `contador_terceiro`, `grupo`, `familiar` ou `incerto`, sem abrir `amostra_chave.csv`, que tem as respostas do algoritmo. Depois:

```r
rfb_eval_contact_labels(amostra)
```

As métricas são ponderadas pelo tamanho de cada estrato. Os dois arquivos têm dados pessoais.

### `silver/.../geocoded`

| Coluna | Significado |
|---|---|
| `lat`, `lon` | coordenada |
| `precisao` | `numero`, `numero_aproximado`, `logradouro`, `cep`, `localidade` ou `municipio`, da melhor para a pior |
| `desvio_metros` | incerteza estimada da coordenada |
| `tipo_resultado`, `endereco_encontrado`, `empate` | diagnóstico do `{geocodebr}` |
| `cod_setor` | setor censitário do IBGE, para cruzar com o Censo |
| `municipio_ibge` | código IBGE (a base da Receita usa o código TOM, mantido em `municipio_tom`) |
| `cep_clean`, `addr_key` | CEP limpo e chave do endereço deduplicado |

Filtre por `precisao` antes de usar as coordenadas em análises de proximidade.

### `gold/.../estabelecimentos`

Tabela única por estabelecimento (59 colunas contando `uf`), particionada por `uf`, juntando Bronze (`estabelecimentos`, `empresas`, `simples`, `cnaes`, `naturezas`, `municipios`, `tom_ibge`) e Silver (`emails`, `phones`, `shared_contacts`, `geocoded`).

- A Gold deduplica o registro fantasma encontrado em `Empresas*.zip` da competência `2026-12` (`natureza_juridica = '0000'`, `razao_social` vazia), garantindo zero duplicação no `JOIN` (`74.791.846` linhas na `2026-12`, 6,26 GB em ZSTD).
- O exterior (`uf=EX`) entra com e-mails e telefones e colunas geográficas `NULL`.
- `razao_social` e `nome_fantasia` têm CPFs mascarados (`[CPF_REDACTED]`): 11 dígitos em grupos 3-3-3-2, com até três sinais entre os grupos, mesmo colados a letras. Com dígito verificador válido, outros agrupamentos também são mascarados.
- Nos campos de endereço (`logradouro`, `numero`, `complemento`, `bairro`), só são mascarados números com dígito verificador de CPF válido. `email_norm`/`email_domain` são anulados quando o e-mail contém um CPF válido.
- A gravação ocorre em pasta de staging e só é promovida se a busca por CPF com dígito verificador válido não encontrar nada nessas colunas. A busca não cobre CPF escrito com letras no meio ou dividido entre campos.
- `opt_out` (também configurável via `opt_out_path` em `config.yml`) exige arquivo existente e CNPJs de 14 caracteres válidos (sem falha silenciosa). O `tar_make()` acompanha o conteúdo do arquivo: ao editá-lo, a Gold é refeita.
- `competencia_rfb` e `ingested_at` registram a origem e o instante da carga.

## Como consultar (`rfb_buscar`)

`rfb_buscar()` consulta a Gold *out-of-core* via DuckDB com poda de partição por `uf` e busca de `municipio` sem diferenciar acentos nem maiúsculas (`"BRASILIA"` encontra `"Brasília"`):

```r
pkgload::load_all()
restaurantes <- rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = "2025-12-25",
  precisao_min = "logradouro",
  mascarar_contadores = TRUE,
  limit = 5000L
)
```

Use `mascarar_contadores = TRUE` para manter a empresa e anular só o e-mail/telefone de provável contador (`1.145` linhas no exemplo), ou `excluir_contadores = TRUE` para remover a linha inteira (`1.065` linhas). Sem `output_path`, a função conta antes de carregar em memória e avisa se `limit` truncar o resultado. Para exportar tudo sem estourar a RAM, passe `output_path = "saida.parquet"` (ou `.csv`), gravado diretamente pelo DuckDB. Veja [examples/01_buscar_restaurantes.R](examples/01_buscar_restaurantes.R).

## Comparação entre competências (`rfb_diff_competencias`)

Compara duas competências da Bronze (estabelecimentos e sócios), com validação prévia de schema, `FULL OUTER JOIN` entre todas as UFs (mudança de UF não gera falsa baixa + abertura), sharding *out-of-core*, promoção atômica e checagem obrigatória de conciliação de estoque (`ativos_ant + entradas - saidas == ativos_atu`). Com `ufs` filtrado, a junção continua nacional: quem muda para dentro ou fora do filtro conta como transferência (`n_transferencias_entrada` e `n_transferencias_saida`), não como abertura ou remoção. Aceita também uma lista de acompanhamento (`cnpjs` de 8 ou 14 caracteres, vetor, `data.frame`, `.csv` ou `.parquet`).

```r
pkgload::load_all()
cfg <- rfb_load_config()
con <- rfb_duckdb_connect(
  memory_limit = cfg$duckdb$memory_limit,
  threads = cfg$duckdb$threads,
  temp_directory = cfg$duckdb$temp_directory
)
res <- rfb_diff_competencias(
  bronze_dir_ant = file.path(cfg$warehouse_dir, "bronze", "2026-11"),
  bronze_dir_atu = file.path(cfg$warehouse_dir, "bronze", "2026-12"),
  out_dir = file.path(cfg$warehouse_dir, "diff", "2026-11_to_2026-12"),
  con = con,
  ufs = "ALL"
)
```

Resultado medido na base real **`2026-11` → `2026-12`** (`263,7 s`, `27,65 MB` em ZSTD, `reconciliacao_ok = TRUE`):

| Métrica | Valor |
|---|---:|
| Ativos em `2026-11` | `28.654.378` |
| (+) Aberturas | `406.156` |
| (+) Reativações | `85.012` |
| (−) Baixas (`08`) | `182.023` |
| (−) Outras inativações | `11.842` |
| (−) Removidos ativos | `0` |
| **Ativos em `2026-12`** | **`28.951.681`** |
| Mudaram situação / UF / endereço / CNAE / contato | `314.422` / `8.716` / `123.197` / `89.024` / `100.428` |
| Sócios: entradas / saídas / mudança de qualificação | `227.738` / `76.496` / `14.354` |

Com watchlist de 500 CNPJs do DF, a mesma função rodou em `12,5 s` (`reconciliacao_ok = TRUE`, `213 → 210` ativos, `6` eventos).

## Grafo de vínculos (`rfb_grafo_build` e `rfb_grafo_consultar`)

Liga empresas que têm em comum um sócio, um e-mail ou um telefone. O objetivo é mostrar quais casos uma pessoa deve olhar primeiro: **um vínculo não é indício de fraude**.

O `tar_make()` monta um grafo para cada UF de `grafo_ufs` no `config.yml` (padrão: `DF`). Com `grafo_ufs: ["ALL"]` e o perfil `full`, monta um grafo único do Brasil, que vê vínculos entre UFs e pede uns 10 GB de RAM além do `memory_limit`. Para consultar uma empresa:

```r
pkgload::load_all()
cfg <- rfb_load_config()
con <- rfb_duckdb_connect(memory_limit = cfg$duckdb$memory_limit, threads = cfg$duckdb$threads)
vinculos <- rfb_grafo_consultar(
  cnpj = "00.000.000/0001-00", # troque pelo CNPJ desejado
  grafo_dir = file.path(cfg$warehouse_dir, "grafo", "2026-12"),
  con = con,
  uf = "DF", # ou "ALL", no grafo nacional
  saltos = 2L
)
plot(attr(vinculos, "grafo"), vertex.label = NA)
```

| Coluna | Significado |
|---|---|
| `distancia` | 0 é a empresa buscada; 1 divide um vínculo com ela; 2 divide com uma dessas, e assim por diante |
| `vias` | o que liga: `socio`, `email`, `telefone` |
| `grau` | quantas empresas do resultado estão ligadas diretamente a esta |
| `intermediacao` | quanto a empresa serve de ponte entre as outras (0 a 1) |
| `situacao_cadastral`, `data_*` | situação na base da Receita |

Contatos de provável contador ficam de fora; use `incluir_contador = TRUE` para vê-los.

Resultado medido na competência `2026-12`:

| Métrica | DF | Brasil |
|---|---:|---:|
| Empresas / ligações | `1.270.876` / `3.115.755` | `71.476.473` / `159.376.652` |
| Maior rede conectada, com todos os contatos | `23,83%` das empresas | `29,84%` |
| Maior rede conectada, sem contatos de provável contador (DF: `15.664`, ou 1% dos contatos; Brasil: `439.735`, ou 0,6%) | `7,96%` | `7,80%` |
| Maior rede conectada, sem a mesma quantidade de contatos compartilhados, sorteados | `23,31%` | `29,22%` |
| Empresas abertas em 2026 que usam contato de empresa baixada nos 24 meses anteriores, sem contar contador | `13.529` de `111.643` (`12,1%`) | `685.693` de `5.603.102` (`12,2%`) |

O grafo do DF leva 30 s e ocupa 33 MB. O grafo do Brasil (`uf = "ALL"`, competência `2026-12`) ocupa `1,67 GB` em Parquet e teve as métricas verificadas em R com `ASOF JOIN` (`16,9 s` para totais e reaberturas; `93 s` para componentes no `igraph`).

Limites: no grafo de uma UF, vínculos com outras UFs não aparecem; sócio sem os dígitos do CPF na base (comum nos MEIs mais recentes) não entra, para não juntar homônimos; endereço não é usado, porque prédios comerciais ligariam empresas sem relação.

## Modelo de contador (`rfb_contador_avaliar`)

O corte de 10 empresas por contato é preciso, mas acha menos da metade dos contadores. O modelo olha a rede em volta do contato: se ele sumisse, as empresas continuariam ligadas por um sócio ou outro contato? No grupo econômico, sim. No contador, não. Esse é o atributo `ponte`, uma versão local da intermediação.

Com a amostra rotulada descrita em [Validar a classificação](#validar-a-classificação):

```r
ev <- rfb_contador_avaliar(amostra, file.path(cfg$warehouse_dir, "bronze", "2026-12"), silver, con)
ev$comparacao
```

Validação cruzada estratificada (5 partes, 20 repetições, `n = 260`), ponderada pela população:

| Método | AUC | Precisão | Recall | IC 95% do recall |
|---|---:|---:|---:|---:|
| Regra (10 empresas ou mais) | 0,751 | 93,8% | 44,6% | 27% a 65% |
| Regressão logística, sem atributos do grafo | 0,963 | 87,8% | 72,1% | 52% a 94% |
| **Regressão logística** | 0,960 | 93,8% | 78,8% | 62% a 94% |
| Perceptron | 0,929 | 78,2% | 77,7% | 66% a 90% |
| Adaline | 0,956 | 95,4% | 75,6% | 59% a 93% |
| Rede neural (MLP, uma camada oculta) | 0,961 | 93,1% | 83,9% | 74% a 94% |

Como ler: o cruzamento de sócios, que o pipeline já fazia, explica a maior parte do ganho sobre a regra; os atributos do grafo acrescentam pouco, dentro da margem de erro. A rede neural empata com a regressão logística, que foi escolhida por ser mais simples de explicar. Os rótulos foram pré-preenchidos com assistência de modelo e revisados, então parte do acerto pode vir de o rótulo e o atributo olharem para os mesmos nomes.

Por isso a Silver e a Gold continuam usando a regra de corte. Para pontuar contatos com o modelo, use `rfb_contador_atributos()` e `rfb_contador_prever()`.

## Por que não há LLM, nem modelo de risco

O pipeline principal é determinístico e auditável. Três medições sobre a competência `2026-12` orientaram o que ficou de fora:

1. **LLMs descartados após medição:** apenas `1,15%` dos estabelecimentos ativos caem em `precisao = municipio` (gargalo provável de cobertura rural do CNEFE, não texto ilegível); `85,4%` da zona cinzenta de e-mails usam provedores genéricos (onde o domínio não separa contador de grupo); e apenas `7.683` ativos (`0,03%`) têm CNAE `8888888`.
2. **Contatos compartilhados (contador vs. grupo):** na amostra estratificada (`n = 260`), `40%` (ponderado) dos casos da faixa `2..4` ficaram como `incerto` até para leitura humana — um gabarito fraco pode fazer o ML apenas imitar heurísticas. O corte parametrizável (`10` para precisão `93,8%` e FPR `0,31%`; `5` para recall `73,0%` e precisão `81,2%`) segue como padrão, e o [modelo](#modelo-de-contador-rfb_contador_avaliar) fica experimental até haver uma amostra maior.
3. **Risco de baixa/inaptidão e fachada:** `INAPTA` não mede saúde operacional — `99,5%` desde 2023 decorrem de omissão em lotes administrativos da RFB (`524` em 2025 vs. `1,99 milhão` em 2026), e `inexistência de fato` soma apenas `2.154` casos desde 2023. Um modelo preditivo futuro só faria sentido para **baixa voluntária**, com 3–4 retratos anuais, **condicionado a vencer um baseline tabular (`idade × porte × CNAE`)**.

## Dados pessoais

A base tem nomes de sócios, e-mails, telefones e, em alguns MEIs, CPF dentro da razão social. Bronze e Silver **não são mascaradas**. A Gold mascara CPFs em nomes e endereços, anula e-mails que contêm CPF (veja os limites em [`gold/.../estabelecimentos`](#goldestabelecimentos)) e aceita lista estrita de `opt_out`. Não publique esses arquivos; o `.gitignore` já exclui o warehouse. `rfb_mask_mei_cpf()` mascara CPFs em textos, mas o uso dos dados continua sujeito à LGPD.

No grafo, sócios, e-mails e telefones viram hashes SHA-256 com um salt secreto (`RFB_GRAFO_SALT` ou `cache/grafo_salt.txt`). Isso é pseudonimização, não anonimização: quem tem o salt consegue refazer os hashes.

## Testes

```powershell
Rscript -e "pkgload::load_all(); testthat::test_local()"
```

## Licença

Apache 2.0. Veja [LICENSE](LICENSE) e [NOTICE](inst/NOTICE).
