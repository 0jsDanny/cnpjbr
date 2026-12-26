# Plano de Implementação: `cnpjbr`

Construir um repositório open-source em **100% R + DuckDB** que entregue a base de Dados Abertos de CNPJ da Receita Federal (competência `2026-12`: **37 ZIPs / 7,37 GB**) pronta para consulta: ingestão reproduzível, contatos com indicação de confiança, endereços geocodificados via CNEFE (`{geocodebr}`) e acompanhamento de mudanças entre meses. O foco é ser útil a quem consulta a base, e todo o processamento é determinístico.

---

## Diagnóstico do Ambiente Local (Verificado)

| Recurso | Especificação Verificada | Decisão de Engenharia |
|---|---|---|
| **CPU / RAM** | AMD Ryzen 5 5600 (6C/12T) · **47,9 GB RAM** | Folga excelente para DuckDB out-of-core: `PRAGMA memory_limit='28GB'`, `PRAGMA threads=8`, processamento particionado por `uf` |
| **Discos** | `C:` 244,9 GB livres · `D:` **310,4 GB livres** | Base completa precisa de ~35–50 GB temporários (7,4 GB ZIPs + Parquets + CNEFE 1,2 GB + temp DuckDB). Recomenda-se apontar `warehouse_dir` para `D:/rfb-cnpj-warehouse` (configurável em `config.yml`) |
| **R / Pacotes** | `R 4.6.1` (`duckdb 2.0.1`, `arrow 25.0.0`, `httr2 1.3.0`, `curl 7.1.0`, `geocodebr 0.7.0`, `enderecobr 0.6.1`, `targets 1.12.1`, `renv 1.2.4`) | Versões travadas no `renv.lock` |
| **RFB WebDAV** | `https://arquivos.receitafederal.gov.br/public.php/webdav/2026-12/` | Status `207 Multi-Status` confirmado ao vivo (37 ZIPs, 7,37 GB) |

---

## Decisões Arquiteturais

### 1. Estrutura Escolhida: Pacote R + Pipeline `{targets}` (Compêndio Híbrido)

Em vez de scripts soltos, o repositório combina **pacote R enxuto** (`DESCRIPTION`, `R/`, `tests/testthat/`) com **pipeline declarativo** (`_targets.R` + `config.yml`):
- Qualquer usuário pode instalar e reutilizar funções puras (`rfb_validate_cnpj()`, `rfb_mask_mei_cpf()`, `rfb_webdav_list()`, `rfb_geocode_uf()`).
- Testes unitários rodam de forma padrão com `testthat` e GitHub Actions em segundos usando fixtures sintéticas.
- `_targets.R` usa `format = "file"` em todos os artefatos pesados (ZIPs, Parquets, DuckDB), evitando serializar dados em `.rds` na RAM.
- Um único `config.yml` alterna entre 3 perfis de execução: `fixtures` (CI/testes rápidos), `pilot` (1 UF real, ex. `DF`) e `full` (Brasil inteiro, 27 UFs).

### 2. Por que não há LLM no pipeline (revisão de 2026-12-25)

A versão anterior previa três módulos com LLM local. Testados contra a carga real (74,8 milhões de linhas), nenhum se sustentou:

| Módulo proposto | Medido na `2026-12` | Decisão |
|---|---|---|
| Resgate de endereços | Só 1,15% dos ativos caem em `precisao = municipio`. Em amostra de 30, o texto está em geral legível; a hipótese (não testada) é falta de cobertura no CNEFE, com cerca de 33% contendo termos rurais | Removido |
| Contador vs. grupo por domínio | 85,4% das linhas da zona cinzenta usam provedor genérico, então o domínio não separa os casos | Substituído pelo cruzamento de sócios (Parte 5) |
| CNAE `8888888` | 1.806.692 no total, mas apenas 7.683 ativos (0,03%) | Removido |

**Ainda não validado:** a busca na web trouxe pouca evidência direta de queixas de usuários. A utilidade precisa ser testada com alguém que use a base (critério de pronto da Parte 6). Baixar e converter, sozinho, não diferencia o repo ([rfbpy](https://pypi.org/project/rfbpy) já faz isso em Python).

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
```

---

## Proposed Changes (Execução em 7 Partes Validáveis)

Executaremos **uma parte por vez**, validando testes e resultados reais antes de avançar para a próxima. **As Partes 1 a 3 já estão implementadas**; a descrição delas abaixo é o plano original.

### Parte 1 — Fundação do Repositório, Ambiente e Testes Base ✅ implementada
Criar o esqueleto híbrido (pacote R + `_targets`), travar dependências e validar toda a lógica crítica em fixtures sintéticas.

- #### [NEW] `DESCRIPTION`, `NAMESPACE`, `.Rbuildignore`, `.gitignore`
  Metadados do pacote `cnpjbr`, ignorando `data/raw/`, `data/warehouse/`, `_targets/`, `.env` e arquivos DuckDB.
- #### [NEW] `config.yml`
  Perfis `fixtures`, `pilot` (`ufs: ["DF"]`) e `full` (`ufs: "ALL"`), caminhos (`warehouse_dir`), limites DuckDB (`memory_limit: "28GB"`, `threads: 8`).
- #### [NEW] `R/00_utils_duckdb.R`
  Conexão DuckDB padronizada para Windows (`memory_limit`, `threads`, `temp_directory`), logging com `{cli}` e leitura de configuração.
- #### [NEW] `R/00_cnpj_lgpd.R`
  Funções puras e vetorizadas:
  - `rfb_validate_cnpj()` (regex `^[A-Z0-9]{12}[0-9]{2}$` + cálculo de DV módulo 11 com `ASCII - 48` da IN RFB nº 2.229/2024).
  - `rfb_mask_mei_cpf()` (mascaramento de CPFs expostos em `razao_social` de MEI/EI).
- #### [NEW] `tests/fixtures/` + `tests/testthat/test-core.R`
  Mini-CSVs `latin1` com ponto-e-vírgula, aspas escapadas, CNPJ alfanumérico válido/inválido, datas `00000000`, capital social com vírgula, CEP com letras, MEI com CPF na razão social e e-mail de contador repetido.
- #### [NEW] `.github/workflows/ci.yml`
  CI rodando `testthat` e dry-run do pipeline no perfil `fixtures` (sem baixar dados reais da RFB).

---

### Parte 2 — Camada Bronze Real (WebDAV → Parquet Particionado) ✅ implementada
Ingerir a base real `2026-12` na máquina local de forma retomável, auditável e validada.

- #### [NEW] `R/01_ingest_webdav.R`
  Descoberta automática da última competência via `PROPFIND`, manifesto JSON com tamanho/ETag/SHA-256 e download retomável com `{curl}`/`{httr2}` (suportando modo parcial para teste rápido e carga completa dos 37 ZIPs).
- #### [NEW] `R/02_bronze_to_parquet.R`
  Descompactação 1-por-1 em diretório temporário (apagando CSV após converter), leitura DuckDB `latin-1` com tipagem explícita (`VARCHAR`), normalização de datas sentinelas e capital social, escrita Parquet ZSTD particionada por `uf` (Estabelecimentos) e por bloco (Empresas, Sócios, Simples, Auxiliares).
- #### [NEW] `data/reference/tom_ibge.csv` + script reprodutível de geração
  Tabela versionada `TOM/SIAFI (4 dígitos) → IBGE (7 dígitos) + nome oficial + UF`, validando 100% de cobertura dos municípios presentes na `2026-12`.
- #### [NEW] `tests/testthat/test-bronze.R`
  Testes automatizados sobre o parser `latin1`, preservação de zeros à esquerda e cobertura `TOM → IBGE`.

---

### Parte 3 — Camada Silver (Contratos, Funil de E-mail e Geocodificação CNEFE) ✅ implementada
Qualidade contratual, higienização massiva em SQL + validação de domínios únicos e geocodificação local em escala.

- #### [NEW] `R/03_validate_contracts.R`
  Agente `{pointblank}` operando de forma **lazy sobre DuckDB** (sem puxar tabelas para a RAM): unicidade de chave, domínios válidos, quarentena explícita das anomalias conhecidas (CNAE `8888888`, datas futuras/pré-1900, motivo `32`).
- #### [NEW] `R/04_sanitize_emails.R`
  Funil completo: limpeza/regex e `n_raizes_por_email` no DuckDB SQL → extração de domínios únicos → validação em R (`{punycoder}` + DNS/DoH com concorrência controlada + cache Parquet com TTL) → cruzamento com blocklists abertas (descartáveis + role-based + allowlist).
- #### [NEW] `R/05_sanitize_geocode.R`
  Pré-limpeza de CEP/strings no DuckDB → deduplicação de endereços por UF → `{geocodebr}` (CNEFE local) por UF com logging de tempo e distribuição de `precisao`/`desvio_metros` → `JOIN` de volta nos estabelecimentos.
  *Validação em 2 degraus:* primeiro UF piloto (`DF`), depois execução completa das 27 UFs com benchmark real gravado.
- #### [NEW] `_targets.R`
  Pipeline completo conectando Bronze → Contratos → Silver com `format = "file"` e branching dinâmico por UF.

---

### Parte 4 — Rodar do Zero em Outra Máquina (pré-requisito) ✅ implementada
Antes de qualquer recurso novo, alguém que clone o repo precisa conseguir executá-lo.

Teste de 2026-12-25 num clone limpo, na mesma máquina: `pilot` completo e as 27 UFs geocodificadas em um único `tar_make()`. Ainda não testado: `renv::restore()`, download dos ZIPs nacionais, CNEFE e listas de domínios sem cópia prévia (só os 6 auxiliares foram baixados), consulta DNS do `full` sem cache e outra máquina ou sistema.

- #### [MODIFY] `_targets.R`
  Hoje (pela leitura do código, sem execução em máquina limpa) o pipeline não baixa os arquivos nem resolve `"latest"`: procura `raw/latest` e falha. Adicionar targets que usem `rfb_webdav_resolve_competencia()` → `rfb_webdav_list_files()` → `rfb_webdav_download()` antes da Bronze.
- #### [MODIFY] `_targets.R`: um processo R novo por UF no geocoding
  `geocodebr::geocode()` abre um `callr::r()` a partir do processo que o chama, e o `tar_make()` roda as branches em sequência num mesmo processo. Na Fase 3, esse processo filho caiu depois de cerca de 5 UFs (relato do autor, não reproduzido nesta revisão); no `pilot` o problema não aparece. Executar cada UF em um processo próprio (ex.: `rfb_geocode_uf()` dentro de `callr::r()`, abrindo a conexão DuckDB no filho).
- #### [MODIFY] `config.yml`, `R/05_sanitize_geocode.R`
  `warehouse_dir` padrão relativo (`data/warehouse`), com `D:/...` apenas como sobrescrita local; limites de memória e threads compatíveis com máquinas menores; remover os blocos `ollama` e `huggingface`.
- #### [NEW] `README.md`
  O que o repo entrega, requisitos de disco/RAM, como rodar o perfil `pilot` e o que cada coluna de saída significa.

**Pronto quando:** um clone novo, com `warehouse_dir` vazio e perfil `pilot` (`DF`), executa `targets::tar_make()` até o fim sem passo manual. Registrar o que é baixado mesmo no piloto (os ZIPs da RFB são nacionais). No perfil `full`, as 27 UFs terminam em um único `tar_make()`, sem reinício manual.

---

### Parte 5 — Confiança de Contato (determinística) ✅ implementada e validada (`n = 260`)
Ajustes de 2026-12-25: `parcial` exige a mesma pessoa em pelo menos metade das empresas; celulares ganham o nono dígito; números começados em 0 ou 1 são rejeitados; `telefone_2` conta no compartilhamento; amostra cega estratificada por classe, origem e tamanho com métricas ponderadas. **Validação concluída (`n = 260` rotulados, `40` `incerto`, 100% de cobertura dos estratos; pré-rotulagem cega assistida por modelo + revisão manual):** corte padrão de `is_provavel_contador` / `is_provavel_contador_tel` alterado de `15` para **`10`** (precisão **93,79%**, recall **44,61%**, F1 **0,6046**, FPR **0,31%**). Em `origem_socio = 'titular'`, `terceiro_provavel` teve precisão **3,67%** / FPR **46,79%**, confirmando que não deve ser usado isoladamente. Métricas registradas no [README.md](README.md). Na `2026-12` (Brasil): 57,9 milhões de telefones válidos, 36,2 milhões deles celulares, e 10,7 milhões de contatos compartilhados.

Na `2026-12`, entre os 28,95 milhões de estabelecimentos ativos, 97,3% têm telefone e 90,2% têm e-mail.

- #### [NEW] `R/04b_sanitize_phones.R`
  Normalizar DDD + número, marcar números de preenchimento (ex.: `00000000`) e calcular `n_raizes_por_telefone`.
  *Ponto de partida medido:* 29,8% dos ativos com telefone dividem o número com outra raiz de CNPJ e 14,1% com 15 ou mais (preenchimentos ainda não separados).
- #### [NEW] `R/04c_shared_contact.R`
  Para todo e-mail ou telefone compartilhado, cruzar os sócios das raízes (`nome_socio` + `cnpj_cpf_socio` mascarado), somando o titular dos Empresários Individuais, e gravar `tipo_compartilhamento`: `grupo` (sócio comum a todas), `parcial`, `terceiro_provavel` (nenhum sócio em comum) ou `indeterminado` (menos de duas raízes com sócios registrados).
  *Medido em cerca de 961 mil e-mails da zona cinzenta (ativos):* 25,3% `grupo`, 6,9% `parcial`, 17,9% `terceiro_provavel`, 49,8% `indeterminado`.
  **Titular como sócio (`natureza_juridica = '2135'`):** essas empresas não aparecem em `Socios*.zip`, e 91,1% dos `indeterminado` têm ao menos uma delas. Usar o titular de `empresas.razao_social` (sem o prefixo numérico; quando houver CPF no fim, comparar os dígitos 4 a 9 com os do sócio). O CPF serve só para o cruzamento em memória e não é gravado na Silver nem na Gold.
  *Medido com o fallback:* 28,8% `grupo`, 7,1% `parcial`, 58,6% `terceiro_provavel`, 5,5% `indeterminado`.
  *Cuidado:* 81,9% dos antigos `indeterminado` viraram `terceiro_provavel`. Dois titulares diferentes quase nunca têm "sócio" em comum, então familiares que dividem um contato caem aqui, assim como nomes grafados de formas diferentes. Gravar `origem_socio` (`qsa` ou `titular`) e validar as duas origens separadamente.
- #### [NEW] Validação com casos rotulados
  Amostra estratificada de cerca de 300 contatos compartilhados (por classe e por `origem_socio`), rotulada à mão como contador/terceiro ou grupo. Medir precisão, recall e F1 e escolher o corte de `is_provavel_contador` (hoje 15, arbitrário) pela taxa máxima de falso positivo aceita. A amostra contém dados pessoais: fica no `warehouse_dir`, nunca no Git.

**Pronto quando:** testes com fixtures cobrem as quatro classes e o README publica precisão e recall medidos, com o tamanho da amostra.

---

### Parte 6 — Camada Gold Consultável e LGPD ✅ implementada
Hoje os sinais de e-mail e de localização estão em Parquets separados do cadastro. O usuário precisa de uma tabela única e de uma função para consultá-la.

*Medido na `2026-12` (2026-12-26, pós-auditoria LGPD):* `74.791.846` linhas em 28 partições (`27` UFs + `EX`, `59` colunas contando `uf`), `6,26 GB` em Parquet ZSTD, gerada em `11 min 38 s` (`698,4 s`, com sharding `chunk_rows = 4000000L`, `SP` em 6 shards levou `108,7 s`; antes de cobrir os campos de endereço eram `7 min 59 s`), zero fan-out após deduplicar 1 `cnpj_basico` fantasma (`08314885`, `natureza_juridica = '0000'`) presente em `Empresas*.zip`. Staging atômico com verificação independente por módulo 11 de CPF: `n_cpf_exposed_razao = 0`, `n_cpf_exposed_fantasia = 0`, `n_cpf_exposed_email = 0`, `n_cpf_exposed_endereco = 0` (`3.514` e-mails anulados pela regra de CPF válido; `[CPF_REDACTED]` em `18.654.381` razões sociais, `14.950` nomes fantasia, `341` complementos, `88` logradouros e `8` bairros). As expressões de CPF só rodam em textos com 11 dígitos ou mais: sem esse filtro a Gold levava `1 h 53 min`. Smoke test de `rfb_buscar()` com `municipio = "BRASILIA"` (sem acento): `3.454` sem filtros extras, `1.145` com `precisao_min = "logradouro"` (também com `mascarar_contadores = TRUE`) e `1.065` com `excluir_contadores = TRUE`. Ainda pendente de validação com usuário externo.

- #### [NEW] `R/06_gold.R`
  Uma linha por estabelecimento, particionada por `uf`: CNPJ, razão social mascarada (MEI/EI), nome fantasia, situação, datas, CNAE principal com descrição, porte, natureza jurídica, Simples/MEI, município, bairro, `lat`/`lon`, `precisao`, `desvio_metros`, `cod_setor`, telefone e e-mail com seus alertas, `competencia_rfb` e `ingested_at`. Aplicar a tabela `opt_out`.
- #### [NEW] `rfb_buscar()` + `examples/`
  Filtro por UF, município, CNAE e situação, devolvendo `data.frame` ou exportando CSV/Parquet. A consulta não pode estourar a RAM: com `output_path`, o DuckDB grava direto no arquivo (`COPY ... TO`); sem ele, contar antes de `collect()` e respeitar `limit` (padrão com aviso quando o resultado for truncado). Exemplos com perguntas reais (ex.: "restaurantes ativos abertos nos últimos 12 meses em um município, com localização confiável").

**Pronto quando:** pelo menos uma pessoa que usa a base, além do autor, responde uma pergunta própria seguindo só o README; zero CPFs válidos expostos em nomes, e-mail e endereço na Gold.

---

### Parte 7 — Comparação entre Competências ✅ implementada
- O WebDAV lista 44 competências, de `2023-05` a `2026-12` (conferido em 2026-12-25), então o primeiro teste real é `2026-11` × `2026-12`. Como a RFB não garante essa retenção, arquivar cada competência processada.
- Antes de comparar meses distantes, conferir se o layout dos arquivos mudou entre eles.
- #### [NEW] `R/07_diff_competencias.R`
  Aberturas, baixas, mudanças de situação, endereço, CNAE e contato, e entrada ou saída de sócios entre duas competências, com recorte por uma lista de CNPJs (acompanhamento de clientes ou fornecedores).

*Medido na `2026-11` × `2026-12` (2026-12-25):* `28.654.378` ativos + `491.168` entradas (`406.156` aberturas + `85.012` reativações) − `193.865` saídas (`182.023` baixas + `11.842` outras inativações + `0` removidos) = `28.951.681` ativos (`reconciliacao_ok = TRUE`). Alterações: `314.422` situação, `8.716` UF, `123.197` endereço, `89.024` CNAE, `100.428` contato (`938.938` eventos no total). Sócios: `227.738` entradas, `76.496` saídas, `14.354` mudanças de qualificação. Tempo: `263,68 s` (`4 min 24 s`, `19` shards estab + `8` sócios), `27,65 MB` ZSTD. Watchlist de 500 CNPJs do DF: `12,47 s` (`reconciliacao_ok = TRUE`). Com filtro de UF, mudanças de estado entram na conta como transferências (`ufs = "DF"`, 2026-12-26: `322` entradas, `272` saídas, `reconciliacao_ok = TRUE`). Justificativa empírica da não adoção de ML/LLM registrada no [README.md](README.md).

**Pronto quando:** o diff entre duas competências reais fecha a conta (`ativos anteriores + entradas − saídas = ativos atuais`).

---

## Fora do Escopo por Enquanto

Só voltam se um usuário pedir: enriquecimento com `{censobr}`, índice H3, métricas e grafos societários com `{tidygraph}`, modelo preditivo de baixa de empresas, publicação de agregados no HuggingFace e módulos com LLM.

---

## Verification Plan

### Automated Tests (a cada parte)
```powershell
& 'C:\Program Files\R\R-4.6.1\bin\Rscript.exe' -e "pkgload::load_all(); testthat::test_local()"
```
- **Parte 1:** validação de CNPJ alfanumérico (casos oficiais RFB + inválidos), máscara de CPF em MEI, parser de fixtures `latin1`.
- **Parte 2:** contagem de linhas/colunas dos Parquets da `2026-12` vs. manifesto, ausência de corrupção de encoding/aspas/zeros à esquerda, 100% de match `TOM → IBGE` nos municípios ativos.
- **Parte 3:** relatório `{pointblank}` sem falhas críticas, métricas de redução por deduplicação, benchmark real na UF piloto `DF` antes do full Brasil.
- **Parte 4:** execução ponta a ponta do perfil `pilot` a partir de um `warehouse_dir` vazio.
- **Parte 5:** fixtures de telefone e das quatro classes de compartilhamento; precisão/recall na amostra rotulada.
- **Parte 6:** verificação anti-vazamento PII/LGPD (zero CPFs válidos expostos em nomes, e-mail e endereço; zero dados brutos no `git status`); contagem de linhas da Gold igual à da Bronze menos `opt_out`.
- **Parte 7:** conciliação de estoque entre duas competências.

### Manual Verification
- Rotular a amostra da Parte 5.
- Observar uma pessoa de fora usando o `rfb_buscar()` na Parte 6.
