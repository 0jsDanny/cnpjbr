# Exemplo: restaurantes ativos abertos nos últimos 12 meses em Brasília (DF).
# Mostra explicitamente o impacto de cada filtro (sem filtros extras -> precisão
# geográfica -> mascarar vs. excluir contatos de prováveis contadores).

pkgload::load_all(quiet = TRUE)

data_corte <- seq(Sys.Date(), by = "-12 months", length.out = 2L)[2L]

# 1. Base sem filtros extras (note que `municipio` ignora acentos e caixa)
base_df <- rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = data_corte,
  limit = 10000L
)

# 2. Com precisão geográfica até logradouro (reduz casos rurais/sem número no CNEFE)
geo_df <- rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = data_corte,
  precisao_min = "logradouro",
  limit = 10000L
)

# 3a. Mantendo a empresa, mas anulando apenas o e-mail/telefone de contador
mascarado_df <- rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = data_corte,
  precisao_min = "logradouro",
  mascarar_contadores = TRUE,
  limit = 10000L
)

# 3b. Excluindo a linha inteira quando o contato é de provável contador
sem_contador_df <- rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = data_corte,
  precisao_min = "logradouro",
  excluir_contadores = TRUE,
  limit = 10000L
)

message(sprintf("Sem filtros extras:                 %d", attr(base_df, "n_total")))
message(sprintf("Só precisao_min = 'logradouro':     %d", attr(geo_df, "n_total")))
message(sprintf("Logradouro + mascarar_contadores:   %d (empresas mantidas)", attr(mascarado_df, "n_total")))
message(sprintf("Logradouro + excluir_contadores:    %d (linhas removidas)", attr(sem_contador_df, "n_total")))

# 4. Exportação direta para Parquet via DuckDB (sem carregar tudo na RAM)
cfg <- rfb_load_config()
out_file <- file.path(cfg$warehouse_dir, "exports", "restaurantes_df.parquet")
rfb_buscar(
  uf = "DF",
  municipio = "BRASILIA",
  cnae = "56112",
  situacao = "02",
  data_inicio_min = data_corte,
  precisao_min = "logradouro",
  mascarar_contadores = TRUE,
  output_path = out_file
)
message("Exportado para: ", out_file)
