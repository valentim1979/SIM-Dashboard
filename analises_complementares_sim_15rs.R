# =============================================================================
# ANÁLISES DESCRITIVAS COMPLEMENTARES — SIM | 15ª RS
# Seção de Vigilância Epidemiológica — SCVGE | 15ª RS — Maringá/PR
# =============================================================================
# Pré-requisito: rodar indicadores_sim_15rs.R primeiro.
# Os objetos sim_nf, sim_base, tab_pop, correspondencia, ind_completude,
# n_total e dir_saida devem estar no ambiente.
#
# Análises implementadas:
#   A1. Taxa de mortalidade padronizada por idade — método direto
#   A2. APVP — Anos Potenciais de Vida Perdidos (por causa, sexo, município)
#   A3. RMP  — Razão de Mortalidade Padronizada por município
#   A4. Razão Masculino/Feminino por capítulo CID
#   A5. Score de completude agregado por município
#   A6. Tendência temporal com VPAM (1979–ANO_FIM)
#       Nomes dos arquivos:
#         1979–1998 → DO[XX].dbc        ex: DO79.dbc, DO98.dbc
#         1999+     → DOPR[XXXX].dbc    ex: DOPR1999.dbc, DOPR2025.dbc
# =============================================================================

# -----------------------------------------------------------------------------
# 0. CONFIGURAÇÕES
# -----------------------------------------------------------------------------

# ── Verificar pré-requisitos ──────────────────────────────────────────────────
objetos_necessarios <- c("sim_nf", "sim_base", "tab_pop", "correspondencia",
                         "ind_completude", "n_total", "dir_saida", "ANO",
                         "municipios_15rs_cod6")
ausentes_env <- objetos_necessarios[!sapply(objetos_necessarios, exists)]
if (length(ausentes_env) > 0)
  stop("Objetos ausentes no ambiente — rode indicadores_sim_15rs.R primeiro: ",
       paste(ausentes_env, collapse = ", "))

# ── Pacotes ───────────────────────────────────────────────────────────────────
pkgs <- c("dplyr", "tidyr", "ggplot2", "scales", "patchwork",
          "openxlsx", "stringr", "read.dbc", "segmented")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    message("Instalando pacote: ", p)
    install.packages(p, quiet = TRUE)
  }
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}
# Garante que select, filter e rename usam dplyr
select <- dplyr::select
filter <- dplyr::filter
rename <- dplyr::rename

# ── Configurações de análise ──────────────────────────────────────────────────

# Idade de referência para cálculo do APVP
APVP_LIMITE <- 70           # anos — ajuste se necessário (comuns: 65, 70, 75)

# Intervalo para análise de tendência temporal
ANO_SERIE_INICIO <- 1996    # 1996: início CID-10 no SIM. Para total all-cause: use 1979
ANO_SERIE_FIM    <- ANO     # vem do script principal

# Diretório dos arquivos DBC históricos
# Ajuste para o caminho real onde estão os arquivos de todos os anos
DIR_DBC_HISTORICO <- "/Users/valentimsalajunior/Documents/DBF_SIM"

# Arquivo CSV com população histórica por município e ano (opcional)
# Formato: ano (int), codigo_datasus (char 6 dig), populacao (num)
# Se NULL: tendência calculada sobre contagem absoluta (N de óbitos)
CAMINHO_POP_HISTORICA <- NULL
# Exemplo: "/Users/valentimsalajunior/Documents/SIM-Dashboard/populacao_historica.csv"

# ── Cores e tema (reutilizados do script principal) ───────────────────────────
if (!exists("cor_primaria")) {
  cor_primaria <- "#004561"
  cor_sec      <- "#1C7685"
  cor_destaque <- "#FF6F31"
  cor_masc     <- "#2980B9"
  cor_fem      <- "#C0392B"
}

if (!exists("tema_base")) {
  tema_base <- theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 12, hjust = 0,
                                      color = cor_primaria),
      plot.subtitle    = element_text(size = 9, color = "grey45", hjust = 0,
                                      margin = margin(b = 8)),
      plot.caption     = element_text(size = 7.5, color = "grey55", hjust = 0,
                                      lineheight = 1.3, margin = margin(t = 10)),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.text          = element_text(size = 9),
      plot.margin        = margin(14, 14, 14, 14)
    )
}

rodape_comp <- paste0("Fonte: SIM/DATASUS, ", ANO,
                      " | Elaboração: SCVGE — 15ª RS")

salvar_comp <- function(g, nome, w = 12, h = 7) {
  arq <- file.path(dir_saida, paste0(nome, "_", ANO, ".png"))
  ggsave(arq, g, width = w, height = h, dpi = 200, bg = "white")
  message("Salvo: ", arq)
}

# -----------------------------------------------------------------------------
# FUNÇÕES AUXILIARES
# -----------------------------------------------------------------------------

# Reutiliza calcular_idade_anos e faixa_etaria do script principal
# (já devem estar no ambiente)

# Nível das faixas etárias (deve ser consistente com o script principal)
niveis_faixa_et <- c("< 1 ano", "1–4 anos", "5–14 anos",
                     "15–29 anos", "30–49 anos", "50–59 anos",
                     "60–69 anos", "70–79 anos", "80 anos e mais")

# População-padrão: Brasil — Censo IBGE 2010
# Proporções por faixa etária (método direto de padronização)
# Excluída categoria "Ignorada" — óbitos sem idade não entram na padronização
pop_padrao_br2010 <- c(
  "< 1 ano"       = 0.0160,
  "1–4 anos"      = 0.0630,
  "5–14 anos"     = 0.1650,
  "15–29 anos"    = 0.2600,
  "30–49 anos"    = 0.2620,
  "50–59 anos"    = 0.0980,
  "60–69 anos"    = 0.0670,
  "70–79 anos"    = 0.0390,
  "80 anos e mais"= 0.0270
)
# Confirma soma ≈ 1
stopifnot(abs(sum(pop_padrao_br2010) - 1) < 0.01)

# Constrói caminho do arquivo DBC conforme convenção de nome histórica
construir_caminho_dbc <- function(ano, dir_base) {
  if (ano <= 1998) {
    # Formato antigo: DO + 2 últimos dígitos do ano
    sufixo  <- formatC(ano %% 100, width = 2, flag = "0")
    arquivo <- paste0("DO", sufixo, ".dbc")
  } else {
    # Formato atual: DOPR + 4 dígitos do ano
    arquivo <- paste0("DOPR", ano, ".dbc")
  }
  file.path(dir_base, arquivo)
}

# Normalização de nomes (replicada do script principal para uso interno)
normalizar_nome <- function(x) {
  x <- chartr(
    "ÀÁÂÃÄÅàáâãäåÈÉÊËèéêëÌÍÎÏìíîïÒÓÔÕÖòóôõöÙÚÛÜùúûüÇçÑñ",
    "AAAAAAaaaaaaeeeeeeeeiiiiiiiioooooooooouuuuuuuuccnn",
    x
  )
  toupper(trimws(gsub("\\s+", " ", gsub("'|-", " ", x))))
}

# =============================================================================
# A1. TAXA DE MORTALIDADE PADRONIZADA POR IDADE — MÉTODO DIRETO
# =============================================================================
# Requer:
#   - Denominador populacional por faixa etária por município (tab_pop_faixa)
#   - Se não disponível: padronização aplicada apenas ao total da 15ª RS

message("\n── A1: Taxa padronizada por idade ───────────────────────────────────")

# ── A1a: Taxa padronizada total da 15ª RS ─────────────────────────────────────

# Numerador: óbitos por faixa etária
obitos_faixa <- sim_nf %>%
  filter(as.character(faixa_et) %in% niveis_faixa_et) %>%
  count(faixa_et, name = "n_obitos") %>%
  mutate(faixa_et = as.character(faixa_et))

# Denominador: população total por faixa — estimada pelo peso da pop-padrão
# aplicado sobre a população total da 15ª RS
pop_total_15rs <- sum(tab_pop$populacao_2025)

pop_faixa_estimada <- tibble(
  faixa_et    = names(pop_padrao_br2010),
  pop_faixa   = pop_padrao_br2010 * pop_total_15rs
)

# Taxa específica por faixa e cálculo da taxa padronizada
ind_taxa_padronizada_15rs <- obitos_faixa %>%
  left_join(pop_faixa_estimada, by = "faixa_et") %>%
  mutate(
    taxa_especifica    = n_obitos / pop_faixa * 100000,
    peso_padrao        = pop_padrao_br2010[faixa_et],
    contribuicao_pad   = taxa_especifica * peso_padrao
  )

taxa_pad_total <- sum(ind_taxa_padronizada_15rs$contribuicao_pad, na.rm = TRUE)
taxa_bruta_total <- n_total / pop_total_15rs * 100000

ind_taxa_pad_resumo <- tibble(
  Indicador  = c("Taxa bruta de mortalidade (por 100 mil hab.)",
                 "Taxa padronizada por idade — método direto (por 100 mil hab.)",
                 "Referência: Censo IBGE 2010 (população-padrão)"),
  Valor      = c(round(taxa_bruta_total, 1),
                 round(taxa_pad_total, 1),
                 NA_real_)
)

message("Taxa bruta 15ª RS:        ", round(taxa_bruta_total, 1), " por 100 mil")
message("Taxa padronizada 15ª RS:  ", round(taxa_pad_total, 1),   " por 100 mil")

# ── A1b: Taxa padronizada por município ───────────────────────────────────────
# Nota: usa distribuição etária estimada (pop-padrão × pop total municipal)
# Para precisão máxima, forneça CAMINHO_POP_HISTORICA com dados por faixa etária

ind_taxa_pad_municipios <- sim_nf %>%
  filter(as.character(faixa_et) %in% niveis_faixa_et) %>%
  count(CODMUNRES, faixa_et, name = "n_obitos") %>%
  left_join(correspondencia %>% select(codigo_datasus, NM_MUN, populacao_2025),
            by = c("CODMUNRES" = "codigo_datasus")) %>%
  mutate(
    pop_faixa        = pop_padrao_br2010[as.character(faixa_et)] * populacao_2025,
    taxa_especifica  = n_obitos / pop_faixa * 100000,
    peso_padrao      = pop_padrao_br2010[as.character(faixa_et)],
    contribuicao_pad = taxa_especifica * peso_padrao
  ) %>%
  group_by(CODMUNRES, NM_MUN, populacao_2025) %>%
  summarise(
    n_obitos         = sum(n_obitos),
    taxa_bruta       = round(sum(n_obitos) / first(populacao_2025) * 100000, 1),
    taxa_padronizada = round(sum(contribuicao_pad, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(
    diferenca_pad_bruta = round(taxa_padronizada - taxa_bruta, 1)
  ) %>%
  arrange(desc(taxa_padronizada))

message("Municípios com taxa padronizada calculada: ", nrow(ind_taxa_pad_municipios))

# =============================================================================
# A2. APVP — ANOS POTENCIAIS DE VIDA PERDIDOS
# =============================================================================
# Referência: APVP_LIMITE (padrão: 70 anos)
# Fórmula: APVP_individual = max(APVP_LIMITE - idade_ao_obito, 0)

message("\n── A2: APVP (Anos Potenciais de Vida Perdidos) ──────────────────────")

# Óbitos com idade conhecida e abaixo do limite de referência
sim_apvp <- sim_nf %>%
  filter(!is.na(idade_anos), idade_anos < APVP_LIMITE) %>%
  mutate(apvp_ind = APVP_LIMITE - idade_anos)

# APVP total
apvp_total <- sum(sim_apvp$apvp_ind)
n_apvp     <- nrow(sim_apvp)
apvp_medio <- round(apvp_total / n_apvp, 1)

# ── APVP por capítulo CID ─────────────────────────────────────────────────────

apvp_por_capitulo <- sim_apvp %>%
  count(capitulo_nome, wt = apvp_ind, name = "apvp")

n_por_capitulo <- sim_apvp %>%
  count(capitulo_nome, name = "n_obitos")

ind_apvp_capitulo <- apvp_por_capitulo %>%
  left_join(n_por_capitulo, by = "capitulo_nome") %>%
  mutate(prop_apvp = round(apvp / sum(apvp) * 100, 1)) %>%
  arrange(desc(apvp))

# ── APVP por sexo ─────────────────────────────────────────────────────────────
ind_apvp_sexo <- sim_apvp %>%
  filter(sexo_label %in% c("Masculino", "Feminino")) %>%
  group_by(sexo_label) %>%
  summarise(
    n_obitos_prematuros = n(),
    apvp                = sum(apvp_ind),
    apvp_medio          = round(mean(apvp_ind), 1),
    .groups = "drop"
  ) %>%
  mutate(prop_apvp = round(apvp / sum(apvp) * 100, 1))

# ── APVP por grupo de causa ───────────────────────────────────────────────────
ind_apvp_grupo <- sim_apvp %>%
  count(grupo_mapa, wt = apvp_ind, name = "apvp") %>%
  mutate(prop_apvp = round(apvp / sum(apvp) * 100, 1)) %>%
  arrange(desc(apvp))

# ── APVP por município ────────────────────────────────────────────────────────
ind_apvp_municipio <- sim_apvp %>%
  group_by(CODMUNRES) %>%
  summarise(
    n_obitos_prematuros = n(),
    apvp                = sum(apvp_ind),
    apvp_medio          = round(mean(apvp_ind), 1),
    .groups = "drop"
  ) %>%
  left_join(correspondencia %>% select(codigo_datasus, NM_MUN, populacao_2025),
            by = c("CODMUNRES" = "codigo_datasus")) %>%
  mutate(
    taxa_apvp_100mil = round(apvp / populacao_2025 * 100000, 1)
  ) %>%
  arrange(desc(taxa_apvp_100mil))

# ── Ranking: comparação top20 óbitos vs. top20 APVP ──────────────────────────
# Mostra causas que mudam de posição entre os dois rankings
top20_obitos_rank <- sim_nf %>%
  count(codigo3, descricao, name = "n_obitos") %>%
  arrange(desc(n_obitos)) %>%
  slice_head(n = 20) %>%
  mutate(rank_obitos = row_number())

top20_apvp_rank <- sim_apvp %>%
  count(codigo3, descricao, wt = apvp_ind, name = "apvp") %>%
  arrange(desc(apvp)) %>%
  slice_head(n = 20) %>%
  mutate(rank_apvp = row_number())

ind_ranking_comparado <- full_join(top20_obitos_rank, top20_apvp_rank,
                                   by = c("codigo3", "descricao")) %>%
  mutate(
    variacao_rank = rank_apvp - rank_obitos,
    em_ambos      = !is.na(rank_obitos) & !is.na(rank_apvp)
  ) %>%
  arrange(coalesce(rank_apvp, rank_obitos))

message("APVP total (limite ", APVP_LIMITE, " anos): ", format(apvp_total, big.mark = "."))
message("N óbitos prematuros:      ", format(n_apvp, big.mark = "."))
message("APVP médio por óbito:     ", apvp_medio, " anos")

# =============================================================================
# A3. RMP — RAZÃO DE MORTALIDADE PADRONIZADA POR MUNICÍPIO
# =============================================================================
# Compara óbitos observados por município com os esperados
# (taxa da 15ª RS aplicada à população municipal)

message("\n── A3: RMP por município ────────────────────────────────────────────")

# Taxa de mortalidade da 15ª RS como referência
taxa_ref_15rs <- n_total / sum(tab_pop$populacao_2025) * 100000

ind_rmp_municipio <- ind_taxa_pad_municipios %>%
  mutate(
    obitos_esperados = round(populacao_2025 * taxa_ref_15rs / 100000, 1),
    rmp              = round(n_obitos / obitos_esperados, 2),
    interpretacao    = case_when(
      rmp > 1.10  ~ "Excesso de mortalidade (RMP > 1,10)",
      rmp < 0.90  ~ "Déficit de mortalidade (RMP < 0,90)",
      TRUE        ~ "Dentro do esperado (0,90–1,10)"
    )
  ) %>%
  select(Municipio = NM_MUN, Codigo = CODMUNRES, Populacao = populacao_2025,
         N_observado = n_obitos, N_esperado = obitos_esperados,
         RMP = rmp, Interpretacao = interpretacao,
         Taxa_bruta = taxa_bruta, Taxa_padronizada = taxa_padronizada) %>%
  arrange(desc(RMP))

message("Municípios com excesso de mortalidade (RMP > 1,10): ",
        sum(ind_rmp_municipio$RMP > 1.10))
message("Municípios com déficit (RMP < 0,90): ",
        sum(ind_rmp_municipio$RMP < 0.90))

# =============================================================================
# A4. RAZÃO MASCULINO / FEMININO POR CAPÍTULO CID
# =============================================================================

message("\n── A4: Razão M/F por capítulo CID ───────────────────────────────────")

ind_razao_mf <- sim_nf %>%
  filter(sexo_label %in% c("Masculino", "Feminino")) %>%
  count(capitulo_nome, sexo_label, name = "n") %>%
  pivot_wider(names_from = sexo_label, values_from = n, values_fill = 0) %>%
  mutate(
    razao_mf    = round(Masculino / pmax(Feminino, 1), 2),
    total       = Masculino + Feminino,
    prop_masc   = round(Masculino / total * 100, 1),
    predominio  = case_when(
      razao_mf >= 2.0 ~ "Forte predomínio masculino (≥ 2,0)",
      razao_mf >= 1.5 ~ "Predomínio masculino (1,5–1,9)",
      razao_mf >= 1.1 ~ "Leve predomínio masculino (1,1–1,4)",
      razao_mf <= 0.9 ~ "Predomínio feminino (< 0,9)",
      TRUE            ~ "Sem diferença relevante (0,9–1,1)"
    )
  ) %>%
  arrange(desc(razao_mf))

# Razão M/F por grupo de causa (mais agregado)
ind_razao_mf_grupo <- sim_nf %>%
  filter(sexo_label %in% c("Masculino", "Feminino")) %>%
  count(grupo_mapa, sexo_label, name = "n") %>%
  pivot_wider(names_from = sexo_label, values_from = n, values_fill = 0) %>%
  mutate(razao_mf = round(Masculino / pmax(Feminino, 1), 2),
         total    = Masculino + Feminino) %>%
  arrange(desc(razao_mf))

message("Capítulo com maior razão M/F: ",
        ind_razao_mf$capitulo_nome[1], " (",
        ind_razao_mf$razao_mf[1], ")")

# =============================================================================
# A5. SCORE DE COMPLETUDE AGREGADO POR MUNICÍPIO
# =============================================================================
# Pesos por importância epidemiológica do campo
# Campos essenciais têm peso maior

message("\n── A5: Score de completude por município ────────────────────────────")

pesos_completude <- c(
  CAUSABAS   = 3.0,   # essencial — causa básica
  DTOBITO    = 2.5,   # essencial — data do óbito
  CODMUNRES  = 2.5,   # essencial — município
  SEXO       = 1.5,   # importante
  TIPOBITO   = 1.5,   # importante
  LOCOCOR    = 1.0,   # relevante
  RACACOR    = 1.0,   # relevante
  ESCFALAGR1 = 0.5,   # secundário
  ATESTANTE  = 0.5,   # secundário
  NECROPSIA  = 0.5    # secundário
)

# Score geral da 15ª RS
campos_score <- intersect(names(pesos_completude), ind_completude$Campo)
score_geral  <- ind_completude %>%
  filter(Campo %in% campos_score) %>%
  left_join(tibble(Campo = names(pesos_completude),
                   Peso  = pesos_completude), by = "Campo") %>%
  summarise(
    Score_ponderado   = round(weighted.mean(Completude_pct, Peso), 1),
    Score_simples     = round(mean(Completude_pct), 1),
    N_campos_avaliados = n()
  )

message("Score de completude ponderado (15ª RS): ", score_geral$Score_ponderado, "%")
message("Score de completude simples (15ª RS):   ", score_geral$Score_simples, "%")

# Score de completude por município
campos_mun <- intersect(c("CAUSABAS", "SEXO", "RACACOR", "LOCOCOR", "ESCFALAGR1"),
                        names(sim_base))

ind_completude_municipio <- sim_base %>%
  group_by(CODMUNRES) %>%
  summarise(
    n_registros = n(),
    across(
      all_of(campos_mun),
      ~ round(mean(!is.na(.) & as.character(.) != "" &
                   as.character(.) != "9" &
                   as.character(.) != "99") * 100, 1),
      .names = "comp_{.col}"
    ),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    score_medio = round(mean(c_across(starts_with("comp_")), na.rm = TRUE), 1)
  ) %>%
  ungroup() %>%
  left_join(correspondencia %>% select(codigo_datasus, NM_MUN),
            by = c("CODMUNRES" = "codigo_datasus")) %>%
  select(Municipio = NM_MUN, Codigo = CODMUNRES, N_registros = n_registros,
         Score_medio = score_medio, starts_with("comp_")) %>%
  arrange(Score_medio)

# =============================================================================
# A6. TENDÊNCIA TEMPORAL — VPAM (Variação Percentual Anual Média)
# =============================================================================
# Método: regressão log-linear → log(N ou taxa) ~ ano
# VPAM = (exp(coef_ano) - 1) × 100
# IC 95% pela mesma transformação
#
# Detecção de ponto de inflexão: pacote `segmented`
#   — requer mínimo de 6 pontos e variável dependente > 0
#
# CID-10 válido a partir de 1996.
# Para anos anteriores: análise apenas por N total (sem causa).

message("\n── A6: Tendência temporal (", ANO_SERIE_INICIO, "–", ANO_SERIE_FIM, ") ──")

# ── Carregamento da população histórica (se disponível) ───────────────────────
pop_hist <- NULL
if (!is.null(CAMINHO_POP_HISTORICA) && file.exists(CAMINHO_POP_HISTORICA)) {
  pop_hist <- read.csv(CAMINHO_POP_HISTORICA, encoding = "latin1",
                       colClasses = c(codigo_datasus = "character")) %>%
    filter(codigo_datasus %in% municipios_15rs_cod6) %>%
    group_by(ano) %>%
    summarise(pop_total = sum(populacao), .groups = "drop")
  message("Populacao histórica carregada: ", nrow(pop_hist), " anos")
} else {
  message("[Não verificado] Arquivo de população histórica não fornecido.")
  message("  A análise usará contagem absoluta de óbitos.")
  message("  Para taxas: defina CAMINHO_POP_HISTORICA com dados IBGE por ano.")
}

# ── Leitura e extração por ano ────────────────────────────────────────────────

# Campos mínimos necessários para a série temporal
# Arquivos antigos podem ter nomes diferentes — trata com verificação
campos_serie <- c("TIPOBITO", "CAUSABAS", "CODMUNRES", "SEXO", "IDADE", "DTOBITO")

extrair_ano <- function(ano, dir_base, municipios_alvo) {
  caminho <- construir_caminho_dbc(ano, dir_base)
  if (!file.exists(caminho)) {
    message("  [AUSENTE] ", basename(caminho))
    return(NULL)
  }
  message("  Lendo: ", basename(caminho), appendLF = FALSE)

  dados <- tryCatch({
    df <- read.dbc(caminho)
    names(df) <- toupper(names(df))
    df
  }, error = function(e) {
    message(" → ERRO: ", conditionMessage(e))
    return(NULL)
  })

  if (is.null(dados) || nrow(dados) == 0) {
    message(" → sem dados")
    return(NULL)
  }

  # Verificar campo CODMUNRES
  if (!"CODMUNRES" %in% names(dados)) {
    # Em arquivos muito antigos pode ser MUNRES ou CODMUNR
    nomes_alt <- c("MUNRES", "CODMUNR", "MUNOCOR")
    alt        <- intersect(nomes_alt, names(dados))
    if (length(alt) > 0) {
      dados <- dados %>% rename(CODMUNRES = !!alt[1])
    } else {
      message(" → sem campo de município")
      return(NULL)
    }
  }

  dados <- dados %>%
    mutate(CODMUNRES = as.character(CODMUNRES)) %>%
    filter(CODMUNRES %in% municipios_alvo)

  if (nrow(dados) == 0) {
    message(" → 0 registros para 15ª RS")
    return(NULL)
  }

  # Padronizar TIPOBITO
  tipobito_col <- if ("TIPOBITO" %in% names(dados)) as.character(dados$TIPOBITO)
                  else rep("2", nrow(dados))  # arquivos muito antigos: assume não-fetal

  # Padronizar CAUSABAS
  causabas_col <- if ("CAUSABAS" %in% names(dados)) toupper(trimws(as.character(dados$CAUSABAS)))
                  else rep(NA_character_, nrow(dados))

  # Padronizar SEXO
  sexo_col <- if ("SEXO" %in% names(dados)) as.character(dados$SEXO)
              else rep(NA_character_, nrow(dados))

  # Padronizar IDADE
  idade_col <- if ("IDADE" %in% names(dados) && exists("calcular_idade_anos")) {
                 calcular_idade_anos(dados$IDADE)
               } else {
                 rep(NA_real_, nrow(dados))
               }

  resultado <- tibble(
    ano           = ano,
    CODMUNRES     = dados$CODMUNRES,
    TIPOBITO      = tipobito_col,
    CAUSABAS      = causabas_col,
    codigo3       = substr(causabas_col, 1, 3),
    sexo          = sexo_col,
    idade_anos    = idade_col,
    valido        = !is.na(causabas_col) & causabas_col != "" & causabas_col != "*"
  ) %>%
  filter(TIPOBITO == "2", valido)   # apenas não-fetais com causa válida

  message(" → ", nrow(resultado), " óbitos não-fetais")
  resultado
}

# ── Loop de carregamento ──────────────────────────────────────────────────────
anos_serie <- ANO_SERIE_INICIO:ANO_SERIE_FIM

message("\nCarregando série ", ANO_SERIE_INICIO, "–", ANO_SERIE_FIM, ":")
lista_anos <- lapply(anos_serie, extrair_ano,
                     dir_base       = DIR_DBC_HISTORICO,
                     municipios_alvo = municipios_15rs_cod6)
names(lista_anos) <- anos_serie

# Remove anos sem dados
lista_anos_ok <- Filter(Negate(is.null), lista_anos)
anos_ok       <- as.integer(names(lista_anos_ok))
message("Anos carregados com sucesso: ", length(anos_ok))

if (length(anos_ok) < 4) {
  message("[AVISO] Menos de 4 anos disponíveis — análise de tendência não realizada.")
  serie_ok <- FALSE
} else {
  serie_ok <- TRUE
}

if (serie_ok) {

  # ── Série de N por ano ───────────────────────────────────────────────────────
  serie_total <- bind_rows(lista_anos_ok) %>%
    count(ano, name = "n_obitos")

  # Incorpora população histórica se disponível
  if (!is.null(pop_hist)) {
    serie_total <- serie_total %>%
      left_join(pop_hist, by = "ano") %>%
      mutate(taxa = n_obitos / pop_total * 100000)
  } else {
    serie_total <- serie_total %>%
      mutate(taxa = as.numeric(n_obitos))  # usa N como proxy
  }

  # ── Série por grupo de causa (CID-10: válido a partir de 1996) ───────────────
  anos_cid10 <- anos_ok[anos_ok >= 1996]
  lista_cid10 <- lista_anos_ok[as.character(anos_cid10)]

  # Aplica a tabela de lookup CID-10 (deve existir no ambiente)
  if (exists("cid10")) {
    serie_causas <- bind_rows(lista_cid10) %>%
      left_join(cid10 %>% select(codigo, grupo_mapa),
                by = c("codigo3" = "codigo")) %>%
      mutate(grupo_mapa = if_else(is.na(grupo_mapa), "Outras", grupo_mapa)) %>%
      count(ano, grupo_mapa, name = "n_obitos")
  } else {
    message("[AVISO] Objeto cid10 não encontrado — série por causa não calculada.")
    serie_causas <- NULL
  }

  # ── Série de causas evitáveis ────────────────────────────────────────────────
  if (exists("cid_evitaveis")) {
    serie_evitaveis <- bind_rows(lista_cid10) %>%
      mutate(evitavel = codigo3 %in% cid_evitaveis) %>%
      group_by(ano) %>%
      summarise(
        n_total    = n(),
        n_evitavel = sum(evitavel),
        prop_ev    = round(n_evitavel / n_total * 100, 1),
        .groups = "drop"
      )
  }

  # ── VPAM — regressão log-linear ──────────────────────────────────────────────

  calcular_vpam <- function(df, var_y = "taxa", min_pontos = 5) {
    df_ok <- df[!is.na(df[[var_y]]) & df[[var_y]] > 0, ]
    if (nrow(df_ok) < min_pontos) {
      return(tibble(vpam = NA_real_, ic_inf = NA_real_, ic_sup = NA_real_,
                    p_valor = NA_real_, tendencia = "Dados insuficientes"))
    }
    
    y_vec   <- log(df_ok[[var_y]])
    ano_vec <- df_ok$ano
    
    modelo <- lm(y_vec ~ ano_vec)
    coef_v <- coef(modelo)[["ano_vec"]]
    ic     <- tryCatch(confint(modelo)["ano_vec", ], error = function(e) c(NA, NA))
    pval   <- summary(modelo)$coefficients["ano_vec", "Pr(>|t|)"]
    
    vpam   <- round((exp(coef_v) - 1) * 100, 2)
    ic_inf <- round((exp(ic[1])  - 1) * 100, 2)
    ic_sup <- round((exp(ic[2])  - 1) * 100, 2)
    
    tendencia <- case_when(
      is.na(pval) ~ "Indeterminado",
      pval > 0.05 ~ "Estacionária (p > 0,05)",
      vpam > 0    ~ paste0("Crescente (VPAM +", vpam, "% a.a.)"),
      vpam < 0    ~ paste0("Decrescente (VPAM ", vpam, "% a.a.)"),
      TRUE        ~ "Estável"
    )
    
    tibble(vpam, ic_inf, ic_sup, p_valor = round(pval, 4), tendencia)
  }
  # VPAM total
  vpam_total <- calcular_vpam(serie_total)
  message("\nVPAM mortalidade total: ", vpam_total$tendencia)

  # VPAM por grupo de causa
  if (!is.null(serie_causas)) {
    # Incorpora população se disponível
    if (!is.null(pop_hist)) {
      serie_causas <- serie_causas %>%
        left_join(pop_hist, by = "ano") %>%
        mutate(taxa = n_obitos / pop_total * 100000)
    } else {
      serie_causas <- serie_causas %>% mutate(taxa = as.numeric(n_obitos))
    }

    vpam_causas <- serie_causas %>%
      group_by(grupo_mapa) %>%
      group_modify(~ calcular_vpam(.x)) %>%
      ungroup() %>%
      arrange(vpam)
  }

  # VPAM causas evitáveis
  if (exists("serie_evitaveis")) {
    vpam_evitaveis <- serie_evitaveis %>%
      rename(taxa = prop_ev) %>%
      calcular_vpam()
    message("VPAM causas evitáveis (%): ", vpam_evitaveis$tendencia)
  }

  # ── Detecção de ponto de inflexão (segmented) ─────────────────────────────
  detectar_inflexao <- function(df, var_y = "taxa") {
    df_ok <- df[!is.na(df[[var_y]]) & df[[var_y]] > 0, ]
    if (nrow(df_ok) < 6) return(NULL)
    
    y_vec   <- log(df_ok[[var_y]])
    ano_vec <- df_ok$ano
    
    mod_lin <- lm(y_vec ~ ano_vec)
    
    tryCatch({
      mod_seg <- segmented(mod_lin, seg.Z = ~ano_vec,
                           npsi = 1,
                           control = seg.control(quiet = TRUE))
      psi <- round(mod_seg$psi[, "Est."], 1)
      message("  Ponto de inflexão detectado: ~", psi, " (±1 ano)")
      tibble(ponto_inflexao = psi,
             ic_inf = round(mod_seg$psi[, "CI(95%).low"], 1),
             ic_sup = round(mod_seg$psi[, "CI(95%).up"],  1))
    }, error = function(e) {
      message("  Sem ponto de inflexão significativo detectado.")
      NULL
    })
  }

  message("\nDetecção de ponto de inflexão — mortalidade total:")
  inflexao_total <- detectar_inflexao(serie_total)

} # fim if(serie_ok)

# =============================================================================
# GRÁFICOS COMPLEMENTARES
# =============================================================================

message("\n── Gerando gráficos complementares ─────────────────────────────────")

# ── GA1: Taxa padronizada vs. bruta por município ─────────────────────────────
# Cria a ordem dos municípios separadamente, antes do pivot
ordem_municipios <- ind_taxa_pad_municipios %>%
  filter(!is.na(NM_MUN)) %>%
  arrange(taxa_padronizada) %>%
  pull(NM_MUN)

ga1 <- ind_taxa_pad_municipios %>%
  filter(!is.na(NM_MUN)) %>%
  pivot_longer(cols = c(taxa_bruta, taxa_padronizada),
               names_to = "tipo", values_to = "taxa") %>%
  mutate(
    tipo   = if_else(tipo == "taxa_bruta", "Taxa bruta", "Taxa padronizada"),
    NM_MUN = factor(NM_MUN, levels = ordem_municipios)
  ) %>%
  ggplot(aes(x = taxa, y = NM_MUN, color = tipo, shape = tipo)) +
  geom_point(size = 3, alpha = 0.85) +
  geom_line(aes(group = NM_MUN), color = "grey70", linewidth = 0.4) +
  scale_color_manual(values = c("Taxa bruta" = "grey50",
                                "Taxa padronizada" = cor_primaria),
                     name = NULL) +
  scale_shape_manual(values = c("Taxa bruta" = 1, "Taxa padronizada" = 16),
                     name = NULL) +
  labs(
    title    = paste0("Taxa bruta vs. padronizada por município  |  ANO = ", ANO),
    subtitle = paste0("15ª RS | SIM/DATASUS | Padronização direta — referência: Brasil/Censo 2010"),
    x        = "Taxa por 100.000 hab.", y = NULL,
    caption  = rodape_comp
  ) +
  tema_base +
  theme(legend.position = "bottom",
        panel.grid.major.x = element_line(color = "grey90"))

# ── GA2: APVP por grupo de causa ──────────────────────────────────────────────
ga2 <- ind_apvp_grupo %>%
  mutate(grupo_mapa = reorder(grupo_mapa, apvp)) %>%
  ggplot(aes(x = apvp, y = grupo_mapa)) +
  geom_col(fill = cor_primaria, alpha = 0.85, width = 0.65) +
  geom_text(aes(label = paste0(format(apvp, big.mark = "."), " (", prop_apvp, "%)")),
            hjust = -0.05, size = 3, color = "grey25") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.28)),
                     labels = label_number(big.mark = ".")) +
  labs(
    title    = paste0("APVP por grupo de causa  |  Total: ",
                      format(apvp_total, big.mark = "."), " anos"),
    subtitle = paste0("15ª RS | SIM/DATASUS, ", ANO,
                      " | Limite: ", APVP_LIMITE, " anos | N óbitos prematuros: ",
                      format(n_apvp, big.mark = ".")),
    x        = paste0("Anos Potenciais de Vida Perdidos (limite ", APVP_LIMITE, " anos)"),
    y        = NULL,
    caption  = rodape_comp
  ) +
  tema_base

salvar_comp(ga2, "ga2_apvp_grupo_causa", w = 12, h = 7)

# ── GA3: Comparação Top 20 por N de óbitos vs. por APVP ───────────────────────
ga3_obitos <- top20_obitos_rank %>%
  mutate(descricao = str_wrap(paste0(codigo3, " ", descricao), 30),
         descricao = reorder(descricao, -rank_obitos)) %>%
  ggplot(aes(x = n_obitos, y = descricao)) +
  geom_col(fill = cor_sec, alpha = 0.85, width = 0.7) +
  geom_text(aes(label = n_obitos), hjust = -0.1, size = 2.7, color = "grey25") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Ranking por N de óbitos", x = "N", y = NULL) +
  theme_minimal(base_size = 9) +
  theme(panel.grid.major.y = element_blank(), plot.margin = margin(8, 8, 8, 8))

ga3_apvp <- top20_apvp_rank %>%
  mutate(descricao = str_wrap(paste0(codigo3, " ", descricao), 30),
         descricao = reorder(descricao, -rank_apvp)) %>%
  ggplot(aes(x = apvp, y = descricao)) +
  geom_col(fill = cor_destaque, alpha = 0.85, width = 0.7) +
  geom_text(aes(label = format(apvp, big.mark = ".")),
            hjust = -0.1, size = 2.7, color = "grey25") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25)),
                     labels = label_number(big.mark = ".")) +
  labs(title = "Ranking por APVP", x = "Anos perdidos", y = NULL) +
  theme_minimal(base_size = 9) +
  theme(panel.grid.major.y = element_blank(), plot.margin = margin(8, 8, 8, 8))

ga3 <- ga3_obitos + ga3_apvp +
  plot_annotation(
    title    = paste0("Top 20 causas: N de óbitos vs. APVP  |  15ª RS, ", ANO),
    subtitle = paste0("Causas à direita no painel APVP e ausentes no painel esquerdo indicam peso em morte prematura"),
    caption  = rodape_comp,
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 12, color = cor_primaria),
      plot.subtitle = element_text(size = 9, color = "grey45"),
      plot.caption  = element_text(size = 7.5, color = "grey55")
    )
  )

salvar_comp(ga3, "ga3_top20_obitos_vs_apvp", w = 16, h = 10)

# ── GA4: RMP por município ────────────────────────────────────────────────────
ga4 <- ind_rmp_municipio %>%
  mutate(
    Municipio = reorder(Municipio, RMP),
    cor_rmp   = case_when(
      RMP > 1.10 ~ "#C0392B",
      RMP < 0.90 ~ "#27AE60",
      TRUE       ~ "#7F8C8D"
    )
  ) %>%
  ggplot(aes(x = RMP, y = Municipio, fill = cor_rmp)) +
  geom_col(width = 0.7, alpha = 0.88, show.legend = FALSE) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 0.5) +
  geom_text(aes(label = RMP), hjust = -0.1, size = 2.8, color = "grey25") +
  scale_fill_identity() +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  annotate("text", x = 1.02, y = 0.6, label = "Referência 15ª RS",
           hjust = 0, size = 2.8, color = "grey40", fontface = "italic") +
  labs(
    title    = paste0("Razão de Mortalidade Padronizada (RMP) por município  |  ANO = ", ANO),
    subtitle = paste0("15ª RS | SIM/DATASUS | Vermelho > 1,10: excesso  |  Verde < 0,90: déficit"),
    x        = "RMP (observado / esperado)", y = NULL,
    caption  = rodape_comp
  ) +
  tema_base

salvar_comp(ga4, "ga4_rmp_municipios", w = 12, h = 10)

# ── GA5: Razão M/F por grupo de causa ────────────────────────────────────────
ga5 <- ind_razao_mf_grupo %>%
  mutate(grupo_mapa = reorder(grupo_mapa, razao_mf)) %>%
  ggplot(aes(x = razao_mf, y = grupo_mapa,
             fill = razao_mf > 1)) +
  geom_col(width = 0.65, alpha = 0.88, show.legend = FALSE) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40", linewidth = 0.5) +
  geom_text(aes(label = razao_mf), hjust = -0.1, size = 3, color = "grey25") +
  scale_fill_manual(values = c("TRUE" = cor_masc, "FALSE" = cor_fem)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  annotate("text", x = 1.03, y = 0.6, label = "Paridade M = F",
           hjust = 0, size = 2.8, color = "grey40", fontface = "italic") +
  labs(
    title    = paste0("Razão Masculino/Feminino por grupo de causa  |  ANO = ", ANO),
    subtitle = "Azul = predomínio masculino  |  Vermelho = predomínio feminino",
    x        = "Razão M/F (masculino / feminino)", y = NULL,
    caption  = rodape_comp
  ) +
  tema_base

salvar_comp(ga5, "ga5_razao_mf_causas", w = 11, h = 7)

# ── GA6: APVP por município (taxa por 100 mil) ────────────────────────────────
ga6 <- ind_apvp_municipio %>%
  filter(!is.na(NM_MUN)) %>%
  mutate(NM_MUN = reorder(NM_MUN, taxa_apvp_100mil)) %>%
  ggplot(aes(x = taxa_apvp_100mil, y = NM_MUN)) +
  geom_col(fill = cor_destaque, alpha = 0.85, width = 0.72) +
  geom_text(aes(label = taxa_apvp_100mil), hjust = -0.1, size = 2.8, color = "grey25") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2)),
                     labels = label_number(big.mark = ".")) +
  labs(
    title    = paste0("Taxa de APVP por município  |  ANO = ", ANO),
    subtitle = paste0("15ª RS | SIM/DATASUS | Limite: ", APVP_LIMITE,
                      " anos | Por 100.000 hab."),
    x        = "APVP por 100.000 hab.", y = NULL,
    caption  = rodape_comp
  ) +
  tema_base

salvar_comp(ga6, "ga6_taxa_apvp_municipios", w = 12, h = 10)

# ── GA7: Tendência temporal ───────────────────────────────────────────────────
if (serie_ok) {

  # Série total
  ga7_total <- serie_total %>%
    ggplot(aes(x = ano, y = taxa)) +
    geom_line(color = cor_primaria, linewidth = 1) +
    geom_point(color = cor_primaria, size = 2.5) +
    geom_smooth(method = "lm", formula = y ~ x,
                se = TRUE, color = cor_destaque, linewidth = 0.7,
                linetype = "dashed", fill = cor_destaque, alpha = 0.08) +
    {
      if (!is.null(inflexao_total))
        geom_vline(xintercept = inflexao_total$ponto_inflexao,
                   linetype = "dotted", color = "#8E44AD", linewidth = 0.8)
    } +
    scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
    scale_y_continuous(labels = label_number(big.mark = ".")) +
    labs(
      title    = paste0("Tendência da mortalidade — 15ª RS  |  ",
                        ANO_SERIE_INICIO, "–", ANO_SERIE_FIM),
      subtitle = paste0("VPAM: ", vpam_total$tendencia,
                        " | IC 95%: ", vpam_total$ic_inf, "% a ", vpam_total$ic_sup, "%",
                        if (!is.null(inflexao_total))
                          paste0("  |  Inflexão: ~", inflexao_total$ponto_inflexao) else ""),
      x        = NULL,
      y        = if (!is.null(pop_hist)) "Taxa por 100.000 hab." else "N de óbitos",
      caption  = paste0("Fonte: SIM/DATASUS | Linha tracejada = tendência linear",
                        if (!is.null(inflexao_total)) " | Pontilhada roxa = ponto de inflexão"
                        else "")
    ) +
    tema_base +
    theme(panel.grid.major.x = element_line(color = "grey90"),
          panel.grid.major.y = element_line(color = "grey90"))

  salvar_comp(ga7_total, "ga7_tendencia_total", w = 12, h = 6)

  # Série por grupo de causa (se disponível)
  if (!is.null(serie_causas) && exists("vpam_causas")) {

    # Inclui VPAM no label de cada facet
    label_causas <- vpam_causas %>%
      transmute(grupo_mapa,
                label = paste0(grupo_mapa, "\n", tendencia))

    ga7_causas <- serie_causas %>%
      left_join(label_causas, by = "grupo_mapa") %>%
      ggplot(aes(x = ano, y = taxa, group = grupo_mapa)) +
      geom_line(color = cor_sec, linewidth = 0.8) +
      geom_point(color = cor_sec, size = 1.5) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                  color = cor_destaque, linewidth = 0.6, linetype = "dashed") +
      facet_wrap(~ label, scales = "free_y", ncol = 3) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 4)) +
      labs(
        title    = paste0("Tendência por grupo de causa — 15ª RS  |  ",
                          max(anos_cid10[1], 1996), "–", ANO_SERIE_FIM),
        subtitle = "VPAM estimada por regressão log-linear | Linha tracejada = ajuste linear",
        x        = NULL,
        y        = if (!is.null(pop_hist)) "Taxa por 100.000 hab." else "N de óbitos",
        caption  = rodape_comp
      ) +
      theme_minimal(base_size = 9) +
      theme(
        strip.text  = element_text(size = 7.5, face = "bold"),
        plot.title  = element_text(face = "bold", size = 11, color = cor_primaria),
        plot.margin = margin(10, 10, 10, 10)
      )

    salvar_comp(ga7_causas, "ga7b_tendencia_por_causa", w = 16, h = 12)
  }

  # Série evitáveis
  if (exists("serie_evitaveis")) {
    ga7_ev <- serie_evitaveis %>%
      ggplot(aes(x = ano, y = prop_ev)) +
      geom_line(color = "#27AE60", linewidth = 1) +
      geom_point(color = "#27AE60", size = 2.5) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                  color = cor_destaque, linetype = "dashed", linewidth = 0.7) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 8)) +
      labs(
        title    = paste0("Proporção de óbitos por causas evitáveis — 15ª RS  |  ",
                          max(anos_cid10[1], 1996), "–", ANO_SERIE_FIM),
        subtitle = paste0("VPAM: ", vpam_evitaveis$tendencia),
        x = NULL, y = "Proporção (%)", caption = rodape_comp
      ) +
      tema_base +
      theme(panel.grid.major.x = element_line(color = "grey90"),
            panel.grid.major.y = element_line(color = "grey90"))

    salvar_comp(ga7_ev, "ga7c_tendencia_evitaveis", w = 12, h = 6)
  }

} # fim if(serie_ok)

# =============================================================================
# EXPORTAÇÃO EXCEL COMPLEMENTAR
# =============================================================================

message("\n── Exportando Excel complementar ────────────────────────────────────")

wb2 <- createWorkbook()

estilo_cab2 <- createStyle(
  fontColour = "#FFFFFF", fgFill = "#004561",
  halign = "LEFT", textDecoration = "bold", fontSize = 10
)

add_aba2 <- function(wb, nome, dados, subtitulo = NULL) {
  if (is.null(dados) || nrow(dados) == 0) {
    dados <- data.frame(Nota = "Sem dados disponíveis para esta análise")
  }
  addWorksheet(wb, substr(nome, 1, 31))   # Excel limita a 31 chars
  linha_ini <- 1
  if (!is.null(subtitulo)) {
    writeData(wb, substr(nome, 1, 31), subtitulo, startRow = 1, startCol = 1)
    addStyle(wb, substr(nome, 1, 31),
             createStyle(textDecoration = "italic", fontColour = "#555555"),
             rows = 1, cols = 1)
    linha_ini <- 3
  }
  writeDataTable(wb, substr(nome, 1, 31), as.data.frame(dados),
                 startRow = linha_ini,
                 tableStyle = "TableStyleLight2",
                 headerStyle = estilo_cab2)
  setColWidths(wb, substr(nome, 1, 31),
               cols = seq_len(ncol(dados)), widths = "auto")
}

sub2 <- paste0("15ª RS | SIM/DATASUS | Ano: ", ANO,
               " | Elaboração: SCVGE | N não fetais = ", format(n_total, big.mark = "."))

# Resumo das novas análises
add_aba2(wb2, "Resumo — complementar",
  data.frame(
    Indicador = c(
      "Taxa bruta 15ª RS (por 100 mil hab.)",
      "Taxa padronizada 15ª RS — método direto (por 100 mil hab.)",
      "APVP total (anos perdidos)",
      "N óbitos prematuros (< 70 anos)",
      "APVP médio por óbito (anos)",
      paste0("Score completude ponderado 15ª RS (%)"),
      paste0("Score completude simples 15ª RS (%)"),
      "VPAM mortalidade total"
    ),
    Valor = c(
      round(taxa_bruta_total, 1),
      round(taxa_pad_total, 1),
      apvp_total,
      n_apvp,
      apvp_medio,
      score_geral$Score_ponderado,
      score_geral$Score_simples,
      if (serie_ok) vpam_total$tendencia else "Série não calculada"
    )
  ), sub2)

add_aba2(wb2, "A1 — Taxa padronizada municip.", ind_taxa_pad_municipios, sub2)
add_aba2(wb2, "A1 — Resumo taxa padronizada",  ind_taxa_pad_resumo,     sub2)
add_aba2(wb2, "A2 — APVP por capítulo",        ind_apvp_capitulo,       sub2)
add_aba2(wb2, "A2 — APVP por grupo causa",     ind_apvp_grupo,          sub2)
add_aba2(wb2, "A2 — APVP por sexo",            ind_apvp_sexo,           sub2)
add_aba2(wb2, "A2 — APVP por município",       ind_apvp_municipio,      sub2)
add_aba2(wb2, "A2 — Ranking N vs APVP",        ind_ranking_comparado,   sub2)
add_aba2(wb2, "A3 — RMP por município",        ind_rmp_municipio,       sub2)
add_aba2(wb2, "A4 — Razão MF por capítulo",    ind_razao_mf,            sub2)
add_aba2(wb2, "A4 — Razão MF por grupo",       ind_razao_mf_grupo,      sub2)
add_aba2(wb2, "A5 — Score completude municip.",ind_completude_municipio, sub2)

if (serie_ok) {
  add_aba2(wb2, "A6 — Série total",      serie_total,    sub2)
  add_aba2(wb2, "A6 — VPAM total",
    tibble(
      Indicador  = c("VPAM (% a.a.)", "IC 95% inferior", "IC 95% superior",
                     "p-valor", "Tendência"),
      Valor      = c(vpam_total$vpam, vpam_total$ic_inf, vpam_total$ic_sup,
                     vpam_total$p_valor, vpam_total$tendencia)
    ), sub2)

  if (!is.null(serie_causas) && exists("vpam_causas")) {
    add_aba2(wb2, "A6 — Série por causa",  serie_causas,  sub2)
    add_aba2(wb2, "A6 — VPAM por causa",   vpam_causas,   sub2)
  }
  if (exists("serie_evitaveis")) {
    add_aba2(wb2, "A6 — Série evitáveis",  serie_evitaveis, sub2)
    add_aba2(wb2, "A6 — VPAM evitáveis",
      as.data.frame(vpam_evitaveis), sub2)
  }
  if (!is.null(inflexao_total)) {
    add_aba2(wb2, "A6 — Ponto de inflexão",
      tibble(
        Indicador = c("Ponto de inflexão (ano estimado)",
                      "IC 95% inferior", "IC 95% superior"),
        Valor     = c(inflexao_total$ponto_inflexao,
                      inflexao_total$ic_inf,
                      inflexao_total$ic_sup)
      ), sub2)
  }
}

arquivo_xlsx2 <- file.path(dir_saida,
  paste0("analises_complementares_sim_15rs_", ANO, ".xlsx"))
saveWorkbook(wb2, arquivo_xlsx2, overwrite = TRUE)
message("Excel complementar salvo: ", arquivo_xlsx2)

# =============================================================================
# SUMÁRIO FINAL
# =============================================================================
cat("\n", rep("=", 65), "\n", sep = "")
cat("ANÁLISES COMPLEMENTARES SIM — 15ª RS | ANO:", ANO, "\n")
cat(rep("=", 65), "\n", sep = "")
cat(sprintf("Taxa bruta (por 100 mil):           %6.1f\n", taxa_bruta_total))
cat(sprintf("Taxa padronizada por idade:         %6.1f\n", taxa_pad_total))
cat(sprintf("APVP total (limite %d anos):       %s anos\n",
            APVP_LIMITE, format(apvp_total, big.mark = ".")))
cat(sprintf("APVP médio por óbito prematuro:    %6.1f anos\n", apvp_medio))
cat(sprintf("Score completude ponderado:         %6.1f%%\n", score_geral$Score_ponderado))
if (serie_ok) {
  cat(sprintf("VPAM mortalidade total:             %s\n", vpam_total$tendencia))
}
cat(rep("=", 65), "\n\n", sep = "")
message("Gráficos e Excel salvos em: ", dir_saida)
