#!/bin/bash
# =============================================================================
# ATUALIZAR DASHBOARD SIM — 15ª RS
# Seção de Vigilância Epidemiológica — SCVGE | 15ª RS — Maringá/PR
# =============================================================================
#
# Encadeia a execução dos 3 scripts R e publica no GitHub Pages.
#
# Uso:
#   bash atualizar_sim.sh                         # mensagem padrão
#   bash atualizar_sim.sh "Atualização abril 2025" # mensagem customizada
#   bash atualizar_sim.sh --so-r                   # só roda os scripts R (sem publicar)
#   bash atualizar_sim.sh --so-pub                 # só publica (sem rodar R)
#
# Pré-requisitos:
#   - R instalado e no PATH  (testar: Rscript --version)
#   - Quarto instalado       (testar: quarto --version)
#   - Git configurado        (testar: git status)
# =============================================================================

set -euo pipefail

# ── CONFIGURAÇÕES — ajuste se necessário ──────────────────────────────────────

# Pasta onde estão os 3 scripts R
DIR_SCRIPTS="/Users/valentimsalajunior/Documents/SIM-Dashboard"

# Pasta onde os PNGs são gerados (dir_saida dentro dos scripts R)
DIR_GRAFICOS_R="$DIR_SCRIPTS/graficos"

# Pasta do site Quarto (onde está o _quarto.yml)
DIR_SITE="/Users/valentimsalajunior/Desktop/R_SIM/sim_site"

# Pasta de destino dos PNGs dentro do site
DIR_GRAFICOS_SITE="$DIR_SITE/graficos"

# URL do site publicado (só para exibição final)
URL_SITE="https://valentim1979.github.io/SIM-Dashboard"

# ── ARGUMENTOS ────────────────────────────────────────────────────────────────

MODO="completo"        # completo | so-r | so-pub
MENSAGEM_COMMIT=""

for arg in "$@"; do
  case "$arg" in
    --so-r)   MODO="so-r"   ;;
    --so-pub) MODO="so-pub" ;;
    *)        MENSAGEM_COMMIT="$arg" ;;
  esac
done

if [ -z "$MENSAGEM_COMMIT" ]; then
  MENSAGEM_COMMIT="Atualização SIM — $(date '+%B/%Y')"
fi

# ── FUNÇÕES AUXILIARES ────────────────────────────────────────────────────────

ok()   { echo "  ✓ $1"; }
erro() { echo "  ✗ ERRO: $1"; exit 1; }
sep()  { echo ""; echo "────────────────────────────────────────────"; }

verificar_dependencias() {
  sep
  echo "▶ Verificando dependências..."

  command -v Rscript &>/dev/null || erro "Rscript não encontrado. Instale o R: https://cran.r-project.org"
  ok "R: $(Rscript --version 2>&1 | head -1)"

  if [ "$MODO" != "so-r" ]; then
    command -v quarto &>/dev/null || erro "Quarto não encontrado. Instale: https://quarto.org"
    ok "Quarto: $(quarto --version)"

    command -v git &>/dev/null || erro "Git não encontrado."
    ok "Git: $(git --version)"

    [ -d "$DIR_SITE/.git" ] || erro "Repositório Git não encontrado em: $DIR_SITE"
    ok "Repositório Git: OK"
  fi
}

rodar_script_r() {
  local NOME_DISPLAY="$1"
  local CAMINHO="$2"

  sep
  echo "▶ Executando: $NOME_DISPLAY"
  echo "  Arquivo: $CAMINHO"
  echo ""

  [ -f "$CAMINHO" ] || erro "Script não encontrado: $CAMINHO"

  # Executa o script R capturando saída
  # --vanilla: ignora .Rprofile e .RData (execução limpa)
  # --no-save: não salva o workspace ao final
  if Rscript --vanilla --no-save "$CAMINHO" 2>&1 | \
     while IFS= read -r linha; do echo "    $linha"; done; then
    ok "$NOME_DISPLAY concluído"
  else
    erro "$NOME_DISPLAY falhou. Verifique os erros acima."
  fi
}

copiar_graficos() {
  sep
  echo "▶ Copiando gráficos para o site..."

  mkdir -p "$DIR_GRAFICOS_SITE"

  N_PNG=$(find "$DIR_GRAFICOS_R" -maxdepth 1 -name "*.png" 2>/dev/null | wc -l | tr -d ' ')
  N_XLSX=$(find "$DIR_GRAFICOS_R" -maxdepth 1 -name "*.xlsx" 2>/dev/null | wc -l | tr -d ' ')

  if [ "$N_PNG" -eq 0 ]; then
    erro "Nenhum PNG encontrado em: $DIR_GRAFICOS_R"
  fi

  cp "$DIR_GRAFICOS_R"/*.png "$DIR_GRAFICOS_SITE/"
  ok "$N_PNG arquivo(s) PNG copiado(s)"

  # Copia Excel também se existir pasta de dados no site
  if [ -d "$DIR_SITE/dados" ] && [ "$N_XLSX" -gt 0 ]; then
    cp "$DIR_GRAFICOS_R"/*.xlsx "$DIR_SITE/dados/" 2>/dev/null || true
    ok "$N_XLSX arquivo(s) Excel copiado(s)"
  fi
}

renderizar_site() {
  sep
  echo "▶ Renderizando site Quarto..."

  cd "$DIR_SITE"
  quarto render 2>&1 | while IFS= read -r linha; do echo "    $linha"; done
  ok "Site renderizado em: $DIR_SITE/docs/"
}

publicar_github() {
  sep
  echo "▶ Publicando no GitHub Pages..."

  cd "$DIR_SITE"

  # Verifica se há mudanças para commitar
  if git diff --quiet && git diff --staged --quiet; then
    ok "Nenhuma mudança detectada — nada para commitar"
  else
    git add .
    git commit -m "$MENSAGEM_COMMIT — $(date '+%d/%m/%Y %H:%M')"
    ok "Commit criado: $MENSAGEM_COMMIT"
  fi

  # Push com tratamento de conflito
  if ! git push origin main 2>&1; then
    echo ""
    echo "  Push direto falhou. Tentando pull + push..."
    git pull --rebase origin main 2>&1 | \
      while IFS= read -r linha; do echo "    $linha"; done
    git push origin main 2>&1
  fi

  ok "Push concluído"
}

# ── EXECUÇÃO PRINCIPAL ────────────────────────────────────────────────────────

echo ""
echo "════════════════════════════════════════════"
echo "  DASHBOARD SIM — 15ª RS | SCVGE"
echo "  Modo: $MODO"
echo "  Commit: $MENSAGEM_COMMIT"
echo "════════════════════════════════════════════"

INICIO=$(date +%s)

verificar_dependencias

# ── Etapa R ──────────────────────────────────────────────────────────────────
if [ "$MODO" = "completo" ] || [ "$MODO" = "so-r" ]; then

  rodar_script_r \
    "Script 1 — Indicadores principais" \
    "$DIR_SCRIPTS/indicadores_sim_15rs.R"

  rodar_script_r \
    "Script 2 — Análises complementares" \
    "$DIR_SCRIPTS/analises_complementares_sim_15rs.R"

  rodar_script_r \
    "Script 3 — Séries temporais" \
    "$DIR_SCRIPTS/series_temporais_sim_15rs.R"

fi

# ── Etapa publicação ──────────────────────────────────────────────────────────
if [ "$MODO" = "completo" ] || [ "$MODO" = "so-pub" ]; then

  copiar_graficos
  renderizar_site
  publicar_github

fi

# ── Resumo final ──────────────────────────────────────────────────────────────
FIM=$(date +%s)
DURACAO=$((FIM - INICIO))
MIN=$((DURACAO / 60))
SEG=$((DURACAO % 60))

echo ""
echo "════════════════════════════════════════════"
echo "  Concluído em ${MIN}m ${SEG}s"

if [ "$MODO" = "completo" ] || [ "$MODO" = "so-pub" ]; then
  echo "  Site: $URL_SITE"
  echo "  (GitHub Pages leva ~2 min para atualizar)"
fi

echo "════════════════════════════════════════════"
echo ""
