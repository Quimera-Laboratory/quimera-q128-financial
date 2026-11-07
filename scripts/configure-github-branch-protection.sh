#!/usr/bin/env bash
# ==============================================================================
# Quimera-Laboratory: Configuração de Proteção de Branches (main & develop)
# Fluxo Obrigatório: feature/xxx -> develop -> main (Bypass exclusivo: Dono)
# ==============================================================================
set -euo pipefail

REPO="Quimera-Laboratory/quimera-q128-financial"

echo "Configurando proteção nativa de branches para $REPO..."

for BRANCH in develop main; do
  echo "-> Aplicando regras na branch '$BRANCH'..."
  gh api \
    --method PUT \
    -H "Accept: application/vnd.github+json" \
    "/repos/${REPO}/branches/${BRANCH}/protection" \
    -f "required_status_checks[strict]=true" \
    -f "required_status_checks[contexts][]=Validate Branch Sequence (feature/* -> develop -> main)" \
    -f "required_status_checks[contexts][]=Build, Test & Publish Develop Snapshot" \
    -F "enforce_admins=false" \
    -f "required_pull_request_reviews[dismiss_stale_reviews]=true" \
    -F "required_pull_request_reviews[require_code_owner_reviews]=true" \
    -F "required_pull_request_reviews[required_approving_review_count]=1" \
    -F "restrictions=null" \
    -F "allow_force_pushes=false" \
    -F "allow_deletions=false"
done

echo "✅ Proteção de branches configurada com sucesso para 'develop' e 'main'!"
