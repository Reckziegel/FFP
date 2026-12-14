# Auditoria do pkgdown - FFP Package

**Data:** 27 de setembro de 2026  
**Status:** ⚠️ **32 funções faltando na documentação**

## Resumo Executivo

- **Total de funções exportadas:** 58
- **Total de funções documentadas:** 29
- **Funções faltando:** 32 (55% não documentadas)

### Recomendação
Você **PRECISA** adicionar todas as 32 funções faltando ao `_pkgdown.yml` antes de rodar `pkgdown::build_site()`.

---

## Funções Faltando por Categoria

### 1. Views (10 funções)
Funções para criar visualizações/restrições sobre o mercado:
- `view_correlation`
- `view_covariance`
- `view_mean`
- `view_median`
- `view_probability`
- `view_quantile`
- `view_rank`
- `view_variance`
- `view_volatility`
- `ffp_view`

### 2. Prior Specification (9 funções)
Funções para especificar distribuições a priori:
- `ffp_prior`
- `prior_crisp`
- `prior_custom`
- `prior_exp_decay`
- `prior_kernel`
- `prior_mixture`
- `prior_product`
- `prior_rolling_window`
- `prior_uniform`

### 3. FFP Operations (5 funções)
Funções para extrair informações de modelos ajustados:
- `ffp_diagnostics`
- `ffp_opinion_pooling`
- `ffp_probabilities`
- `ffp_risk`
- `ffp_stats`

### 4. Utilities (4 funções)
Funções auxiliares para manipulação de dados:
- `average_ffp`
- `combine_ffp`
- `fit_to_moments`
- `new_ffp`

### 5. Optimization/Fitting (3 funções)
Funções para otimização e ajuste:
- `entropy_solver_control`
- `ffp_fit`
- `ffp_model`

### 6. Visualization (1 função)
- `scenario_histogram`

---

## Próximos Passos

1. **Opção A (Recomendada):** 
   - Copie o arquivo `_pkgdown_updated.yml` para substituir o atual:
   ```bash
   cp _pkgdown_updated.yml _pkgdown.yml
   ```

2. **Opção B (Manual):**
   - Adicione as seções do `_pkgdown_updated.yml` ao seu `_pkgdown.yml` existente

3. **Validar:**
   ```r
   pkgdown::build_site()
   ```

---

## Verificação da Integridade

```r
# Para verificar se todas as funções têm documentação:
library(pkgdown)
check_pkgdown()
```

---

## Detalhes Técnicos

### Funções Documentadas (29)
- Full Information: crisp, exp_decay, kernel_normal
- Partial Information: kernel_entropy, double_decay
- Views (8): view_on_mean, view_on_covariance, view_on_correlation, view_on_volatility, view_on_rank, view_on_copula, view_on_marginal_distribution, view_on_joint_distribution
- Utilities (7): bind_probs, bind_views, bootstrap_scenarios, ens, empirical_stats, ffp_moments, half_life
- Visualization (2): autoplot.ffp, scenario_density
- Class (3): ffp, as_ffp, is_ffp
- Data (2): db, db_tbl
- Optimization (2): entropy_pooling, relative_entropy

### Arquivo de Configuração Atualizado
Um arquivo `_pkgdown_updated.yml` foi criado com todas as 58 funções organizadas por categoria lógica.
