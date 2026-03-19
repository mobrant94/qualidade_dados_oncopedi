# ============================================================
# Distribuição de grupos de câncer por ano (barras 100%)
# - Remove % da legenda (fica só o nome do grupo)
# - Gera tabelas com n e % (por ano e no total) para discussão
# - Exporta figura em alta resolução (TIFF e PNG)
# ============================================================

library(dplyr)
library(stringr)
library(forcats)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(tidyr)

setwd("C:/Users/MARCOS.ANTUNES/OneDrive - PUCRS - BR/ICIRS/qualidade_de_dados_datasus")

df = readxl::read_excel("painel_Final_.xlsx") %>% filter(ANO_DIAGN!=2025)


df <- df %>%
  mutate(
    diag_simp = str_sub(as.character(DIAG_DETH), 1, 3)
  ) %>%
  filter(
    !str_starts(diag_simp, "D")
  )

df <- df %>%
  mutate(
    diag_simp = str_sub(str_trim(as.character(DIAG_DETH)), 1, 3)
  ) %>%
  filter(
    !str_starts(str_trim(as.character(DIAG_DETH)), "D")
  )



# 1) Mapear diag_simp (ex.: "C91") -> Grupo
df2 <- df %>%
  mutate(
    diag_simp = str_sub(str_trim(as.character(diag_simp)), 1, 3),
    grp = case_when(
      diag_simp %in% c("C91","C92","C93","C94","C95") ~ "Leucemia",
      diag_simp %in% c("C81","C82","C83","C84","C85") ~ "Linfoma",
      diag_simp %in% c("C74") ~ "Neuroblastoma",
      diag_simp %in% c("C69") ~ "Retinoblastoma",
      diag_simp %in% c("C70","C71","C72") ~ "SNC",
      diag_simp %in% c("C10","C11","C30","C47","C48","C49","C67") ~ "Sarcoma partes moles",
      diag_simp %in% c("C64") ~ "Tumor de Wilms",
      diag_simp %in% c("C40","C41") ~ "Tumores ósseos",
      diag_simp %in% c("C00","C01","C02","C03","C04","C05","C06","C07","C08","C09","C12","C13","C14") ~
        "Cavidade Oral, Orofaringe e faringe",
      diag_simp %in% c("C34","C37","C38","C39") ~ "Neoplasias do tórax",
      diag_simp %in% c("C15","C16","C17","C18","C19","C20","C21","C22","C23","C24","C25","C26") ~
        "Neoplasias do AP digestivo",
      diag_simp %in% c("C50","C51","C52","C53","C54","C55","C56","C57","C58") ~
        "Neoplasia do AP genital Feminino",
      diag_simp %in% c("C60","C61","C62","C63") ~
        "Neoplasia do AP genital Masculino",
      diag_simp %in% c("C88","C90","C96","C97") ~ "Outras neoplasias hematológicas",
      diag_simp %in% c("C31","C32","C33","C43","C44","C45","C46","C65","C66","C68","C73","C75") ~ "Outros",
      diag_simp %in% c("C76","C77","C78","C79","C80") ~ "Código indefinido",
      TRUE ~ NA_character_
    ),
    ANO_DIAGN = as.integer(ANO_DIAGN)
  ) %>%
  filter(!is.na(ANO_DIAGN), !is.na(grp))

# 2) TABELAS para discussão do gráfico
# 2.1 n e % dentro de cada ano
tab_ano_grp <- df2 %>%
  count(ANO_DIAGN, grp, name = "n") %>%
  group_by(ANO_DIAGN) %>%
  mutate(
    n_ano = sum(n),
    prop_ano = n / n_ano
  ) %>%
  ungroup() %>%
  arrange(ANO_DIAGN, desc(n)) %>%
  mutate(
    prop_ano_pct = round(100 * prop_ano, 1)
  )

# 2.2 n e % no total (overall)
tab_overall <- df2 %>%
  count(grp, name = "n_all") %>%
  mutate(
    prop_all = n_all / sum(n_all),
    prop_all_pct = round(100 * prop_all, 1)
  ) %>%
  arrange(desc(n_all))

# 2.3 (opcional) tabela larga: anos nas colunas (n)
tab_wide_n <- tab_ano_grp %>%
  select(ANO_DIAGN, grp, n) %>%
  tidyr::pivot_wider(names_from = ANO_DIAGN, values_from = n, values_fill = 0)

# PRINT das tabelas (para você discutir no texto)
tab_overall
tab_ano_grp
tab_wide_n

# 3) Dados para plot (barras 100%)
plot_df <- tab_ano_grp %>%
  mutate(
    ANO_DIAGN = factor(ANO_DIAGN),
    # ordenar legenda por frequência global (para ficar estável)
    grp = factor(grp, levels = tab_overall$grp)
  )

# Paleta (Paired) com número de grupos ajustado
n_grp <- nlevels(plot_df$grp)
cols <- colorRampPalette(brewer.pal(12, "Paired"))(n_grp)

# 4) Gráfico
p <- ggplot(plot_df, aes(x = ANO_DIAGN, y = prop_ano, fill = grp)) +
  geom_col(width = 0.8, colour = "black", linewidth = 0.25) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_fill_manual(values = cols) +
  labs(
    x = "Ano do diagnóstico",
    y = "Proporção no ano",
    fill = "Grupo"
  ) +
  theme_classic(base_size = 12, base_family = "Arial") +
  theme(
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.text.x  = element_text(angle = 45, hjust = 1),
    legend.title = element_text(face = "bold")
  )

p

# 5) Exportação em alta definição
# TIFF (publicação)
ggsave(
  filename = "distribuicao_grupos_cancer_por_ano.tiff",
  plot = p,
  width = 22, height = 14, units = "cm",
  dpi = 600, compression = "lzw"
)

# 6) Exportar tabelas (para escrever a discussão)
write.csv(tab_overall, "tabela_overall_grupos.csv", row.names = FALSE)
write.csv(tab_ano_grp, "tabela_por_ano_grupo.csv", row.names = FALSE)
write.csv(tab_wide_n,  "tabela_n_por_ano_formato_largo.csv", row.names = FALSE)

library(dplyr)

res_indef <- plot_df %>%
  mutate(
    ANO_DIAGN = as.integer(as.character(ANO_DIAGN)),
    periodo = case_when(
      ANO_DIAGN >= 2013 & ANO_DIAGN <= 2017 ~ "2013-2017",
      ANO_DIAGN >= 2018 & ANO_DIAGN <= 2024 ~ "2018-2024",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(periodo)) %>%
  group_by(periodo) %>%
  summarise(
    n_indef = sum(n[grp == "Código indefinido"], na.rm = TRUE),
    n_total = sum(dplyr::distinct(cur_data(), ANO_DIAGN, n_ano)$n_ano, na.rm = TRUE),
    prop = n_indef / n_total,
    prop_pct = prop * 100,
    .groups = "drop"
  )

res_indef

p1 <- res_indef %>% filter(periodo == "2013-2017") %>% pull(prop)
p2 <- res_indef %>% filter(periodo == "2018-2024") %>% pull(prop)

variacao_relativa_pct <- ((p2 - p1) / p1) * 100
diferenca_absoluta_pp  <- (p2 - p1) * 100

variacao_relativa_pct
diferenca_absoluta_pp

# ============================================================
# Distribuição de grupos de câncer por ano, estratificada por GRANDE REGIÃO
# - Remove % da legenda (fica só o nome do grupo)
# - Gera tabelas com n e %:
#     (A) por região-ano-grupo
#     (B) overall Brasil por grupo
#     (C) overall por região (tamanho do painel em n)
#     (D) (opcional) formato largo: n por ano dentro de cada região
# - Exporta figura em alta resolução (TIFF e PNG)
# ============================================================

library(dplyr)
library(stringr)
library(forcats)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(tidyr)

# 1) UF -> Grande Região
uf_reg <- tibble::tribble(
  ~UF_RESID, ~regiao,
  # Norte
  "AC","Norte","AM","Norte","AP","Norte","PA","Norte","RO","Norte","RR","Norte","TO","Norte",
  # Nordeste
  "AL","Nordeste","BA","Nordeste","CE","Nordeste","MA","Nordeste","PB","Nordeste","PE","Nordeste",
  "PI","Nordeste","RN","Nordeste","SE","Nordeste",
  # Centro-Oeste
  "DF","Centro-Oeste","GO","Centro-Oeste","MS","Centro-Oeste","MT","Centro-Oeste",
  # Sudeste
  "ES","Sudeste","MG","Sudeste","RJ","Sudeste","SP","Sudeste",
  # Sul
  "PR","Sul","RS","Sul","SC","Sul"
)

# 2) Padronizar UF e juntar região
df_reg <- df2 %>%  # assume df2 já contém grp e ANO_DIAGN como no seu script anterior
  mutate(UF_RESID = str_trim(toupper(as.character(UF_RESID)))) %>%
  left_join(uf_reg, by = "UF_RESID") %>%
  filter(!is.na(regiao), !is.na(ANO_DIAGN), !is.na(grp)) %>%
  mutate(
    ANO_DIAGN = as.integer(ANO_DIAGN),
    regiao = factor(regiao, levels = c("Norte","Nordeste","Centro-Oeste","Sudeste","Sul"))
  )

# 3) TABELAS para discussão

# 3.1 n e % dentro de cada região-ano
tab_reg_ano_grp <- df_reg %>%
  count(regiao, ANO_DIAGN, grp, name = "n") %>%
  group_by(regiao, ANO_DIAGN) %>%
  mutate(
    n_reg_ano = sum(n),
    prop_reg_ano = n / n_reg_ano,
    prop_reg_ano_pct = round(100 * prop_reg_ano, 1)
  ) %>%
  ungroup() %>%
  arrange(regiao, ANO_DIAGN, desc(n))

# 3.2 overall Brasil (para ordenar legenda e referência de composição geral)
tab_overall_br <- df_reg %>%
  count(grp, name = "n_all_br") %>%
  mutate(
    prop_all_br = n_all_br / sum(n_all_br),
    prop_all_br_pct = round(100 * prop_all_br, 1)
  ) %>%
  arrange(desc(n_all_br))

# 3.3 tamanho total por região (para você citar N por painel)
tab_overall_reg <- df_reg %>%
  count(regiao, name = "n_reg") %>%
  mutate(prop_reg = round(100 * n_reg / sum(n_reg), 1)) %>%
  arrange(factor(regiao, levels = levels(df_reg$regiao)))

# 3.4 (opcional) n por ano em formato largo dentro de cada região (para apêndice)
tab_wide_n_reg <- tab_reg_ano_grp %>%
  select(regiao, ANO_DIAGN, grp, n) %>%
  tidyr::pivot_wider(names_from = ANO_DIAGN, values_from = n, values_fill = 0)

# PRINT das tabelas
tab_overall_br
tab_overall_reg
tab_reg_ano_grp
tab_wide_n_reg

# 4) Dados para plot (100% por região-ano)
plot_df_reg <- tab_reg_ano_grp %>%
  mutate(
    ANO_DIAGN = factor(ANO_DIAGN),
    # legenda somente com nomes; ordena por frequência overall Brasil
    grp = factor(grp, levels = tab_overall_br$grp)
  )

# 5) Paleta (Paired) com N cores
ncols <- nlevels(plot_df_reg$grp)
cols  <- colorRampPalette(brewer.pal(12, "Paired"))(ncols)

# 6) Gráfico (5 painéis)
p_reg <- ggplot(plot_df_reg, aes(x = ANO_DIAGN, y = prop_reg_ano, fill = grp)) +
  geom_col(width = 0.8, colour = "black", linewidth = 0.25) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_fill_manual(values = cols) +
  labs(
    x = "Ano do diagnóstico",
    y = "Proporção no ano",
    fill = "Grupo"
  ) +
  facet_wrap(~ regiao, ncol = 2) +
  theme_classic(base_size = 12, base_family = "Arial") +
  theme(
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.text.x  = element_text(angle = 45, hjust = 1),
    legend.title = element_text(face = "bold"),
    strip.text   = element_text(face = "bold")
  )

p_reg

# 7) Exportação em alta definição
ggsave(
  filename = "distribuicao_grupos_cancer_por_ano_por_regiao.tiff",
  plot = p_reg,
  width = 26, height = 18, units = "cm",
  dpi = 600, compression = "lzw"
)

# 8) Exportar tabelas (para discutir no texto)
write.csv(tab_overall_br,   "tabela_overall_brasil_grupos.csv", row.names = FALSE)
write.csv(tab_overall_reg,  "tabela_overall_por_regiao.csv", row.names = FALSE)
write.csv(tab_reg_ano_grp,  "tabela_por_regiao_ano_grupo.csv", row.names = FALSE)
write.csv(tab_wide_n_reg,   "tabela_n_por_ano_por_regiao_formato_largo.csv", row.names = FALSE)

# ============================================================
# Total de casos (linha vermelha) + % garbage codes (barras)
# y1 (esquerda) = FREQUÊNCIA TOTAL (n_total)  [linha vermelha]
# y2 (direita)  = % garbage codes            [barras]
# ============================================================

# ============================================================
# INVERTER eixos: y1 = % garbage (linha vermelha) | y2 = n_total (barras cinza)
# + legenda para as cores
# ============================================================

# ============================================================
# Mantém os eixos como estão agora:
# y1 (esquerda) = % garbage codes
# y2 (direita)  = Frequência total (n)
# MAS troca as geometrias:
# - BARRAS = % garbage codes  (eixo esquerdo)
# - LINHA VERMELHA = frequência total (n) (eixo direito; reescalada p/ eixo esquerdo)
# + legenda de cores
# ============================================================

library(dplyr)
library(ggplot2)
library(scales)
library(stringr)
library(tidyr)

garbage <- c("C76","C77","C78","C79","C80")

plot_df <- df %>%
  mutate(
    ANO_DIAGN = as.integer(ANO_DIAGN),
    diag_simp = str_sub(str_trim(toupper(as.character(diag_simp))), 1, 3),
    is_garbage = diag_simp %in% garbage
  ) %>%
  filter(!is.na(ANO_DIAGN), !is.na(diag_simp)) %>%
  group_by(ANO_DIAGN) %>%
  summarise(
    n_total   = n(),
    n_garbage = sum(is_garbage, na.rm = TRUE),
    prop_garbage = n_garbage / n_total,
    .groups = "drop"
  ) %>%
  arrange(ANO_DIAGN)

plot_df

# Eixos mantidos:
# y1 = prop_garbage
# y2 = n_total
# Para desenhar n_total no eixo y1, reescala: y_plot = n_total * k
max_prop <- max(plot_df$prop_garbage, na.rm = TRUE)
max_n    <- max(plot_df$n_total, na.rm = TRUE)

k <- ifelse(max_n == 0, 1, max_prop / max_n)

p <- ggplot(plot_df, aes(x = ANO_DIAGN)) +
  # BARRAS = % garbage (eixo primário)
  geom_col(
    aes(y = prop_garbage, fill = "% garbage codes"),
    width = 0.8, colour = "black", linewidth = 0.25
  ) +
  # LINHA VERMELHA = n_total (reescalado p/ eixo primário)
  geom_line(
    aes(y = n_total * k, color = "Frequência total (n)", group = 1),
    linewidth = 1.0
  ) +
  geom_point(
    aes(y = n_total * k, color = "Frequência total (n)"),
    size = 2.0
  ) +
  scale_y_continuous(
    name = "Percentual de garbage codes",
    labels = percent_format(accuracy = 0.1),
    limits = c(0, NA),
    sec.axis = sec_axis(
      trans = ~ . / k,
      name = "Frequência total (n)"
    )
  ) +
  scale_x_continuous(breaks = sort(unique(plot_df$ANO_DIAGN))) +
  # legenda
  scale_fill_manual(
    name = NULL,
    values = c("% garbage codes" = "grey70")
  ) +
  scale_color_manual(
    name = NULL,
    values = c("Frequência total (n)" = "red3")
  ) +
  labs(x = "Ano do diagnóstico") +
  theme_classic(base_size = 12, base_family = "Arial") +
  theme(
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.title.y.right = element_text(face = "bold"),
    axis.text.x  = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )

p

# Exportação HD
ggsave("percent_garbage_vs_total_duplo_eixo.tiff", p, width = 18, height = 12, units = "cm",
       dpi = 600, compression = "lzw")
ggsave("percent_garbage_vs_total_duplo_eixo.png",  p, width = 18, height = 12, units = "cm",
       dpi = 600)

write.csv(plot_df, "tabela_total_e_percent_garbage_por_ano.csv", row.names = FALSE)

# ============================================================
# Forest plot (OR ajustada) + coluna à direita (OR[IC95%] e p)
# - Eixo X mais amplo
# - Fonte levemente maior
# - Tudo preto
# - OR e p com SE robusto clusterizado por CNES
# ============================================================

library(dplyr)
library(stringr)
library(forcats)
library(splines)
library(lmtest)
library(sandwich)
library(ggplot2)
library(patchwork)
library(tibble)
library(scales)

# ---- ajuste fino de tamanhos ----
BASE_SIZE <- 14   # fonte global (aumenta levemente)
TXT_SIZE  <- 3.8  # textos da coluna direita
HEAD_SIZE <- 3.8  # cabeçalhos

# 1) Base analítica
df_a <- df_reg %>%
  filter(!is.na(grp), !is.na(SGRUPHAB), !is.na(ANO_DIAGN), !is.na(IDADE), !is.na(SEXO), !is.na(regiao)) %>%
  mutate(
    outros = as.integer(grp == "Outros"),
    sgruphab_std = str_squish(SGRUPHAB),
    hab4 = factor(sgruphab_std),
    ano  = factor(ANO_DIAGN),
    sexo = factor(SEXO),
    reg  = factor(regiao),
    cnes_cluster = coalesce(
      str_extract(CNES_TRAT, "^\\d+"),
      str_extract(CNES_DIAG, "^\\d+")
    )
  ) %>%
  filter(!is.na(cnes_cluster)) %>%
  mutate(
    # referência
    hab4 = fct_relevel(hab4, "Sem Habilitação em Oncologia Pediátrica"),
    # ordem de exibição (ajuste se quiser outra ordem)
    hab4 = fct_relevel(
      hab4,
      "Sem Habilitação em Oncologia Pediátrica",
      "1709-UNACON com serviço de oncologia pediátrica",
      "1711-UNACON exclusiva de oncologia pediátrica",
      "1713-CACON com serviço de oncologia pediátrica"
    )
  )

# 2) Modelo logístico (OR) com ajuste e robustez por cluster
m_or <- glm(
  outros ~ hab4 + ns(IDADE, df = 4) + sexo + ano + reg,
  family = binomial(link = "logit"),
  data = df_a
)

V  <- sandwich::vcovCL(m_or, cluster = df_a$cnes_cluster)
b  <- coef(m_or)
se <- sqrt(diag(V))
z  <- qnorm(0.975)

tab_or <- tibble(
  term  = names(b),
  beta  = as.numeric(b),
  se    = as.numeric(se),
  OR    = exp(beta),
  IC_l  = exp(beta - z * se),
  IC_u  = exp(beta + z * se),
  p     = 2 * pnorm(abs(beta / se), lower.tail = FALSE)
) %>%
  filter(grepl("^hab4", term)) %>%
  mutate(
    comparacao = str_remove(term, "^hab4"),
    comparacao = str_squish(comparacao),
    comparacao = factor(comparacao, levels = rev(levels(df_a$hab4)[-1])), # exclui referência e inverte p/ plot
    OR_IC95 = sprintf("%.2f [%.2f; %.2f]", OR, IC_l, IC_u),
    p_txt = case_when(
      is.na(p) ~ NA_character_,
      p < 0.001 ~ "<0.001",
      TRUE ~ sprintf("%.3f", p)
    )
  )

# 3) Geometria do painel (aumentar eixo X)
xmin_core <- min(tab_or$IC_l, na.rm = TRUE)
xmax_core <- max(tab_or$IC_u, 1, na.rm = TRUE)  # garante que 1 entra no painel

x_panel_min <- xmin_core * 0.65
x_panel_max <- xmax_core * 1.60  # aumenta bastante o X (como você pediu)

# Cabeçalho e folga vertical p/ não cortar
y_header <- length(levels(tab_or$comparacao)) + 0.70
y_expand <- expansion(add = c(0.25, 1.05))

# 4) Painel esquerdo: forest
p_forest <- ggplot(tab_or, aes(y = comparacao, x = OR, xmin = IC_l, xmax = IC_u)) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.5, color = "black") +
  geom_errorbarh(height = 0.20, linewidth = 0.6, color = "black") +
  geom_point(size = 2.3, color = "black") +
  scale_x_log10(
    breaks = c(0.1, 0.2, 0.25, 0.5, 1, 2),
    labels = scales::number_format(accuracy = 0.01)
  ) +
  scale_y_discrete(expand = y_expand) +
  coord_cartesian(xlim = c(x_panel_min, x_panel_max), clip = "off") +
  labs(
    x = "Odds Ratio ajustado (IC95%)",
    y = NULL,
  ) +
  theme_classic(base_size = BASE_SIZE, base_family = "Arial") +
  theme(
    axis.line.y  = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text    = element_text(color = "black"),
    axis.title   = element_text(color = "black"),
    plot.title   = element_text(color = "black"),
    plot.margin  = margin(7, 1, 7, 6, unit = "mm")
  )

# 5) Painel direito: coluna OR(IC95%) e p
x_or <- 0.40
x_p  <- 0.88

p_tab <- ggplot(tab_or, aes(y = comparacao)) +
  geom_text(aes(x = x_or, label = OR_IC95), size = TXT_SIZE, family = "Arial", color = "black", hjust = 0.5) +
  geom_text(aes(x = x_p,  label = p_txt),   size = TXT_SIZE, family = "Arial", color = "black", hjust = 0.5) +
  annotate("text", x = x_or, y = y_header, label = "OR (IC95%)",
           fontface = "bold", size = HEAD_SIZE, family = "Arial", color = "black", hjust = 0.5) +
  annotate("text", x = x_p,  y = y_header, label = "p",
           fontface = "bold", size = HEAD_SIZE, family = "Arial", color = "black", hjust = 0.5) +
  scale_x_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0))) +
  scale_y_discrete(expand = y_expand) +
  coord_cartesian(clip = "off") +
  theme_void(base_size = BASE_SIZE, base_family = "Arial") +
  theme(
    plot.margin = margin(10, 6, 7, 0, unit = "mm")
  )

# 6) Combinar e imprimir
fig_or <- p_forest + p_tab + plot_layout(widths = c(0.68, 0.32))
fig_or

#7) Exportação (opcional)
ggsave("Forest_OR_Outros_Habilitacao.tiff", fig_or, width = 20, height = 10, units = "cm",
        dpi = 600, compression = "lzw")








# ============================================================
# MÉDIAS MARGINAIS (IC95%) da COMPLETUDE GLOBAL (%)
# - Completude = % de campos preenchidos por registro
# - Campos incluídos: TODAS as variáveis do df EXCETO SGRUPHAB e diag_simp
# - Grupo: Habilitado vs Não habilitado
# - Modelo: glm(cbind(n_ok, n_miss) ~ hab_bin, quasibinomial logit)
# - IC95% robusto cluster por CNES (extraído de CNES_TRAT/CNES_DIAG); sem excluir linhas por NA
# ============================================================

library(dplyr)
library(stringr)
library(ggplot2)
library(sandwich)

# Missing robusto (todo NA conta como mal preenchimento)
is_missing <- function(x) {
  if (is.character(x)) {
    z <- str_squish(x)
    is.na(x) | z == "" | z %in% c("NA","N/A","NULL",".")
  } else {
    is.na(x)
  }
}

# 1) Base + grupo binário (sem remover NA de outras variáveis)
df_a <- df %>%
  filter(!is.na(SGRUPHAB)) %>%  # necessário para definir grupo
  mutate(
    sgruphab_std = str_squish(SGRUPHAB),
    hab_bin = factor(
      if_else(sgruphab_std == "Sem Habilitação em Oncologia Pediátrica",
              "Não habilitado", "Habilitado"),
      levels = c("Habilitado", "Não habilitado")
    ),
    # cluster CNES (não exclui linhas; fallback por linha se CNES faltar)
    cnes_cluster = coalesce(
      str_extract(CNES_TRAT, "^\\d+"),
      str_extract(CNES_DIAG, "^\\d+"),
      paste0("ROW", row_number())
    )
  )

# 2) Variáveis do score: TODAS exceto as 2 que você pediu (e colunas auxiliares)
vars_eval <- setdiff(names(df_a), c("SGRUPHAB", "diag_simp", "sgruphab_std", "hab_bin", "cnes_cluster"))

# 3) Contagens por registro (n_ok, n_miss) -> completude %
mat_ok <- do.call(cbind, lapply(df_a[vars_eval], function(x) !is_missing(x)))

df_a <- df_a %>%
  mutate(
    n_fields = ncol(mat_ok),
    n_ok     = rowSums(mat_ok),
    n_miss   = n_fields - n_ok,
    completude_pct = 100 * (n_ok / n_fields)
  )

# 4) Modelo (médias marginais por grupo) + VCOV robusta por cluster
m <- glm(cbind(n_ok, n_miss) ~ hab_bin,
         family = quasibinomial(link = "logit"),
         data = df_a)

Vcl <- sandwich::vcovCL(m, cluster = df_a$cnes_cluster)

b <- coef(m)
z <- qnorm(0.975)

# Função para estimar média marginal (p) e IC95% no espaço de probabilidade
marg_one <- function(level_name) {
  # eta = Xb
  if (level_name == "Habilitado") {
    eta <- b["(Intercept)"]
    g   <- c(1, 0)  # gradiente de eta em relação a (b0, b1)
  } else {
    eta <- b["(Intercept)"] + b["hab_binNão habilitado"]
    g   <- c(1, 1)
  }
  
  se_eta <- sqrt(as.numeric(t(g) %*% Vcl[c("(Intercept)","hab_binNão habilitado"),
                                         c("(Intercept)","hab_binNão habilitado")] %*% g))
  
  lo_eta <- eta - z * se_eta
  hi_eta <- eta + z * se_eta
  
  p  <- plogis(eta)
  lo <- plogis(lo_eta)
  hi <- plogis(hi_eta)
  
  tibble(
    hab_bin = level_name,
    mean_pct = 100 * p,
    lcl_pct  = 100 * lo,
    ucl_pct  = 100 * hi
  )
}

marg <- bind_rows(marg_one("Habilitado"), marg_one("Não habilitado"))

# 5) Estatística adicional: diferença (Não habilitado - Habilitado) em pontos percentuais, com IC95%
p_h <- marg$mean_pct[marg$hab_bin == "Habilitado"] / 100
p_n <- marg$mean_pct[marg$hab_bin == "Não habilitado"] / 100

# gradientes no espaço da PROB (delta method)
dp_h_db0 <- p_h * (1 - p_h); dp_h_db1 <- 0
dp_n_db0 <- p_n * (1 - p_n); dp_n_db1 <- p_n * (1 - p_n)

grad_diff <- c(dp_n_db0 - dp_h_db0, dp_n_db1 - dp_h_db1)

V2 <- Vcl[c("(Intercept)","hab_binNão habilitado"),
          c("(Intercept)","hab_binNão habilitado")]

se_diff <- sqrt(as.numeric(t(grad_diff) %*% V2 %*% grad_diff))
diff_pp <- 100 * (p_n - p_h)
ci_diff <- 100 * c((p_n - p_h) - z * se_diff, (p_n - p_h) + z * se_diff)

# p-valor robusto para o efeito (coeficiente de grupo no logit)
b1  <- b["hab_binNão habilitado"]
se1 <- sqrt(V2["hab_binNão habilitado","hab_binNão habilitado"])
pval <- 2 * pnorm(abs(b1 / se1), lower.tail = FALSE)

cat("\nCampos no score:", length(vars_eval), "variáveis\n")
print(marg)
cat("\nDiferença marginal (Não habilitado − Habilitado):",
    round(diff_pp, 2), "p.p. | IC95% [", round(ci_diff[1], 2), ";", round(ci_diff[2], 2), "]",
    "| p robusto =", ifelse(pval < 0.001, "<0.001", sprintf("%.3f", pval)), "\n")

# 6) Gráfico: médias marginais com IC95% (cores claras)
p_mm <- ggplot(marg, aes(x = hab_bin, y = mean_pct, group = 1)) +
  geom_errorbar(aes(ymin = lcl_pct, ymax = ucl_pct), width = 0.12, linewidth = 0.8, color = "black") +
  geom_point(aes(fill = hab_bin), shape = 21, size = 2, color = "black") +
  geom_text(aes(label = sprintf("%.1f%%", mean_pct)), vjust = -0.8, size = 4, color = "black") +
  scale_fill_manual(values = c("Habilitado" = "#A6CEE3", "Não habilitado" = "#FDBF6F")) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x),
                     expand = expansion(mult = c(0.02, 0.10))) +
  labs(
    x = NULL,
    y = "Completude marginal (%)",
    title = "Completude global (todas as variáveis exceto SGRUPHAB e diag_simp)",
    subtitle = paste0(
      "Dif. marginal (Não hab − Hab) = ", round(diff_pp, 1),
      " p.p. (IC95% ", round(ci_diff[1], 2), "; ", round(ci_diff[2], 2), ")",
      " | p robusto=", ifelse(pval < 0.001, "<0.001", sprintf("%.3f", pval))
    )
  ) +
  theme_classic(base_size = 14, base_family = "Arial") +
  theme(
    legend.position = "none",
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    plot.title = element_text(color = "black"),
    plot.subtitle = element_text(color = "black")
  )

p_mm

 ggsave("marginal_means_completude.tiff", p_mm, width = 16, height = 10, units = "cm",
        dpi = 600, compression = "lzw")


 rm(list = setdiff(ls(envir = .GlobalEnv), "df_reg"), envir = .GlobalEnv)
 gc()


