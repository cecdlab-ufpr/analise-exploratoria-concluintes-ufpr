suppressPackageStartupMessages({library(readxl); library(dplyr); library(tidyr); library(readr)})
g <- read_csv("dados/processados/grupos_cursos.csv", show_col_types = FALSE) |> select(curso_id, grupo)
b <- read_excel("dados/brutos/dados_procura_graduacao_1.xlsx", sheet = "Dados") |> distinct() |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, chave = Chave, turno = Turno, vagas = Vagas, insc = Inscritos) |>
  filter(ano <= 2025, turno != "EaD")
nr <- b |> group_by(chave) |> filter(ano == max(ano)) |> slice(1) |> ungroup() |> select(chave, ch = curso)
b <- b |> left_join(nr, by = "chave") |> mutate(curso_id = paste(ch, campus, sep = " | ")) |> inner_join(g, by = "curso_id")
p <- b |> group_by(grupo, ano) |> summarise(vagas = sum(vagas, na.rm = TRUE), insc = sum(insc, na.rm = TRUE), .groups = "drop")
j <- function(x, a, w) mean(x[a %in% w])
r <- p |> group_by(grupo) |> summarise(
  insc_12_14 = j(insc, ano, 2012:2014), insc_17_19 = j(insc, ano, 2017:2019), insc_23_25 = j(insc, ano, 2023:2025),
  vagas_12_14 = j(vagas, ano, 2012:2014), vagas_17_19 = j(vagas, ano, 2017:2019), vagas_23_25 = j(vagas, ano, 2023:2025)) |>
  mutate(cv_12_14 = insc_12_14 / vagas_12_14, cv_23_25 = insc_23_25 / vagas_23_25,
         var_insc = (insc_23_25 / insc_12_14 - 1) * 100, var_vagas = (vagas_23_25 / vagas_12_14 - 1) * 100)
print(as.data.frame(r |> mutate(across(where(is.numeric), ~ round(.x, 1)))))
# por curso: variacao de inscritos 2012-14 -> 2023-25, mediana por grupo
pc <- b |> group_by(grupo, curso_id) |> summarise(i1 = mean(insc[ano %in% 2012:2014], na.rm=TRUE), i3 = mean(insc[ano %in% 2023:2025], na.rm=TRUE), .groups="drop") |>
  filter(i1 > 0) |> mutate(v = (i3/i1-1)*100) |> filter(is.finite(v))
print(pc |> group_by(grupo) |> summarise(n = n(), mediana_var_insc = round(median(v),1), em_queda = sum(v < 0)))
print(wilcox.test(v ~ grupo, data = pc))
write_csv(p, "dados/processados/procura_por_grupo.csv")

# ---- figura: variacao 2017-2019 -> 2023-2025 de procura, matricula e formados
library(ggplot2)
ag <- readRDS("dados/processados/agrupamento.rds")
conc <- ag$resumo_g |> transmute(grupo = nome, `Concluintes` = var_pre)
mat  <- ag$mat_res |> transmute(grupo = as.character(grupo), `Matrículas` = var_mat_pre)
ins  <- r |> transmute(grupo, `Inscritos no vestibular` = (insc_23_25 / insc_17_19 - 1) * 100,
                       `Vagas no vestibular` = (vagas_23_25 / vagas_17_19 - 1) * 100)
fig <- ins |> left_join(mat, by = "grupo") |> left_join(conc, by = "grupo") |>
  pivot_longer(-grupo, names_to = "medida", values_to = "var") |>
  mutate(medida = factor(medida, levels = c("Inscritos no vestibular", "Vagas no vestibular", "Matrículas", "Concluintes")))
print(fig |> mutate(var = round(var, 1)))
write_csv(fig, "dados/processados/variacao_por_grupo.csv")
gF <- ggplot(fig, aes(medida, var, fill = grupo)) +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_text(aes(label = paste0(ifelse(var > 0, "+", ""), formatC(var, format = "f", digits = 0), "%"),
                vjust = ifelse(var < 0, 1.4, -0.5)), position = position_dodge(0.75), size = 4.2, fontface = "bold") +
  scale_fill_manual(values = c("Estáveis ou em alta" = "#2E6F4E", "Em queda depois do pico de 2017-2019" = "#1F3A5F")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = 0.15)) +
  labs(title = "No grupo em queda, também caíram a procura e o número de alunos",
       subtitle = "Variação entre as médias de 2017-2019 e 2023-2025, somando os cursos de cada grupo",
       x = NULL, y = NULL, fill = NULL,
       caption = "Fonte: dados_procura_graduacao_1.xlsx (aba Dados). Vagas e inscritos: vestibular (processo seletivo); sem Chaves EaD.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"), legend.position = "top", panel.grid.major.x = element_blank(),
        plot.title.position = "plot", plot.caption = element_text(colour = "grey45", size = 8, hjust = 0))
ggsave("figuras/agrupamento/a6_procura_por_grupo.png", gF, width = 10, height = 5.4, dpi = 200, bg = "white")
