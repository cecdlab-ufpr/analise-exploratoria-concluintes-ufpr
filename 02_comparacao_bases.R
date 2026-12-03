#Pacotes

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)

# ------------------------------------------------------------------ 0. Caminhos
# Se o script parar com "path does not exist", e porque a pasta de trabalho do
# RStudio nao e a mesma deste script. Use Session > Set Working Directory >
# To Source File Location, ou escreva o caminho completo abaixo, ou use
# file.choose(). A funcao localizar() ainda tenta achar os arquivos sozinha.
ARQ_NOVA   <- "dados/brutos/dados_procura_graduacao_1.xlsx"
ARQ_ANTIGA <- "dados/brutos/grad_curso_ano_202608281514.csv"

localizar <- function(caminho, padrao) {
  if (file.exists(caminho)) return(caminho)
  pastas <- c(".", dirname(caminho),
              file.path(path.expand("~"), c("Downloads", "Desktop", "Documents",
                                            "Documentos", "Area de Trabalho", "OneDrive")))
  pastas <- unique(pastas[dir.exists(pastas)])
  achados <- unlist(lapply(pastas, function(p)
    list.files(p, pattern = padrao, full.names = TRUE,
               ignore.case = TRUE, recursive = (p == "."))))
  achados <- achados[file.exists(achados)]
  if (length(achados) > 0) {
    message("Arquivo encontrado em: ", normalizePath(achados[1]))
    return(achados[1])
  }
  stop("Nao encontrei o arquivo '", padrao, "'.\n",
       "Pasta de trabalho atual: ", getwd(), "\n",
       "Edite o caminho no topo do script, ou use file.choose().", call. = FALSE)
}

ARQ_NOVA   <- localizar(ARQ_NOVA,   "dados_procura_graduacao.*\\.xlsx$")
ARQ_ANTIGA <- localizar(ARQ_ANTIGA, "grad_curso_ano.*\\.csv$")

regua <- function(txt) cat("\n", strrep("=", 78), "\n", txt, "\n", strrep("=", 78), "\n", sep = "")

# ------------------------------------------------------------------ 1. Leitura
# Na base nova, Matriculas/Evadidos/Concluintes vem como texto por causa de um
# "-" (travessao) em 2026; por isso a conversao explicita com as.numeric().
nova <- read_excel(ARQ_NOVA, sheet = "Dados") |>
  rename(ano = Ano, curso = `Curso (Grad)`, campus = Campus, setor = Setor,
         grau = Grau, turno = Turno, chave = Chave, situacao = `Situação`,
         vagas = Vagas, insc = Inscritos, cv = `C/V`,
         mat = `Matrículas`, evad = Evadidos, conc = Concluintes) |>
  mutate(across(c(mat, evad, conc), ~ suppressWarnings(as.numeric(.x))))

# "\\N" e o marcador de nulo exportado pelo banco da base antiga.
antiga <- read_csv(ARQ_ANTIGA, na = c("", "NA", "\\N"), show_col_types = FALSE) |>
  mutate(curso = str_squish(curso))   # "Engenharia Ambiental " vinha com espaco no fim

stopifnot(nrow(nova) == 2073, nrow(antiga) == 1761)

# ------------------------------------- 2. Totais por ano e diferenca de volume
tot_nova <- nova |>
  group_by(ano) |>
  summarise(linhas_nova = n(), conc_nova = sum(conc, na.rm = TRUE),
            mat_nova = sum(mat, na.rm = TRUE), evad_nova = sum(evad, na.rm = TRUE),
            .groups = "drop")

tot_antiga <- antiga |>
  group_by(ano) |>
  summarise(linhas_antiga = n(), conc_antiga = sum(conc, na.rm = TRUE),
            mat_antiga = sum(mat, na.rm = TRUE), evad_antiga = sum(evad, na.rm = TRUE),
            .groups = "drop")

resumo_ano <- tot_nova |>
  left_join(tot_antiga, by = "ano") |>
  mutate(dif_conc = conc_nova - conc_antiga,
         dif_conc_pct = round(dif_conc / conc_antiga * 100, 1),
         dif_mat = mat_nova - mat_antiga, dif_evad = evad_nova - evad_antiga) |>
  select(ano, linhas_antiga, linhas_nova, conc_antiga, conc_nova, dif_conc,
         dif_conc_pct, mat_antiga, mat_nova, dif_mat, evad_antiga, evad_nova, dif_evad)

regua("1. Totais por ano (nova vs antiga)")
print(as.data.frame(resumo_ano))
cat("\nConcluintes 2015-2025  | nova:", sum(resumo_ano$conc_nova[resumo_ano$ano %in% 2015:2025]),
    " antiga:", sum(antiga$conc),
    " dif:", sum(resumo_ano$conc_nova[resumo_ano$ano %in% 2015:2025]) - sum(antiga$conc), "\n")

# ---------------------------------- 3. Valores são iguais nas linhas que existem nas duas bases?
# Chave completa = ano + curso + campus + grau + turno. Agregamos dos dois lados
# porque a base nova tem linhas repetidas nessa chave.
chave_completa <- c("ano", "curso", "campus", "grau", "turno")

ag_nova <- nova |> group_by(across(all_of(chave_completa))) |>
  summarise(mat_n = sum(mat, na.rm = TRUE), evad_n = sum(evad, na.rm = TRUE),
            conc_n = sum(conc, na.rm = TRUE), .groups = "drop")
ag_antiga <- antiga |> group_by(across(all_of(chave_completa))) |>
  summarise(mat_a = sum(mat, na.rm = TRUE), evad_a = sum(evad, na.rm = TRUE),
            conc_a = sum(conc, na.rm = TRUE), .groups = "drop")

em_ambas <- inner_join(ag_antiga, ag_nova, by = chave_completa)
divergentes <- em_ambas |>
  filter(abs(mat_a - mat_n) > 0.001 | abs(evad_a - evad_n) > 0.001 | abs(conc_a - conc_n) > 0.001)

regua("2. Combinacoes presentes nas duas bases: os valores conferem?")
cat("combinacoes em ambas:", nrow(em_ambas), " | com algum valor diferente:", nrow(divergentes), "\n\n")
print(as.data.frame(divergentes))

# ------------------------------------------- 4. Cursos que faltam na base nova
pares_nova   <- nova   |> distinct(ano, curso)
pares_antiga <- antiga |> group_by(ano, curso) |>
  summarise(conc = sum(conc, na.rm = TRUE), mat = sum(mat, na.rm = TRUE),
            vagas = sum(vagas_ps, na.rm = TRUE), .groups = "drop")

so_na_antiga <- anti_join(pares_antiga, pares_nova, by = c("ano", "curso"))

cursos_ausentes <- so_na_antiga |>
  group_by(curso) |>
  summarise(anos = paste(sort(ano), collapse = ", "), n_anos = n(),
            concluintes = sum(conc), anos_com_vaga = sum(vagas > 0), .groups = "drop") |>
  arrange(desc(concluintes))

regua("3. Cursos (ano x curso) que existem na antiga e nao na nova")
cat("pares ano-curso ausentes:", nrow(so_na_antiga),
    " | cursos distintos:", nrow(cursos_ausentes),
    " | pares que tinham vaga no vestibular:", sum(so_na_antiga$vagas > 0), "\n\n")
print(as.data.frame(cursos_ausentes))

# ------------- 5. Linhas que faltam dentro de cursos presentes nas duas bases
# (ano x curso bate, mas o total de concluintes nao: alguma linha sumiu)
conc_par <- pares_antiga |>
  inner_join(nova |> group_by(ano, curso) |>
               summarise(conc_n = sum(conc, na.rm = TRUE), .groups = "drop"),
             by = c("ano", "curso")) |>
  mutate(dif = conc_n - conc)

pares_dif <- conc_par |> filter(abs(dif) > 0.001) |> select(ano, curso)

# Linhas da antiga sem equivalente na nova, dentro de pares ano-curso presentes
# nas duas bases. O pareamento e por (ano, curso, mat, evad, conc), e nao pelo
# campus/grau/turno, justamente para NAO contar como linha perdida os casos em
# que so o rotulo mudou. Inclui linhas com concluintes = 0.
linhas_faltando <- antiga |>
  semi_join(pares_nova, by = c("ano", "curso")) |>
  anti_join(nova |> distinct(ano, curso, mat, evad, conc),
            by = c("ano", "curso", "mat", "evad", "conc")) |>
  select(ano, curso, campus, grau, turno, mat, evad, conc) |>
  arrange(curso, ano)

regua("4. Linhas que faltam na nova dentro de cursos que existem nas duas")
cat("pares ano-curso com total de concluintes diferente:", nrow(pares_dif),
    " | linhas da antiga sem equivalente na nova:", nrow(linhas_faltando), "\n\n")
print(as.data.frame(linhas_faltando))
cat("\nResumo por curso:\n")
print(as.data.frame(linhas_faltando |>
  group_by(curso, campus, grau, turno) |>
  summarise(anos = paste0(min(ano), "-", max(ano)), linhas = n(),
            concluintes = sum(conc), .groups = "drop")))

# ------------------- 5b. A diferenca total de concluintes fecha? (2015-2025)
so_na_nova <- anti_join(
  nova |> filter(ano %in% 2015:2025) |> group_by(ano, curso) |>
    summarise(conc = sum(conc, na.rm = TRUE), .groups = "drop"),
  pares_antiga, by = c("ano", "curso"))

conta <- c(
  `cursos que so existem na antiga`  = -sum(so_na_antiga$conc),
  `cursos que so existem na nova`    =  sum(so_na_nova$conc),
  `linhas faltando (cursos comuns)`  = -sum(linhas_faltando$conc),
  `total explicado`                  = -sum(so_na_antiga$conc) + sum(so_na_nova$conc) - sum(linhas_faltando$conc),
  `diferenca observada`              = sum(nova$conc[nova$ano %in% 2015:2025], na.rm = TRUE) - sum(antiga$conc))

regua("4b. A diferenca de concluintes 2015-2025 fecha?")
print(conta)


# ------------- 5c. A mesma diferenca, separada por MOTIVO (soma direta, sem join por nome)
# Aqui cada parcela e uma soma de concluintes, entao a decomposicao nao depende de
# pareamento por nome: Letras e Ciencias Exatas sao somadas por prefixo do nome.
sa <- function(m) sum(antiga$conc[m], na.rm = TRUE)
sn <- function(m) sum(nova$conc[m & nova$ano %in% 2015:2025], na.rm = TRUE)
motivos <- c(
  `Escopo: ParFor`                       = sa(str_detect(antiga$curso, regex("parfor", ignore_case = TRUE))),
  `Escopo: extintos sem vestibular`      = sa(antiga$curso %in% c("Informática e Cidadania", "Aquicultura", "Biocombustíveis",
                                                                  "Gestão Desportiva e do Lazer", "Orientação Comunitária")),
  `Letras 2015-2019 (qualquer nome)`     = sa(str_starts(antiga$curso, "Letras") & antiga$ano %in% 2015:2019) -
                                           sn(str_starts(nova$curso, "Letras") & nova$ano %in% 2015:2019),
  `Geologia 2015-2022`                   = sa(antiga$curso == "Geologia" & antiga$ano <= 2022),
  `Eng. Eletrica - SEE`                  = sa(antiga$curso == "Engenharia Elétrica - Sistemas Eletrônicos Embarcados"),
  `Biotecnologia (Palotina)`             = sa(antiga$curso == "Biotecnologia"),
  `Engenharia Agricola`                  = sa(antiga$curso == "Engenharia Agrícola"),
  `Fisica Bacharelado matutino`          = sa(antiga$curso == "Física" & antiga$grau == "Bacharelado" & antiga$turno == "M"),
  `Gestao Publica - Litoral`             = sa(antiga$curso == "Gestão Pública" & antiga$campus == "Campus Litoral (Matinhos)"),
  `Fisioterapia - Litoral`               = sa(antiga$curso == "Fisioterapia" & antiga$campus == "Campus Litoral (Matinhos)"),
  `Ciencias Exatas (liquido)`            = sa(antiga$curso == "Ciências Exatas") - sn(str_starts(nova$curso, "Ciências Exatas")),
  `Letras 2020-2025 (liquido)`           = sa(str_starts(antiga$curso, "Letras") & antiga$ano %in% 2020:2025) -
                                           sn(str_starts(nova$curso, "Letras") & nova$ano %in% 2020:2025))

regua("4c. A diferenca de concluintes separada por motivo")
print(data.frame(concluintes = motivos))
cat("\nsoma dos motivos:", sum(motivos),
    " | diferenca observada:", sum(antiga$conc) - sum(nova$conc[nova$ano %in% 2015:2025], na.rm = TRUE), "\n")
cat("agrupado: escopo", sum(motivos[1:2]), "| Letras pre-2020", motivos[3],
    "| cursos com vestibular ausentes", sum(motivos[4:7]), "| linhas faltando", sum(motivos[8:10]),
    "| residuos", sum(motivos[11:12]), "\n")

# ------------------------- 6. Mesmos numeros com campus / grau / turno trocados
junta_rotulos <- function(campus, grau, turno) {
  paste(sort(unique(paste(campus, grau, turno, sep = " / "))), collapse = " | ")
}

rot_nova <- nova |> group_by(ano, curso) |>
  summarise(rot_nova = junta_rotulos(campus, grau, turno), .groups = "drop")
rot_antiga <- antiga |> group_by(ano, curso) |>
  summarise(rot_antiga = junta_rotulos(campus, grau, turno), .groups = "drop")

rotulos_diferentes <- conc_par |>
  filter(abs(dif) <= 0.001) |>                      # o total bate
  inner_join(rot_antiga, by = c("ano", "curso")) |>
  inner_join(rot_nova,   by = c("ano", "curso")) |>
  filter(rot_antiga != rot_nova) |>                 # mas os rotulos nao
  group_by(curso, rot_antiga, rot_nova) |>
  summarise(anos = paste0(min(ano), "-", max(ano), " (", n(), ")"), .groups = "drop")

regua("5. Mesmos numeros com campus/grau/turno diferentes entre as bases")
cat("casos:", nrow(rotulos_diferentes), "\n\n")
print(as.data.frame(rotulos_diferentes))

# ---------------------------------- 7. Chaves repetidas no mesmo ano (na nova)
repetidas <- nova |> group_by(ano, chave) |> filter(n() > 1) |> ungroup()

resumo_repetidas <- repetidas |>
  group_by(chave) |>
  summarise(linhas = n(), pares = n_distinct(ano), cursos = n_distinct(curso),
            anos = paste0(min(ano), "-", max(ano)), .groups = "drop")

regua("6. Chave repetida no mesmo ano, na base nova (precisa somar)")
cat("linhas envolvidas:", nrow(repetidas), " | pares ano x chave:", sum(resumo_repetidas$pares), "\n\n")
print(as.data.frame(resumo_repetidas))

# -------------------------------- 8. Linhas identicas (duplicata de verdade)
dup_identicas <- nova |>
  group_by(ano, chave, curso, campus, grau, turno, mat, evad, conc) |>
  filter(n() > 1) |> ungroup() |>
  select(ano, curso, campus, grau, turno, mat, evad, conc)

regua("7. Linhas identicas na base nova (somar conta em dobro)")
print(as.data.frame(dup_identicas))
cat("\nA mesma duplicata na base antiga:\n")
print(as.data.frame(antiga |>
  semi_join(dup_identicas, by = c("ano", "curso", "campus", "grau", "turno")) |>
  select(ano, curso, campus, grau, turno, mat, evad, conc)))

# ------------------------------------------------- 9. 2026 é incompleto (não usamos)
razao_2026 <- nova |>
  filter(ano %in% c(2025, 2026)) |>
  group_by(ano) |>
  summarise(conc = sum(conc, na.rm = TRUE), mat = sum(mat, na.rm = TRUE), .groups = "drop")

regua("8. 2026 esta completo?")
print(as.data.frame(razao_2026))
cat("\nconcluintes 2026 / 2025 =",
    round(razao_2026$conc[razao_2026$ano == 2026] / razao_2026$conc[razao_2026$ano == 2025], 3), "\n")

# --------------------------------------------- 10. 2020 nas duas bases
regua("9. 2020 comparado com os anos vizinhos (aparece nas duas bases)")
print(as.data.frame(resumo_ano |> filter(ano %in% 2019:2021) |>
                      select(ano, mat_antiga, mat_nova, evad_antiga, evad_nova)))

# ----------------------------------------- 11. Celulas nao numericas na nova
# Precisa reler com col_types = "text": na leitura normal o readxl ja troca o
# travessao por NA (e so avisa "Expecting numeric ... got '-'").
nao_numericas <- read_excel(ARQ_NOVA, sheet = "Dados", col_types = "text") |>
  filter(if_any(c(`Matrículas`, Evadidos, Concluintes),
                ~ !is.na(.x) & is.na(suppressWarnings(as.numeric(.x))))) |>
  select(Ano, `Curso (Grad)`, `Situação`, `Matrículas`, Evadidos, Concluintes)

regua("10. Celulas de texto onde deveria haver numero (base nova)")
print(as.data.frame(nao_numericas))

# ----------------------------------- 12. Cobertura das series (para o cluster)
cobertura <- nova |>
  group_by(chave) |> summarise(anos = n_distinct(ano), .groups = "drop") |>
  count(anos, name = "n_chaves")

serie <- nova |> filter(ano <= 2025) |>
  group_by(chave, ano) |> summarise(conc = sum(conc, na.rm = TRUE), .groups = "drop") |>
  group_by(chave) |> filter(n() == 14) |>                 # 2012-2025 completos
  summarise(media_conc = mean(conc), .groups = "drop")

regua("11. Cobertura das series por curso (base nova)")
print(as.data.frame(cobertura))
cat("\nchaves com 2012-2025 completos:", nrow(serie),
    " | com media < 10 concluintes/ano:", sum(serie$media_conc < 10),
    " | mediana da media:", round(median(serie$media_conc), 1), "\n")

regua("FIM")
