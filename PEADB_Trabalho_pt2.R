# =====================================================================
# Planeamento Experimental e Análise de Dados Biológicos
# Trabalho prático: Mar profundo como ponto central da evolução da forma corporal dos peixes
# Grupo: Diogo Rosário (138683), Inês Reis (119428), Lucas Silva (118796)
#
# Dados // data: Martinez et al. (2021), Dryad, https://doi.org/10.25338/B8K048
#
# Q1: As dimensões corporais diferem entre o mar profundo e águas rasas?
# Q2: No mar profundo, há diferenças no alongamento relativo dos peixes consoante a sua família?
# Q3: A largura da boca dos peixes é influenciada pela profundidade?
# =====================================================================


# estabelecer a pasta de trabalho ----
## 1. clicar na tab 'Files'
## 2. ir até à pasta onde está o ficheiro peixes.xlsx -- clicar nos '...' se necessário
## 3. clicar em 'More'
## 4. escolher 'Set as working directory'

## 1. click on the 'Files' tab
## 2. go to the folder where peixes.xlsx is -- click on '...' if necessary
## 3. click on 'More'
## 4. choose 'Set as working directory'


# packages necessários // necessary packages ----

# se algum der erro 'package not found' fazer install.packages('NOME_DO_PACKAGE')
# if any gives an error 'package not found' run install.packages('PACKAGE_NAME')

library(tidyverse)
library(readxl)
library(rstatix)
library(vegan)
library(car)


# carregar os dados // load the dataset ----

peixes <- read_excel("peixes.xlsx") %>%                     # 'lê o ficheiro excel e depois...' // 'read the excel file and then...'
  mutate(across(Standard_length:Min_caudalpeduncle_width,  # 'nas colunas das 8 medidas...' // 'in the columns of the 8 measurements...'
                ~ as.numeric(gsub(",", ".", .x))))         # '...troca vírgulas por pontos e transforma em números' // '...replace commas with dots and convert to numbers'

# no excel as medidas estão guardadas como texto, por isso é preciso convertê-las
# // in the excel file the measurements are stored as text, so they need to be converted

sum(is.na(peixes))          # confirmar que a conversão não criou missing values -- deve dar 0 // check that the conversion created no missing values -- should be 0
table(peixes$depth_group)   # nr de espécies por zona de profundidade // number of species per depth zone

# NOTA: as medidas já vêm corrigidas para o tamanho corporal (por isso há valores negativos)
# NOTE: the measurements are already corrected for body size (that is why there are negative values)

# nomes das 8 dimensões corporais // names of the 8 body dimensions
variaveis <- c("Standard_length", "Max_body_depth", "Max_fish_width", "Head_depth",
               "Lower_jaw_length", "Mouth_width",
               "Min_caudalpeduncle_depth", "Min_caudalpeduncle_width")


# =====================================================================
# Q1: As dimensões corporais diferem entre o mar profundo e águas rasas? ----
# Q1: Do body dimensions differ between the deep sea and shallow waters?
# =====================================================================

# H0: As dimensões são semelhantes em shallow e deep.
# H1: As dimensões são diferentes em shallow e deep.

# H0: Body dimensions are similar in shallow and deep.
# H1: Body dimensions are different in shallow and deep.

# dados independentes // independent data

## 1. filtrar dados // filter the data ----
dados_filtrados <- peixes %>%                         # 'pega na tabela peixes e depois...' // 'take the peixes table and then...'
  filter(depth_group %in% c("shallow", "deep"))       # 'mantém só os grupos shallow e deep' // 'keep only the shallow and deep groups'

## 2. pressupostos // assumptions ----
### normalidade // normality ----
# H0: a distribuição é semelhante a uma distribuição Normal
# H1: a distribuição é diferente de uma distribuição Normal

# H0: the distribution is similar to a Normal distribution
# H1: the distribution is different from a Normal distribution

tapply(dados_filtrados$Standard_length,   # 'aplica à variável Standard_length...' // 'apply to the Standard_length variable...'
       dados_filtrados$depth_group,       # '...em cada grupo de profundidade...' // '...in each depth group...'
       shapiro.test)                      # '...o teste de Shapiro' // '...the Shapiro test'
# p-value < 0.05, logo os dados não apresentam normalidade
# // p-value < 0.05, so the data are not normally distributed

dados_filtrados$Max_body_depth <- as.numeric(gsub(",", ".", dados_filtrados$Standard_length))
tapply(dados_filtrados$Max_body_depth, dados_filtrados$depth_group, shapiro.test)
# p-value < 0.05, logo os dados não apresentam normalidade
# // p-value < 0.05, so the data are not normally distributed

### homogeneidade de variâncias // homogeneity of variances ----
# H0: a variância é semelhante em shallow e deep
# H1: a variância é diferente em shallow e deep

# H0: the variance is similar in shallow and deep
# H1: the variance is different in shallow and deep

leveneTest(Standard_length ~ as.factor(depth_group),   # 'aplica o teste de Levene de acordo com a profundidade' // 'apply the Levene test according to depth'
           data = dados_filtrados)
# p-value < 0.05: não há homogeneidade de variâncias
# // p-value < 0.05: there is no homogeneity of variances

# os pressupostos não se cumprem -> testes não-paramétricos
# // the assumptions are not met -> non-parametric tests

## 3. PERMANOVA ----
# H0: A composição dos grupos shallow e deep é semelhante.
# H1: A composição dos grupos shallow e deep é diferente.

# H0: The composition of the shallow and deep groups is similar.
# H1: The composition of the shallow and deep groups is different.

matriz_morfologia <- dados_filtrados %>%   # 'pega nos dados filtrados e depois...' // 'take the filtered data and then...'
  select(all_of(variaveis))                # 'escolhe só as 8 dimensões corporais' // 'select only the 8 body dimensions'

set.seed(123) # é um teste com permutações, por isso é necessário estabelecer a seed // permutation test, so we set the seed
resultado_permanova <- adonis2(  # guardar o resultado da permanova num objeto // save the permanova result into an object
  matriz_morfologia ~ depth_group,   # como as dimensões variam de acordo com a profundidade // how the dimensions vary according to depth
  data = dados_filtrados,            # a tabela onde está a coluna 'depth_group' // the table where the 'depth_group' column is
  method = "euclidean",              # distâncias euclidianas // euclidean distances
  permutations = 999                 # o nr de permutações // the number of permutations
)

resultado_permanova # chamar o objeto para ver o resultado // call the object to see the result

# CONCLUSÃO
# Existem diferenças significativas nas dimensões corporais entre os grupos shallow e deep
# (PERMANOVA, pseudo-F = 320,15; R2 = 0,121; p = 0,001). Aceitamos H1, rejeitamos H0.
# R2 = 0,12: a profundidade explica cerca de 12% das diferenças nas dimensões corporais.

# CONCLUSION
# There are significant differences in body dimensions between the shallow and deep groups
# (PERMANOVA, pseudo-F = 320.15; R2 = 0.121; p = 0.001). We accept H1, we reject H0.
# R2 = 0.12: depth explains about 12% of the differences in body dimensions.

## 4. betadisper ----
# H0: A dispersão multivariada é homogénea entre shallow e deep.
# H1: A dispersão multivariada difere entre shallow e deep.

# H0: Multivariate dispersion is homogeneous between shallow and deep.
# H1: Multivariate dispersion differs between shallow and deep.

distancias <- vegdist(matriz_morfologia,      # calcular a matriz de distâncias... // calculate the distance matrix...
                      method = "euclidean")   # ...euclidianas // ...euclidean

permdisp <- betadisper(distancias,                     # usar as distâncias euclidianas // use the euclidean distances
                       group = dados_filtrados$depth_group) # indicar o grupo no formato tabela$coluna // state the group as table$column

set.seed(123) # é um teste com permutações // it is a permutation test
permutest(permdisp,            # teste de permutações para ter o p-value // permutation test to get the p-value
          permutations = 999)  # o nr de permutações // the number of permutations

permdisp # dispersão média (distância ao centroide) de cada grupo // mean dispersion (distance to centroid) of each group

# CONCLUSÃO
# Os grupos também diferem significativamente na sua dispersão multivariada
# (betadisper, pseudo-F = 164,44; p = 0,001). Aceitamos H1, rejeitamos H0.
# O grupo deep tem uma dispersão muito maior (1,4352) do que o shallow (0,9665).

# CONCLUSION
# The groups also differ significantly in their multivariate dispersion
# (betadisper, pseudo-F = 164.44; p = 0.001). We accept H1, we reject H0.
# The deep group has a much greater dispersion (1.4352) than the shallow group (0.9665).

## 5. PCoA ----
df_pcoa <- as.data.frame(permdisp$vectors[, 1:2])   # ir buscar as coordenadas da PCoA ao betadisper // get the PCoA coordinates from betadisper
df_pcoa$depth_group <- dados_filtrados$depth_group   # adicionar a coluna da profundidade // add the depth column

var_eixos <- round(100 * (permdisp$eig[1:2] / sum(permdisp$eig)), 1)  # percentagem explicada por cada eixo // percentage explained by each axis

ggplot(df_pcoa, aes(x = PCoA1, y = PCoA2,       # eixos da PCoA // PCoA axes
                    color = depth_group)) +     # colorir de acordo com a profundidade // color according to depth
  geom_point(alpha = 0.5, size = 2) +           # pontos semi-transparentes // semi-transparent points
  scale_color_manual(values = c("deep" = "#1f4e78", "shallow" = "#e67e22"),       # seleção das cores // color selection
                     labels = c("Mar Profundo (deep)", "Águas Rasas (shallow)")) + # nomes na legenda // legend labels
  labs(title = "PCoA - Dimensões Corporais",                  # título do gráfico // plot title
       x = paste0("PCoA 1 (", var_eixos[1], "%)"),            # eixo x com a percentagem // x axis with percentage
       y = paste0("PCoA 2 (", var_eixos[2], "%)"),            # eixo y com a percentagem // y axis with percentage
       color = "Profundidade") +                              # título da legenda // legend title
  theme_minimal()                                             # tema geral // general theme

ggsave("grafico_PCoA.png", width = 8, height = 6, dpi = 300, bg = "white") # guardar o gráfico // save the plot


# =====================================================================
# Q2: No mar profundo, há diferenças no alongamento relativo dos peixes consoante a sua família? ----
# Q2: In the deep sea, are there differences in the relative elongation of fish among families?
# =====================================================================

# NOTA: Standard_length não é o comprimento em cm; está corrigido para o tamanho corporal
# (valores altos = corpo mais alongado; valores baixos = corpo mais curto/alto)
# NOTE: Standard_length is not the length in cm; it is corrected for body size
# (high values = more elongated body; low values = shorter/deeper body)

# H0: O alongamento dos peixes é semelhante em todas as famílias.
# H1: O alongamento dos peixes é diferente em pelo menos uma família.

# H0: Fish elongation is similar in all families.
# H1: Fish elongation is different in at least one family.

## 1. preparar os dados // prepare the data ----
dados_deep <- peixes %>%            # 'pega na tabela peixes e depois...' // 'take the peixes table and then...'
  filter(depth_group == "deep") %>% # 'mantém só as espécies do mar profundo (> 1000 m) e depois...' // 'keep only deep-sea species (> 1000 m) and then...'
  group_by(family) %>%              # 'agrupa por família e depois...' // 'group by family and then...'
  filter(n() >= 3) %>%              # 'mantém só as famílias com pelo menos 3 espécies e depois...' // 'keep only families with at least 3 species and then...'
  ungroup() %>%                     # 'desagrupa e depois...' // 'ungroup and then...'
  mutate(family = factor(family))   # 'transforma a coluna família num fator' // 'turn the family column into a factor'

dados_deep %>%  # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  count(family) # 'conta o nr de espécies em cada família' -- 33 famílias // 'count the number of species per family' -- 33 families

## 2. pressupostos: normalidade // assumptions: normality ----
# H0: a distribuição do alongamento é semelhante a uma distribuição Normal
# H1: a distribuição do alongamento é diferente de uma distribuição Normal

# H0: the distribution of elongation is similar to a Normal distribution
# H1: the distribution of elongation is different from a Normal distribution

normalidade <- dados_deep %>%     # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  group_by(family) %>%            # 'agrupa os dados por família e depois...' // 'group the data by family and then...'
  shapiro_test(Standard_length)   # 'realiza o teste de Shapiro em cada família' // 'run the Shapiro test in each family'

normalidade %>%     # 'pega no resultado do Shapiro e depois...' // 'take the Shapiro result and then...'
  filter(p < 0.05)  # 'mostra só as famílias com p < 0.05' // 'show only the families with p < 0.05'

# p-value < 0.05 em 4 famílias (Myctophidae, Phosichthyidae, Serrivomeridae, Stomiidae);
# rejeitamos H0 nessas famílias: o alongamento não segue uma distribuição Normal
# // p-value < 0.05 in 4 families; we reject H0 in those families: elongation is not normally distributed

# QQ-plot dos resíduos // QQ-plot of the residuals
modelo <- lm(Standard_length ~ family, data = dados_deep)   # modelo com a família como fator // model with family as factor

png("qqplot_residuos_Q2.png", width = 1400, height = 1100, res = 200) # abrir o ficheiro do gráfico // open the plot file
qqnorm(residuals(modelo), main = "QQ-Plot dos Resíduos")              # QQ-plot dos resíduos // QQ-plot of the residuals
qqline(residuals(modelo), col = "red", lwd = 2)                       # linha de referência // reference line
dev.off()                                                             # fechar e guardar o ficheiro // close and save the file

# os pontos afastam-se da linha vermelha nas pontas -> não seguem uma distribuição Normal
# // the points move away from the red line at the ends -> not normally distributed

## 3. pressupostos: homogeneidade de variâncias // assumptions: homogeneity of variances ----
# H0: a variância do alongamento é semelhante entre famílias
# H1: pelo menos uma família tem uma variância diferente

# H0: the variance of elongation is similar among families
# H1: at least one family has a different variance

dados_deep %>%                          # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  levene_test(Standard_length ~ family) # 'aplica o teste de Levene ao alongamento de acordo com a família' // 'apply the Levene test to elongation according to family'

# p-value < 0.05 (p = 0,0007); rejeitamos H0: as variâncias não são homogéneas entre famílias
# // p-value < 0.05 (p = 0.0007); we reject H0: variances are not homogeneous among families

# pressupostos não cumpridos + fator com mais de 2 níveis -> Kruskal-Wallis + Dunn
# // assumptions not met + factor with more than 2 levels -> Kruskal-Wallis + Dunn

## 4. Kruskal-Wallis ----
dados_deep %>%                           # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  kruskal_test(Standard_length ~ family) # 'aplica o teste de Kruskal-Wallis de acordo com a família' // 'apply the Kruskal-Wallis test according to family'

### tamanho do efeito // effect size ----
dados_deep %>%                              # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  kruskal_effsize(Standard_length ~ family) # 'calcula o tamanho do efeito (epsilon²; aparece como eta2[H])' // 'calculate the effect size (epsilon²; shown as eta2[H])'

# 0.01 a < 0.06 efeito pequeno; 0.06 a < 0.14 efeito moderado; >= 0.14 efeito grande
# // 0.01 to < 0.06 small effect; 0.06 to < 0.14 moderate effect; >= 0.14 large effect

## 5. post-hoc: Dunn com correção de Bonferroni // Dunn with Bonferroni correction ----
# o Kruskal-Wallis só diz que EXISTE pelo menos uma diferença; o Dunn diz QUAIS os pares que diferem
# com 33 famílias há 528 comparações -> é preciso corrigir o p-value (Bonferroni)
# // Kruskal-Wallis only says that at least one difference EXISTS; Dunn says WHICH pairs differ
# // with 33 families there are 528 comparisons -> the p-value must be corrected (Bonferroni)

dunn <- dados_deep %>%                      # 'pega na tabela dados_deep e depois...' // 'take the dados_deep table and then...'
  dunn_test(Standard_length ~ family,       # 'aplica o teste de Dunn de acordo com a família...' // 'apply the Dunn test according to family...'
            p.adjust.method = "bonferroni") # '...e corrige os p-values com Bonferroni' // '...and correct the p-values with Bonferroni'

dunn_signif <- dunn %>%    # 'pega no resultado do Dunn e depois...' // 'take the Dunn result and then...'
  filter(p.adj < 0.05) %>% # 'mantém só as comparações com p-value corrigido < 0.05 e depois...' // 'keep only comparisons with adjusted p-value < 0.05 and then...'
  arrange(p.adj)           # 'ordena do p-value mais pequeno para o maior' // 'sort from the smallest to the largest p-value'

nrow(dunn)        # nr total de comparações (528) // total number of comparisons (528)
nrow(dunn_signif) # nr de comparações significativas (69) // number of significant comparisons (69)

dunn_signif %>%                                           # 'pega nas comparações significativas e depois...' // 'take the significant comparisons and then...'
  select(group1, group2, n1, n2, statistic, p, p.adj) %>% # 'escolhe só estas colunas e depois...' // 'select only these columns and then...'
  write_csv("dunn_bonferroni_significativos.csv")         # 'guarda num ficheiro .csv' // 'save to a .csv file'

# CONCLUSÃO
# Pelo menos uma família de mar profundo apresenta um alongamento relativo diferente
# (Kruskal-Wallis, H = 230, gl = 32, p < 0,001; epsilon² = 0,80, efeito grande). Rejeitamos H0.
# Das 528 comparações, 69 foram significativas (Dunn, correção de Bonferroni).
# As diferenças concentram-se nos extremos: famílias muito alongadas (enguias) vs pouco alongadas (ex. Psychrolutidae).

# CONCLUSION
# At least one deep-sea family shows a different relative elongation
# (Kruskal-Wallis, H = 230, df = 32, p < 0.001; epsilon² = 0.80, large effect). We reject H0.
# Of the 528 comparisons, 69 were significant (Dunn, Bonferroni correction).
# Differences are concentrated at the extremes: very elongated families (eels) vs little elongated ones (e.g. Psychrolutidae).

## 6. boxplot ----
set.seed(616) # o geom_jitter tem aleatorização // geom_jitter has randomization

ggplot(dados_deep, aes(x = reorder(family, Standard_length, FUN = median), # famílias ordenadas pela mediana // families sorted by median
                       y = Standard_length)) +                             # eixo y: alongamento // y axis: elongation
  geom_boxplot(fill = "#2b5c8f", color = "black", alpha = 0.8,             # caixas // boxes
               outlier.shape = NA) +                                       # sem outliers (já aparecem nos pontos) // no outliers (already shown as points)
  geom_jitter(width = 0.15, size = 1) +                                    # cada ponto é uma espécie // each point is a species
  labs(title = "Comprimento Padrão por Família no Mar Profundo (> 1000 m)",                                   # título // title
       subtitle = "Famílias com n ≥ 3 espécies; dif = nr de diferenças significativas (Dunn, Bonferroni)",   # subtítulo // subtitle
       x = "Família",                                                                                        # eixo x // x axis
       y = "Standard Length (padronizado)") +                                                                # eixo y // y axis
  theme_bw() +                                                             # tema preto e branco // black and white theme
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 10))      # nomes das famílias na diagonal // family names at an angle

ggsave("boxplot_familias_deep.png", width = 10, height = 6, dpi = 300, bg = "white") # guardar o gráfico // save the plot


# =====================================================================
# Q3: A largura da boca dos peixes é influenciada pela profundidade? ----
# Q3: Is fish mouth width influenced by depth?
# =====================================================================

# H0: A largura da boca é semelhante em ambas as profundidades.
# H1: A largura da boca é diferente entre profundidades.

# H0: Mouth width is similar at both depths.
# H1: Mouth width is different between depths.

# dados independentes // independent data

## 1. preparar os dados // prepare the data ----
dados_boca <- peixes %>%                                   # 'pega na tabela peixes e depois...' // 'take the peixes table and then...'
  filter(depth_group %in% c("shallow", "deep")) %>%        # 'mantém só shallow e deep e depois...' // 'keep only shallow and deep and then...'
  mutate(depth_group = factor(depth_group))                # 'transforma a profundidade num fator' // 'turn depth into a factor'

## 2. pressupostos: normalidade (QQ-plot) // assumptions: normality (QQ-plot) ----
png("qqplots_Mouth_width.png", width = 2000, height = 1000, res = 200) # abrir o ficheiro do gráfico // open the plot file
par(mfrow = c(1, 2))                                                   # 2 gráficos lado a lado // 2 plots side by side

qqnorm(dados_boca$Mouth_width[dados_boca$depth_group == "shallow"], main = "QQ-Plot: Shallow") # águas rasas // shallow
qqline(dados_boca$Mouth_width[dados_boca$depth_group == "shallow"], col = "red", lwd = 2)

qqnorm(dados_boca$Mouth_width[dados_boca$depth_group == "deep"], main = "QQ-Plot: Deep")       # mar profundo // deep
qqline(dados_boca$Mouth_width[dados_boca$depth_group == "deep"], col = "red", lwd = 2)

dev.off() # fechar e guardar o ficheiro // close and save the file

# comparados lado a lado, os pontos afastam-se da linha vermelha (sobretudo nas extremidades):
# não seguem uma distribuição Normal
# // side by side, the points move away from the red line (especially at the ends):
# // they do not follow a Normal distribution

## 3. teste de Wilcoxon (Mann-Whitney) // Wilcoxon test (Mann-Whitney) ----
resultado_wilcox <- wilcox.test(Mouth_width ~ depth_group,  # comparar a largura da boca entre shallow e deep // compare mouth width between shallow and deep
                                data = dados_boca)

resultado_wilcox # ver o resultado (estatística W e p-value) // see the result (W statistic and p-value)

## 4. média e desvio padrão por grupo // mean and standard deviation per group ----
round(tapply(dados_boca$Mouth_width, dados_boca$depth_group, mean), 3) # médias // means
round(tapply(dados_boca$Mouth_width, dados_boca$depth_group, sd), 3)   # desvios-padrão // standard deviations

# CONCLUSÃO
# A largura da boca difere entre profundidades (Wilcoxon, p-value = 6.634e-09). Aceitamos H1, rejeitamos H0.
# Os peixes de mar profundo têm a boca mais larga (shallow -0,048 ± 0,445; deep 0,082 ± 0,446),
# mas ambos os grupos têm uma dispersão (desvio-padrão) praticamente idêntica.

# CONCLUSION
# Mouth width differs between depths (Wilcoxon, p-value = 6.634e-09). We accept H1, we reject H0.
# Deep-sea fish have wider mouths (shallow -0.048 ± 0.445; deep 0.082 ± 0.446),
# but both groups have practically identical dispersion (standard deviation).

## 5. boxplot ----
ggplot(dados_boca, aes(x = depth_group, y = Mouth_width, fill = depth_group)) +    # largura da boca por profundidade // mouth width by depth
  geom_boxplot(alpha = 0.8, outlier.shape = 16) +                                  # caixas com outliers // boxes with outliers
  scale_fill_manual(values = c("deep" = "#1f4e78", "shallow" = "#e67e22")) +       # seleção das cores // color selection
  labs(title = "Largura da Boca por Zona de Profundidade",                         # título // title
       x = "Zona de Profundidade",                                                 # eixo x // x axis
       y = "Mouth width (padronizado)") +                                          # eixo y // y axis
  theme_minimal() +                                                                # tema geral // general theme
  theme(legend.position = "none")                                                  # sem legenda (os nomes já estão no eixo x) // no legend (names already on the x axis)

ggsave("boxplot_Mouth_width.png", width = 7, height = 5, dpi = 300, bg = "white") # guardar o gráfico // save the plot


# citation ----
citation()                       # R
citation(package = 'tidyverse')
citation(package = 'readxl')
citation(package = 'rstatix')
citation(package = 'vegan')
citation(package = 'car')

# dados // data (não são um package // not a package):
# Martinez, C. M., Friedman, S. T., Corn, K. A., Larouche, O., Price, S. A., & Wainwright, P. C. (2021).
#   The deep sea is a hot spot of fish body shape evolution [Dataset]. Dryad.
#   https://doi.org/10.25338/B8K048
