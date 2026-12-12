# Mar profundo como ponto central da evolução da forma corporal dos peixes

Trabalho prático de **Planeamento Experimental e Análise de Dados Biológicos**.

**Grupo:** Diogo Rosário (138683), Inês Reis (119428), Lucas Silva (118796)

## Questões

1. As dimensões corporais diferem entre o mar profundo e águas rasas? (PERMANOVA, betadisper, PCoA)
2. No mar profundo, há diferenças no alongamento relativo dos peixes consoante a sua família? (Kruskal-Wallis, Dunn com correção de Bonferroni)
3. A largura da boca dos peixes é influenciada pela profundidade? (teste de Wilcoxon)

## Ficheiros

| Ficheiro | Conteúdo |
|---|---|
| `PEADB_peixes_analises.R` | Script com as análises e os gráficos das três questões |
| `peixes.xlsx` | Dados usados no trabalho |

## Dados

Martinez, C. M., Friedman, S. T., Corn, K. A., Larouche, O., Price, S. A., & Wainwright, P. C. (2021). *The deep sea is a hot spot of fish body shape evolution* [Dataset]. Dryad. https://doi.org/10.25338/B8K048

As 8 medidas corporais já vêm corrigidas para o tamanho do corpo (por isso há valores negativos).

## Como correr

1. Colocar o script e o `peixes.xlsx` na mesma pasta.
2. No RStudio, definir essa pasta como pasta de trabalho (Files > More > Set As Working Directory).
3. Instalar os packages, se necessário: `install.packages(c("tidyverse", "readxl", "rstatix", "vegan", "car"))`
4. Correr o script do início ao fim.

O script grava na mesma pasta os gráficos usados na apresentação (`grafico_PCoA.png`, `qqplot_residuos_Q2.png`, `boxplot_familias_deep.png`, `qqplots_Mouth_width.png`, `boxplot_Mouth_width.png`) e a tabela das comparações significativas da Q2 (`dunn_bonferroni_significativos.csv`).

## Software e packages

Análises feitas em R (versão 4.6.1), com os packages:

- Wickham H, Averick M, Bryan J, Chang W, McGowan LD, François R, Grolemund G, Hayes A, Henry L, Hester J, Kuhn M, Pedersen TL, Miller E, Bache SM, Müller K, Ooms J, Robinson D, Seidel DP, Spinu V, Takahashi K, Vaughan D, Wilke C, Woo K, Yutani H (2019). Welcome to the tidyverse. *Journal of Open Source Software*, 4(43), 1686. https://doi.org/10.21105/joss.01686
- Wickham H, Bryan J. *readxl: Read Excel Files*. R package. https://doi.org/10.32614/CRAN.package.readxl
- Kassambara A. *rstatix: Pipe-Friendly Framework for Basic Statistical Tests*. R package. https://doi.org/10.32614/CRAN.package.rstatix
- Oksanen J, Simpson G, Blanchet F, Kindt R, Legendre P, Minchin P, et al. *vegan: Community Ecology Package*. R package. https://doi.org/10.32614/CRAN.package.vegan
- Fox J, Weisberg S (2019). *An R Companion to Applied Regression*, Third edition. Sage, Thousand Oaks CA. (package `car`)

As referências completas, com a versão de cada package, obtêm-se com a secção `citation` no fim do script.
