library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(forcats)

iris <- read.csv("data/iris.csv")



colSums(is.na(iris))
iris$Species <- as.factor(iris$Species)
##Correrlo solo las veces que quiera borrar
#iris <- iris [, -1]
```
class(iris$Species)
class(iris$Sepal.Length)

iris$Species <- as.factor(iris$Species)


promedio_iris <- iris %>%
  group_by(Species) %>%
  summarise(promedio_petal = mean(Petal.Length))

longitud_promedio <- ggplot(
  promedio_iris,
  aes(
    x = reorder(Species, promedio_petal),
    y = promedio_petal,
    fill = promedio_petal
  )
) +
  geom_col() +
  coord_flip()

longitud_promedio

ggsave(
  filename = "figures/grafica_promedio.png",
  plot = longitud_promedio,
  width = 8,
  height = 5,
  dpi = 300
)


relacion_petalo <- ggplot(
  iris,
  aes(Petal.Length, Petal.Width, color = Species)
) +
  geom_point()

relacion_petalo

ggsave(
  filename = "figures/grafica_relacion_petal.png",
  plot = relacion_petalo,
  width = 8,
  height = 5,
  dpi = 300
)

boxplot(
  Petal.Length ~ Species,
  data = iris,
  col = c("#80BCBD", "#AAD9BB", "#FF6868"),
  main = "Longitud del pétalo por especie",
  xlab = "Especie",
  ylab = "Longitud del pétalo"
)


r_sepalow_petall <- ggplot(
  iris,
  aes(Petal.Length, Sepal.Width, color = Species)
) +
  geom_point()

r_sepalow_petall

ggsave(
  filename = "figures/grafica_petalo_sepalo.png",
  plot = r_sepalow_petall,
  width = 8,
  height = 5,
  dpi = 300
)