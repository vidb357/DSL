data(iris)

# ANOVA for Sepal.Length
anova_sepal_length <- aov(Sepal.Length ~ Species, data = iris)
summary(anova_sepal_length)

# ANOVA for Sepal.Width
anova_sepal_width <- aov(Sepal.Width ~ Species, data = iris)
summary(anova_sepal_width)

# ANOVA for Petal.Length
anova_petal_length <- aov(Petal.Length ~ Species, data = iris)
summary(anova_petal_length)

# ANOVA for Petal.Width
anova_petal_width <- aov(Petal.Width ~ Species, data = iris)
summary(anova_petal_width)

