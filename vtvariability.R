
# Vaughan-Williams, Katherine, Steven Moran & Sam Kirkham. 2024. Dimensions of structure and variability in the human vocal tract. Proc. ISSP 2024 - 13th International Seminar on Speech Production 274-277. 
# http://doi.org/10.21437/issp.2024-69


# read and format data ----------------------------------------------------

library(tidyverse)

# read data + minor processing
d <- read_csv("kvw_data.csv") |>
  na.omit() |> # every other row is empty
  mutate(Sex = factor(Sex), Subject = factor(Subject))

# rename some things for nicer appearance on plots
d <- d |> 
  mutate(Sex = case_when(Sex == "F" ~ "Female", Sex == "M" ~ "Male"), Sex = factor(Sex)) |> 
  rename("Tongue Area (mm²)" = `Tongue Area (mm2)`)


# correlations ------------------------------------------------------------

library(ggcorrplot)

d |> 
  select(-Subject, -Sex) |> 
  #mutate_all(scale) |> # test scaling just in case (no difference)
  cor() |> 
  ggcorrplot(hc.order = TRUE, outline.col = "white", lab=TRUE, type = "lower")



# conditional inference trees ---------------------------------------------

# notes
# ...In all cases we use every column in the data set (except for the outcome variable) as a predictor -> if you want to drop some predictors then just de-select those before fitting the model
# ...variables with no sig predictors (only one node) are: palate height, subject -- so I haven't bothered with model visualisations for these
# ...if you have a model with no predictors ggparty() can get a bit upset -> in that case, just save the partykit::ctree model as 'ct' and use plot(ct)

library(partykit)
library(ggparty)

# fit model: predict VT length
d |>
  partykit::ctree(`VT length (mm)` ~ ., data = _)  |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
    geom_boxplot(aes(x = "", y = `VT length (mm)`)), xlab("\nTerminal node"), ylab("VT Length (mm)")),
    shared_axis_labels = TRUE)

# fit model: predict sex
# note: we plot using geom_bar instead of geom_boxplot as we're now dealing with categorical data (although you can change to a different plot method too)
d |>
  partykit::ctree(Sex ~ ., data = _)  |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
    geom_bar(aes(y = Sex)), xlab("\nTerminal node"), ylab("Count")),
    shared_axis_labels = TRUE)

# fit model: predict palate length
d |>
  partykit::ctree(`Palate Length (mm)` ~ ., data = _) |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
      geom_boxplot(aes(x = "", y = `Palate Length (mm)`)), xlab("\nTerminal node"), ylab("Palate length (mm)")), shared_axis_labels = TRUE)

# fit model: predict tongue length
d |>
  partykit::ctree(`Tongue Length (mm)` ~ ., data = _) |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
      geom_boxplot(aes(x = "", y = `Tongue Length (mm)`)), xlab("\nTerminal node"), ylab("Tongue length (mm)")), shared_axis_labels = TRUE)

# fit model: predict tongue area
d |>
  partykit::ctree(`Tongue Area (mm²)` ~ ., data = _) |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
      geom_boxplot(aes(x = "", y = `Tongue Area (mm²)`)), xlab("\nTerminal node"), ylab("Tongue area (mm²)")), shared_axis_labels = TRUE)

# fit model: predict weight
d |>
  partykit::ctree(`Weight (kg)` ~ ., data = _) |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
    geom_boxplot(aes(x = "", y = `Weight (kg)`)), xlab("\nTerminal node"), ylab("Weight (kg)")),
    shared_axis_labels = TRUE)

# fit model: predict height
d |>
  partykit::ctree(`Height (cm)` ~ ., data = _) |> 
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
      geom_boxplot(aes(x = "", y = `Height (cm)`)), xlab("\nTerminal node"), ylab("Height (cm)")),
    shared_axis_labels = TRUE)

# fit model: predict BMI
d |>
  partykit::ctree(BMI ~ ., data = _) |>
  ggparty() +
  geom_edge() +
  geom_edge_label() +
  geom_node_label(aes(label = splitvar), ids = "inner") +
  geom_node_plot(gglist = list(
      geom_boxplot(aes(x = "", y = BMI)), xlab("\nTerminal node"), ylab("BMI")), shared_axis_labels = TRUE)
