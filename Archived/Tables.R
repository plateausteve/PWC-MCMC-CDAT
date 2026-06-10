# Create tables for paper
library(dplyr)
install.packages("flextable")
library(flextable)
library(officer)



load("pairDataCDAT.1.Rda")

item_counts <- bind_rows(
  pairDataCDAT %>% count(item = itemj1, name = "Count_j1"),
  pairDataCDAT %>% count(item = itemj2, name = "Count_j2")
) %>%
  group_by(item) %>%
  summarise(
    Total = sum(Count_j1, na.rm = TRUE) + sum(Count_j2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(item)


ft <- flextable(item_counts) %>%
  set_caption("Frequencies of Item Appearances in Pairwise Comparisons") %>%
  autofit()

# Export to Word
doc <- read_docx() %>%
  body_add_par("Table 1", style = "heading 1") %>%
  body_add_flextable(ft)

print(doc, target = "apa_table.docx")


judge_counts <- pairDataCDAT %>%
  count(judge, name = "Comparisons") %>%
  arrange(Comparisons)

ft <- flextable(judge_counts) %>%
  set_caption("Frequencies of Comparisons by Judge") %>%
  autofit()

# Export to Word
doc <- read_docx() %>%
  body_add_flextable(ft)


print(doc, target = "apa_table_judges.docx")
