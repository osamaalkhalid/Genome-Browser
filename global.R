library(shiny)
library(dplyr)

chroms <- c(1:22, "X", "Y")
chr_sizes <- c(
  249250621, 243199373, 198022430, 191154276, 180915260, 171115067,
  159138663, 146364022, 141213431, 135534747, 135006516, 133851895,
  115169878, 107349540, 102531392, 90354753, 81195210, 78077248,
  59128983, 63025520, 48129895, 51304566, 155270560, 59373566
)
source("genome_sql.R",local=TRUE,encoding="UTF-8")
defaults <- intersect(effects, c("missense_variant", "frameshift_variant", "exon_variant",
                                "stop_gained", "stop_lost", "start_lost",
                                "5_prime_UTR_premature_start_codon_gain_variant"))
types <- c("Baz değişimi" = "single base substitution", "Delesyon" = "deletion of <=200bp",
           "İnsersiyon" = "insertion of <=200bp")
fmt <- function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)
subset_donor <- function(data, key) if (key == "*") data else data[data$donor == key, ]
source("access.R",local=TRUE,encoding="UTF-8")
source("views.R",local=TRUE,encoding="UTF-8")
