library(dplyr)                  # for data manipulation (filter, mutate, summarize)
library(data.table)             # for fast data manipulation for large datasets
library(crosstable)             # create summary tables for descriptive statistics
library(flextable)              # format tables more pleasing
library (ggplot2)
library(scales)
library(geobr)                  # Package for drawing maps for Brazil
library(sf)                     # Simple Features package to analyse spacial data
library(sidrar)                 # Package to get Brazil's population info
library(jsonlite)               # Package to deal with json files


setwd("C:/Users/brisa/Documents/HPV")

#==================Data Testing

#Read in the fisrt data file from 2020 and the latest from 2026 to check for homogeneicity of variable names
jan20 <- read.delim(
  unz("PNI_data/2020/vacinacao_jan_2020_csv.zip", "vacinacao_jan_2020.csv"),
  sep=";",
  stringsAsFactors=FALSE
)

jan26 <- read.delim(
  unz("PNI_data/2026/vacinacao_jan_2026_csv.zip", "vacinacao_jan_2026.csv"),
  sep=";",
  stringsAsFactors=FALSE
)

#Check if there are variables unique in 2020 or in 2026; both have 56 variabled total
setdiff(names (jan20), names (jan26))
setdiff (names(jan26), names (jan20))

#get column names and storage them as they have been kept conistent through all the years
col_names <- names(jan20)

#Checking inputs in the variables that contain information about vaccine type
#2020
#Returns: "Vacina HPV quadrivalente" "Vacina HPV bivalente"
unique (jan20$ds_vacina)
#Returns:"HPV4" "HPV2"
unique (jan20$sg_vacina)

#2026
#Returns: "HPV4" "HPV2" "HPV9"
unique (jan26$sg_vacina)

#check if there are missing values in the whole dataset
#Dataset is complete
table (jan20$ds_vacina, useNA = "always")

#Same but with crosstable
crosstable (jan20[jan20$ds_vacina %in% c("Vacina HPV quadrivalente", "Vacina HPV bivalente"),],
            showNA = "always") %>%
  as_flextable()

#Check counts for HPV vaccination for both variables used
table (jan20$ds_vacina[jan20$ds_vacina == c("Vacina HPV quadrivalente", "Vacina HPV bivalente")])

table (jan20$sg_vacina[jan20$sg_vacina == c("HPV4", "HPV2")])

#creates a subset dataframe just for HPV vaccination for jan 2020
sub <- subset(jan20, sg_vacina %in% c("HPV4", "HPV2"))


#==================Data Extraction
#2021
# find all zip files
files <- list.files(
  "PNI_data/2021",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv21 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv21, "hpv2021.rds")

#exposrt to .csv
fwrite (hpv21, "hpv2021.csv", sep = ";")


#2022
# find all zip files
files <- list.files(
  "PNI_data/2022",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv22 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv22, "hpv2022.rds")

#exposrt to .csv
fwrite (hpv22, "hpv2022.csv", sep = ";")

#2023
# find all zip files
files <- list.files(
  "PNI_data/2023",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv23 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv23, "hpv2023.rds")

#exposrt to .csv
fwrite (hpv23, "hpv2023.csv", sep = ";")

#2024
# find all zip files
files <- list.files(
  "PNI_data/2024",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv24 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv24, "hpv2024.rds")

#exposrt to .csv
fwrite (hpv24, "hpv2024.csv", sep = ";")

#2025
# find all zip files
files <- list.files(
  "PNI_data/2025",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv25 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv25, "hpv2025.rds")

#exposrt to .csv
fwrite (hpv25, "hpv2025.csv", sep = ";")

#2026
# find all zip files
files <- list.files(
  "PNI_data/2026",
  pattern = "\\.zip$",
  full.names = TRUE,
  recursive = TRUE   # look inside subfolders for each year
)


#Create the list before running the loop to storage all the datasets created for each month
hpv_list <- list()

#Run the loop; use the known column names collected earlier
for (f in files) {
  #To print and check on file progress
  print(f)
  
  #Unzips the file and reads in the .csv
  dt <- fread(
    cmd = paste("unzip -p", shQuote(f)),
    sep = ";",
    encoding = "Latin-1",
    header = FALSE
  )
  
  # assign the known column names
  setnames(dt, col_names)
  
  #Extracts just the HPV vaccination 
  dt_hpv <- dt[sg_vacina %in% c("HPV","HPV2","HPV4","HPV9")]
  
  #storage the hpv vaccination data for that month into a list; later will joing all the monthly vaccination data into a single data table
  hpv_list[[length(hpv_list)+1]] <- dt_hpv
  
  #Removes the full dataset with all vacines before restarting the loop
  rm(dt)
  
  #garbage collector to free up RAM
  gc()
}

# combine all months into a single dataframe
hpv26 <- rbindlist(hpv_list, use.names = TRUE)

#export to .rds
saveRDS(hpv26, "hpv2026.rds")

#exposrt to .csv
fwrite (hpv26, "hpv2026.csv", sep = ";")

#join all the datasets; dataset for 2025 and 2026 have variable date as factor, therefore it needs to be all forced as date
hpv <- data.table::rbindlist(
  lapply(list(hpv20, hpv21, hpv22, hpv23, hpv24, hpv25, hpv26), function(dt) {
    dt[, dt_vacina := as.Date(dt_vacina)]
    dt
  }),
  use.names = TRUE,
  fill = TRUE
)

#export to .rds
saveRDS(hpv, "hpv.rds")

#At this point all the HPV vaccination data is into datasets for each month, it is all the datatables are collected together in the hpv_list. But before biding all together into a single datatable, first check total size to evaluate the best approach
#memory size of the whole list
object.size(hpv_list)

#Approximation of how much RAM the combine dataset will require
format(object.size(hpv_list), units = "MB")

#To simulate the final size of the dataframe, check if it will fit the RAM of if I will need to move to chunked storage
hpv_dt <- data.table::rbindlist(hpv_list, use.names = TRUE, fill = TRUE)
object.size(hpv_dt)

#Check the colum names across all dataset to ensure that all variables were named the same
unique(unlist(lapply(hpv_list, names)))

#==================Data Cleaning

#Deletion of unecessary variables to reduce hpv object size

colnames(hpv)

hpv[, c(
  "co_documento",
  "co_paciente",
  "co_raca_cor_paciente",
  "co_etnia_indigena_paciente",
  "co_cnes_estabelecimento",
  "no_fantasia_estalecimento",
  "co_troca_documento",
  "co_via_administracao",
  "dt_entrada_rnds",
  "st_documento",
  "nu_cep_paciente",
  "dt_deletado_rnds",
  "no_razao_social_estabelecimento"
) := NULL]

#check which years exists
hpv[, sort(unique(format(dt_vacina, "%Y")))]

#Remove empty columns if there are any
hpv <- hpv[, which(colSums(!is.na(hpv)) > 0), with = FALSE]

#Convert string to factors in hpv data.table to reduce size
char_cols <- names(hpv)[sapply(hpv, is.character)]

hpv[, (char_cols) := lapply(.SD, as.factor), .SDcols = char_cols]

rm(char_cols)

#Check table for patient age
hpv[
  , .N,
  by = nu_idade_paciente
][
  , percent := round(100 * N / sum(N), 2)
][
  order(is.na(nu_idade_paciente), nu_idade_paciente)
] |>
  flextable() |>
  fontsize(size = 8, part = "all")

#Removal of incorrectly filled data; before removal total entries = 25083476
class (hpv$nu_idade_paciente) #oroginal as factors with entries as -2 and 220

#Convert to numeric
hpv[, idade := as.numeric(as.character(nu_idade_paciente))]

class (hpv$idade)

hpv[
  , .N,
  by = idade
][
  , percent := round(100 * N / sum(N), 2)
][
  order(is.na(idade), idade)
] |>
  flextable() |>
  fontsize(size = 8, part = "all")

#Exclusion of cases with wrong age entries
valid_min <- 0
valid_max <- 100

n_total <- nrow(hpv)

n_invalid <- hpv[
  idade < valid_min | idade > valid_max | is.na(idade),
  .N
]

n_valid <- n_total - n_invalid
#total of 791 cases excluded out of age range 0 to 100

#Check for NA values
anyNA(hpv$idade_cat) #Returned FALSE

#Removal of invalid cases from data table
hpv <- hpv[idade >= valid_min & idade <= valid_max]

#Creation of varianble of age category
hpv[, idade_cat := cut(
  idade,
  breaks = c(-Inf, 8, 14, 19, 26, 45, 60, Inf),
  labels = c("0-8", "9-14", "15-19", "20-26", "27-45", "46-60", "60+")
)]

#Check distribution of cases acording to age category
hpv[, .N, by = idade_cat][order(idade_cat)]

hpv[
  , .N,
  by = idade_cat
][
  , percent := round(100 * N / sum(N), 2)
][
  order(is.na(idade_cat), idade_cat)
] |>
  flextable() |>
  fontsize(size = 8, part = "all")

#Creation of label for year
hpv[, ano := format(dt_vacina, "%Y")]

#Check table age category by year
class (hpv$ano)

hpv[, ano := as.numeric(ano)]

#Fixing doses variables as there are a lot of entries
#First fix the encoding for brazilian latin characters
hpv[, ds_dose_vacina := iconv(ds_dose_vacina, from = "Latin1", to = "UTF-8")]

#create new variable with sumarised dose entries
hpv[, dose_clean := fifelse(grepl("^1", ds_dose_vacina), "Dose 1",
                            fifelse(grepl("^2", ds_dose_vacina), "Dose 2",
                                    fifelse(grepl("^3|^4|^5", ds_dose_vacina), "Dose 3+",
                                            fifelse(grepl("Refor", ds_dose_vacina, ignore.case = TRUE), "Booster",
                                                    fifelse(grepl("Única|Unica", ds_dose_vacina), "Single dose",
                                                            "Other")))))]

#order the factor
hpv[, dose_clean := fifelse(grepl("^1", ds_dose_vacina), "Dose 1",
                            fifelse(grepl("^2", ds_dose_vacina), "Dose 2",
                                    fifelse(grepl("^3|^4|^5", ds_dose_vacina), "Dose 3+",
                                            fifelse(grepl("Refor", ds_dose_vacina, ignore.case = TRUE), "Booster",
                                                    fifelse(grepl("Única|Unica", ds_dose_vacina), "Single dose",
                                                            "Other")))))]
#Check for NAs in the new variable
hpv[is.na(dose_clean), .N]

#cross tab to check if alll entries were assigned correctly
hpv[, .N, by = .(ds_dose_vacina, dose_clean)][order(ds_dose_vacina)]

#export to .rds
saveRDS(hpv, "hpv.rds")

#==========Color palette
#Based on Dyson's ceramic pop line
ceramic_pop <- c(
  "#F7C6D0",  # pink
  "#FF7A45",  # orange
  "#6EC6C1",  # teal
  "#F7D774",  # yellow
  "#F4A6B8",  # darker pink
  "#F05A28",  # darker orange
  "#3AAFA9"   # darker teal
)

#==========Data Analysis
#Table Vaccination by state
#Agregate the data
table_data_state <- hpv[
  dose_clean %in% c("Dose 1", "Dose 2") &
    !is.na(ano) & !is.na(sg_uf_estabelecimento),
  .N,
  by = .(sg_uf_estabelecimento, ano, dose_clean)
]

#Reshape the data to wide format
table_wide_state <- dcast(
  table_data_state,
  sg_uf_estabelecimento ~ ano + dose_clean,
  value.var = "N",
  fill = 0
)

#Order the columns
years <- sort(unique(table_data_state$ano))

ordered_cols <- unlist(lapply(years, function(y) {
  paste0(y, c("_Dose 1", "_Dose 2"))
}))

setcolorder(
  table_wide_state,
  c("sg_uf_estabelecimento", ordered_cols)
)

#Create the flextable
ft_state <- flextable(table_wide_state)

# Add grouped headers (2 columns per year)
header <- data.frame(
  col_keys = names(table_wide_state),
  year = c("State", rep(years, each = 2)),
  dose = c("", rep(c("Dose 1", "Dose 2"), times = length(years)))
)

ft_state <- set_header_df(ft_state, mapping = header, key = "col_keys")

ft_state <- merge_h(ft_state, part = "header")
ft_state <- merge_v(ft_state, j = 1, part = "header")

# styling
ft_state <- ft_state |>
  theme_vanilla() |>
  fontsize(size = 8, part = "all") |>
  bold(part = "header") |>
  bg(bg = ceramic_pop[1], part = "header") |>
  color(color = "white", part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccinations by State, Year, and Dose") |>
  add_footer_lines("Data: PNI / Ministry of Health")

#Create color gradient backgroun
ft_state <- bg(
  ft_state,
  j = -1,
  bg = scales::col_numeric(
    palette = ceramic_pop,
    domain = range(table_wide_state[, -1])
  )
)

#Table Vaccination contribution by state
# total vaccinations per year
total_per_year <- table_data_state[, .(total = sum(N)), by = ano]

# merge and calculate %
table_pct <- merge(table_data_state, total_per_year, by = "ano")
table_pct[, pct_total := N / total * 100]
#Agregate the data and calculate percentages
table_pct_wide <- dcast(
  table_pct,
  sg_uf_estabelecimento ~ ano,
  value.var = "pct_total",
  fun.aggregate = mean,  # <- add this
  fill = 0
)
#To show with the % symbol the table will display a character, but I need to keep numeric information to add the gradient background later
table_pct_wide_num <- copy(table_pct_wide)
cols_to_format <- names(table_pct_wide_num)[-1]
# Remove % and convert back to numeric
table_pct_wide_num[, (cols_to_format) := lapply(.SD, function(x) as.numeric(sub("%", "", x))),
                   .SDcols = cols_to_format]

# Round numeric table to 2 digits for display (keep numeric for gradient)
table_pct_wide_display <- copy(table_pct_wide_num)
table_pct_wide_display[, (cols_to_format) := lapply(.SD, function(x) sprintf("%.2f%%", x)), 
                       .SDcols = cols_to_format]

# Create flextable
ft_pct <- flextable(table_pct_wide_display) |>
  theme_vanilla() |>
  fontsize(size = 9, part = "all") |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccination Contribution by State (% of Total per Year)") |>
  add_footer_lines("Data: PNI / Ministry of Health")

# Apply color gradient using numeric table
ft_pct <- bg(
  ft_pct,
  j = cols_to_format,
  bg = col_numeric(
    palette = ceramic_pop,
    domain = range(table_pct_wide_num[, ..cols_to_format])
  )(as.matrix(table_pct_wide_num[, ..cols_to_format]))
)


#Table for vaccination category by year !!!Missing values due to empty entries in date vaccination!!!
hpv[
  # REMOVE missing values
  !is.na(idade_cat) & !is.na(ano)
][
  #Selection of variables
  , .N,
  by = .(idade_cat, ano)
][
  #Percentage calculation
  , percent := round(100 * N / sum(N), 2), by = ano
][
  #Label for percentage
  , label := paste0(N, " (", percent, "%)")
][
  # Reshape: one column per year; from long to wide format
  , dcast(.SD, idade_cat ~ ano, value.var = "label", fill = "0 (0%)")
][
  # Add total for columns (total for each year)
  , Total := rowSums(
    as.data.frame(
      lapply(.SD[, -1, with = FALSE], function(x)
        as.numeric(sub(" .*", "", x)))
    )
  )
][
  #Adding total row
  , {
    total_row <- as.list(
      c(
        idade_cat = "Total",
        lapply(.SD[, -1, with = FALSE], function(x)
          sum(as.numeric(sub(" .*", "", x)), na.rm = TRUE)
        )
      )
    )
    
    rbind(.SD, total_row, fill = TRUE)
  }
][
  #ORDER rows (puts NA last if any remain)
  order(is.na(idade_cat), idade_cat)
] |>
  flextable() |>
  fontsize(size = 8, part = "all")

#Create vector to storage relevant patientcharacteristics *later include age category
PatCharVars <- c("tp_sexo_paciente", "no_raca_cor_paciente", "no_pais_paciente", "ds_nacionalidade_paciente", "ds_vacina", "idade_cat")

melt(
  hpv[!is.na(ano), c(PatCharVars, "ano"), with = FALSE],
  id.vars = "ano",
  measure.vars = PatCharVars,
  variable.name = "Variable",
  value.name = "Value"
)[
  # count
  , .N, by = .(Variable, Value, ano)
][
  # percentage per variable per year
  , percent := round(100 * N / sum(N), 2), by = .(Variable, ano)
][
  # label
  , label := paste0(N, " (", percent, "%)")
][
  # reshape
  , dcast(.SD, Variable + Value ~ ano, value.var = "label", fill = "0 (0%)")
][
  # add total column (row-wise)
  , Total := rowSums(
    as.data.frame(
      lapply(.SD[, -(1:2), with = FALSE],
             function(x) as.numeric(sub(" .*", "", x)))
    )
  )
][
  # add total row (per variable block)
  , {
    year_cols <- setdiff(names(.SD), c("Variable", "Value", "Total"))
    
    # compute totals safely
    totals_vals <- lapply(year_cols, function(col) {
      sum(as.numeric(sub(" .*", "", .SD[[col]])), na.rm = TRUE)
    })
    names(totals_vals) <- year_cols
    
    totals <- data.table(
      Variable = unique(.SD$Variable),
      Value = "Total"
    )
    
    totals <- cbind(totals, as.data.table(totals_vals))
    
    # total column
    totals[, Total := rowSums(.SD), .SDcols = year_cols]
    
    rbind(.SD, totals, fill = TRUE)
  }
][
  order(Variable, Value)
] |>
  flextable() |>
  fontsize(size = 8, part = "all") |>
  bg(bg = ceramic_pop[1], part = "header") |>
  color(color = "white", part = "header") |>
  bold(part = "header")



#Vaccination trend over time

hpv[!is.na(ano), .N, by = ano][order(ano)] |>
  ggplot(aes(x = ano, y = N)) +
  geom_line(color = ceramic_pop[3], linewidth = 1) +  # teal
  geom_point(color = ceramic_pop[2], size = 2) +      # orange
  scale_x_continuous(breaks = sort(unique(hpv$ano[!is.na(hpv$ano)]))) +
  scale_y_continuous(labels = label_number(big.mark = ",")) +
  labs(x = "Year", y = "Number of vaccinations", title = "Yearly Vaccination Trend") +
  theme_minimal()


#Age distribution over time
hpv[!is.na(ano) & !is.na(idade_cat),
    .N, by = .(ano, idade_cat)
][
  , percent := N / sum(N), by = ano
] |>
  ggplot(aes(x = ano, y = percent, fill = idade_cat)) +
  geom_col() +
  scale_fill_manual(values = ceramic_pop) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = sort(unique(hpv$ano)))+
  labs(
    x = "Year",
    y = "Percentage",
    fill = "Age group",
    title = "HPV Vaccination Distribution by Age Group"
  ) +
  theme_minimal()

#sex distribution over time
hpv[!is.na(ano) & !is.na(tp_sexo_paciente) & !hpv$tp_sexo_paciente == "I",
    .N, by = .(ano, tp_sexo_paciente)
][
  , percent := N / sum(N), by = ano
] |>
  ggplot(aes(x = ano, y = percent, fill = tp_sexo_paciente)) +
  geom_col() +
  scale_fill_manual(values = c("#F7C6D0", "#6EC6C1")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = sort(unique(hpv$ano)))+
  labs(
    x = "Year",
    y = "Percentage",
    fill = "Sex",
    title = "HPV Vaccination Distribution by Gender"
  ) +
  theme_minimal()

#Vaccination distribution by gender with faceting for age group
hpv[
  !is.na(ano) & 
    !is.na(tp_sexo_paciente) & 
    tp_sexo_paciente != "I" &
    !is.na(idade_cat),
  .N,
  by = .(ano, tp_sexo_paciente, idade_cat)
][
  , percent := N / sum(N), by = .(ano, idade_cat)
] |>
  ggplot(aes(x = ano, y = percent, fill = tp_sexo_paciente)) +
  geom_col() +
  facet_wrap(~idade_cat) +
  scale_fill_manual(values = c("#F7C6D0", "#6EC6C1")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = sort(unique(hpv$ano))) +
  labs(
    x = "Year",
    y = "Percentage",
    fill = "Sex",
    title = "HPV Vaccination Distribution by Gender and Age Group"
  ) +
  theme_minimal()



#Vaccine type evolution
hpv[!is.na(ano),
    .N, by = .(ano, sg_vacina)
] |>
  ggplot(aes(x = ano, y = N, fill = sg_vacina)) +
  geom_col(position = "fill") +
  scale_fill_manual(values = ceramic_pop) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = sort(unique(hpv$ano)))+
  labs(
    x = "Year",
    y = "Percentage",
    fill = "Vacina",
    title = "HPV Vaccine Type"
  ) +
  theme_minimal()
  

#Dose distribution
hpv[!is.na(ano),
    .N, by = .(ano, dose_clean)
] |>
  ggplot(aes(x = ano, y = N, fill = dose_clean)) +
  geom_col(position = "fill") +
  scale_fill_manual(values = ceramic_pop) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = sort(unique(hpv$ano)))+
  labs(
    x = "Year",
    y = "Percentage",
    fill = "Dose", 
    title = "HPV Vaccination Dose Schedule"
  ) +
  theme_minimal()

#Age distribution heatmap
hpv[!is.na(ano) & !is.na(idade_cat),
    .N, by = .(ano, idade_cat)
] |>
  ggplot(aes(x = ano, y = idade_cat, fill = N)) +
  geom_tile() +
  scale_fill_gradient(
    low = ceramic_pop[3],
    high = ceramic_pop[2],
    labels = label_number(big.mark = ",") 
  ) +
  labs(fill = "Number of vaccinations", title = "Age Distribution") +
  theme_minimal()

#Check for patient nacionality
hpv[!is.na(no_pais_paciente),
    .N, by = no_pais_paciente
][order(-N)][1:10]

#============Maps
#Download brazil's map for vaccination geographic distribution charts

#Variables to build maps: "co_municipio_paciente", "co_municipio_paciente", "sg_uf_paciente", "co_municipio_estabelecimento", "no_municipio_estabelecimento", "sg_uf_estabelecimento", "no_uf_paciente,"no_uf_estabelecimento"

#download and extract from package states from Brazil
br_states <- read_state(year = 2020)

#Agrgate and calculate proportions by year
map_data <- hpv[!is.na(sg_uf_estabelecimento) & !is.na(ano),
                .N, by = .(sg_uf_estabelecimento, ano)]

# Clean state codes
map_data[, sg_uf_estabelecimento := toupper(trimws(sg_uf_estabelecimento))]

# Calculate proportion per year
map_data[, prop := N / sum(N), by = ano]

#Merge with Brazil map
br_map <- br_states |>
  left_join(map_data, by = c("abbrev_state" = "sg_uf_estabelecimento"))

#Plot the map
ggplot(br_map) +
  geom_sf(aes(fill = prop), color = "white") +
  facet_wrap(~ano) +
  scale_fill_gradient(
    low = ceramic_pop[3],
    high = ceramic_pop[6],
    labels = percent_format(accuracy = 1),
    na.value = "grey90"
  ) +
  labs(
    title = "HPV Vaccinations by State (Brazil)",
    subtitle = "Proportion of total vaccinations per year",
    fill = "Proportion",
    caption = "Data: PNI / Ministry of Health"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    plot.caption = element_text(size = 10),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )

#Map of vaccination coverage
map_cov <- coverage_uf[
  !is.na(uf) & !is.na(ano)
]

# Convert UF code to match geobr
map_cov[, uf := sprintf("%02d", uf)]

# geobr uses abbrev_state (SP, RJ...), so merge via code_state
br_states <- read_state(year = 2020)

# ensure code_state is same format
br_states$code_state <- sprintf("%02d", br_states$code_state)

# merge
br_map_cov <- br_states |>
  left_join(
    map_cov,
    by = c("code_state" = "uf")
  )

ggplot(br_map_cov) +
  geom_sf(aes(fill = coverage_pct), color = "white") +
  facet_wrap(~ano) +
  scale_fill_gradient(
    low = ceramic_pop[1],
    high = ceramic_pop[3],
    labels = scales::percent_format(scale = 1),
    na.value = "grey90"
  ) +
  labs(
    title = "HPV Vaccination Coverage by State (Brazil)",
    subtitle = "Coverage (%) per year",
    fill = "Coverage (%)",
    caption = "Data: PNI + IBGE"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )


#===========================
# Coverage map for ages 9–14
#===========================

# 1. Filter coverage table to ages 9–14
coverage_9_14 <- coverage[
  idade %in% 9:14 & !is.na(coverage_pct)
]

# 2. Aggregate to UF level (correct epidemiological method)
coverage_uf_9_14 <- coverage_9_14[
  ,
  .(
    vaccinated = sum(vaccinated, na.rm = TRUE),
    population = sum(pop, na.rm = TRUE)
  ),
  by = .(uf, ano)
]

# Compute coverage %
coverage_uf_9_14[, coverage_pct := vaccinated / population * 100]

# 3. Harmonize UF code to match geobr
coverage_uf_9_14[, uf := sprintf("%02d", as.numeric(uf))]

# 4. Load Brazil state map
br_states <- read_state(year = 2020)
br_states$code_state <- sprintf("%02d", br_states$code_state)

# 5. Merge map with coverage data
br_map_cov_9_14 <- br_states |>
  left_join(
    coverage_uf_9_14,
    by = c("code_state" = "uf")
  )

# 6. Plot the map
ggplot(br_map_cov_9_14) +
  geom_sf(aes(fill = coverage_pct), color = "white") +
  facet_wrap(~ano) +
  scale_fill_gradient(
    low = ceramic_pop[1],
    high = ceramic_pop[3],
    labels = scales::percent_format(scale = 1),
    na.value = "grey90"
  ) +
  labs(
    title = "HPV Vaccination Coverage (Ages 9–14)",
    subtitle = "Coverage (%) by State and Year",
    fill = "Coverage (%)",
    caption = "Data: PNI + IBGE"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12)
  )



#=============Extracting Population Data
#Method 1
#Paste here the URL from the chosen SIDRA table, chose the table in this link "https://sidra.ibge.gov.br/acervo#/S/Q"

url <- "https://apisidra.ibge.gov.br/values/t/7358/n3/all/v/all/p/all/c2/allxt/c287/allxt/c1933/49036,49037,49038,49039,49040,49041,49042"

#The url will directly uou to a json file, read and extract the json file
raw_json <- fromJSON(url)

#Transform the raw json into a datatable
pop_age_sex_UF <- as.data.table(raw_json)

#This method does not load the variables names correctly, so it needs to be adjusted manually
# Extract row 1 as the "true" column names
true_names <- as.character(pop_age_sex_UF[1, ])

# Apply them as column names
setnames(pop_age_sex_UF, true_names)

# Remove the header row from the data
pop_age_sex <- pop_age_sex_UF[-1]


# Remove the columns that always equal 2018, the correct year colums will be automatically renamed
pop_age_sex_UF[, c("Ano (Código)", "Ano") := NULL]



#Method 2
#Using R native sintaxe; it already gives colum names correctly but needs fixinf to the last 2 variables "Ano (Código).1" e "Ano.1" alem de excluir "Ano (Código)" e "Ano" in which all entries are 2018 as it was the year in which the projection was made
pop_age_sex_UF <- get_sidra(
  api = "/t/7358/n3/all/v/all/p/all/c2/allxt/c287/allxt/c1933/49036,49037,49038,49039,49040,49041,49042"
)

#Method 3
#Use the .dbs files converted to .csv using the tabnet application. Data is downloaded from Base Populational do IBGE https://datasus.saude.gov.br/transferencia-de-arquivos#

# Find all the population .csv files
# List all CSV files in the folder
files <- list.files(
  "Population",
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

# Create one R object per file
for (f in files) {
  # Extract a clean object name from the filename
  obj_name <- tools::file_path_sans_ext(basename(f))
  
  # Read the file
  dt <- data.table::fread(f)
  
  # Assign it to the environment with the name popXX
  assign(obj_name, dt)
}

# Find all objects named popXX
pops <- mget(ls(pattern = "^pop\\d+$"))

# Rename columns of each data.table to lowercase
pops <- lapply(pops, function(dt) {
  setnames(dt, tolower(names(dt)))
  dt
})

# Merge them
pop_age_sex_mun <- rbindlist(pops, use.names = TRUE, fill = TRUE)

# Delete the individual objects
rm(list = ls(pattern = "^pop(20|21|22|23|24|25)$"))



hpv_copy <- copy(hpv)

# Convert hpv sex to numeric 1/2 (ignore I for now)
hpv[, sexo := fifelse(tp_sexo_paciente == "M", 1,
                      fifelse(tp_sexo_paciente == "F", 2, NA_integer_))]


#Agregate hpv data per municipality
hpv_counts <- hpv[
  !is.na(sexo) & !hpv$ano == "2026",  # remove "I" or missing
  .N,
  by = .(cod_mun = co_municipio_estabelecimento,
         idade,
         sexo,
         ano)
]
setnames(hpv_counts, "N", "vaccinated")
#later when merging with the pop datatable, this dt only goes up to 80 years old, so colapse all 80+ cases in hpv_counts to become 80
hpv_counts[idade > 80, idade := 80]



#prepare the population data
pop <- copy(pop_age_sex_mun)
setnames(pop, "cod_mun", "cod_mun")



#set variable cod_mun to integer from factor to match the pop data table
hpv_counts[, cod_mun := as.integer(as.character(cod_mun))]
hpv_counts[, idade := as.integer(as.character(idade))]
hpv_counts[, sexo := as.integer(as.character(sexo))]
hpv_counts[, ano := as.integer(as.character(ano))]

#Remove the last digit so that IBGE municipality code matches the datasus 6 digit code for municipality
pop[, cod_mun := substr(cod_mun, 1, 6)]
pop[, cod_mun := as.integer(as.character(cod_mun))]

#check for mismatches in municipality code
unique_hpv <- unique(hpv_counts$cod_mun)
unique_pop <- unique(pop$cod_mun)
setdiff(unique_hpv, unique_pop)

#merge vaccination counts with population
coverage <- merge(
  hpv_counts,
  pop,
  by = c("cod_mun", "idade", "sexo", "ano"),
  all.x = TRUE
)

#check for mismatches betwen population and vaccine in term of municipality code
coverage[is.na(pop)]

#add UF code to coverage data table
coverage[, uf := substr(cod_mun, 1, 2)]

#Calculate coverage percentage
coverage[, coverage_pct := (vaccinated / pop) * 100]

saveRDS(coverage, "coverage.rds")

zero_vax_mun <-coverage[vaccinated == 0, .N, by = cod_mun]


#Table to calculate the vaccination coverage per state for each year

# aggregate to state (UF)
coverage_uf <- coverage[
  !is.na(coverage_pct),
  .(
    vaccinated = sum(vaccinated, na.rm = TRUE),
    population = sum(pop, na.rm = TRUE)
  ),
  by = .(uf, ano)
]

# recompute coverage at UF level (correct way, not mean)
coverage_uf[, coverage_pct := vaccinated / population * 100]
coverage_uf [, uf := as.numeric (uf)]


uf_names <- unique(br_states[, c("abbrev_state", "name_state", "code_state")])

setDT(uf_names)

coverage_uf[, uf := as.character(uf)]


coverage_uf <- merge(
  coverage_uf,
  uf_names[, .(code_state, name_state)],
  by.x = "uf",
  by.y = "code_state",
  all.x = TRUE
)

saveRDS(coverage_uf, "coverage_uf.rds")

coverage_uf_wide <- dcast(
  coverage_uf,
  name_state ~ ano,
  value.var = "coverage_pct"
)


coverage_num <- copy(coverage_uf_wide)

cols <- names(coverage_num)[-1]

# keep numeric for gradient
coverage_display <- copy(coverage_num)
coverage_display[, (cols) := lapply(.SD, function(x)
  sprintf("%.2f%%", x)
), .SDcols = cols]


ft_cov <- flextable(coverage_display) |>
  theme_vanilla() |>
  fontsize(size = 9, part = "all") |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccination Coverage by State (%)") |>
  add_footer_lines("Data: PNI + IBGE")

# proper numeric matrix for gradient
mat <- as.matrix(coverage_num[, ..cols])

ft_cov <- bg(
  ft_cov,
  j = cols,
  bg = scales::col_numeric(
    palette = ceramic_pop,
    domain = range(mat, na.rm = TRUE)
  )(mat)
)
ft_cov

#Vaccination coverage by state ages 9 to 14

coverage_9_14 <- coverage[
  idade %in% 9:14 & !is.na(coverage_pct)
]


coverage_uf_9_14 <- coverage_9_14[
  !is.na(coverage_pct),
  .(
    vaccinated = sum(vaccinated, na.rm = TRUE),
    population = sum(pop, na.rm = TRUE)
  ),
  by = .(uf, ano)
]


coverage_uf_9_14[, coverage_pct := vaccinated / population * 100]
coverage_uf_9_14 [, uf := as.numeric (uf)]


uf_names <- unique(br_states[, c("abbrev_state", "name_state", "code_state")])

setDT(uf_names)

coverage_uf_9_14[, uf := as.character(uf)]


coverage_uf_9_14 <- merge(
  coverage_uf_9_14,
  uf_names[, .(code_state, name_state)],
  by.x = "uf",
  by.y = "code_state",
  all.x = TRUE
)


coverage_uf_wide_9_14 <- dcast(
  coverage_uf_9_14,
  name_state ~ ano,
  value.var = "coverage_pct"
)


coverage_num_9_14 <- copy(coverage_uf_wide_9_14)

cols <- names(coverage_num_9_14)[-1]

# keep numeric for gradient
coverage_display_9_14 <- copy(coverage_num_9_14)
coverage_display_9_14[, (cols) := lapply(.SD, function(x)
  sprintf("%.2f%%", x)
), .SDcols = cols]


ft_cov_9_14 <- flextable(coverage_display_9_14) |>
  theme_vanilla() |>
  fontsize(size = 9, part = "all") |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccination Coverage by State from ages 9 to 14 (%)") |>
  add_footer_lines("Data: PNI + IBGE")

# proper numeric matrix for gradient
mat <- as.matrix(coverage_num_9_14[, ..cols])

ft_cov_9_14 <- bg(
  ft_cov_9_14,
  j = cols,
  bg = scales::col_numeric(
    palette = ceramic_pop,
    domain = range(mat, na.rm = TRUE)
  )(mat)
)
ft_cov_9_14

#Table vacccination coverage by age per year

library(data.table)
library(flextable)
library(scales)

# Aggregate by age category and year, compute coverage %
age_table <- hpv[!is.na(idade_cat) & !is.na(ano),
                 .N, by = .(idade_cat, ano)
][
  , percent := round(100 * N / sum(N), 2), by = ano
]

# Reshape to wide format: rows = idade_cat, columns = year
age_wide <- dcast(age_table, idade_cat ~ ano, value.var = "percent", fill = 0)

# Keep numeric values for gradient
age_numeric <- copy(age_wide)

# Optional: create display labels with % for readability
age_display <- copy(age_numeric)
year_cols <- setdiff(names(age_display), "idade_cat")
age_display[, (year_cols) := lapply(.SD, function(x) sprintf("%.2f%%", x)), .SDcols = year_cols]

# Create flextable
ft_age <- flextable(age_display) |>
  theme_vanilla() |>
  fontsize(size = 9, part = "all") |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccination Distribution by Age Category and Year") |>
  add_footer_lines("Data: PNI / Ministry of Health") |>
  bg(part = "header", bg = ceramic_pop[1]) |>
  color(part = "header", color = "white")

# Apply color gradient based on numeric percentages
ft_age <- bg(
  ft_age,
  j = year_cols,
  bg = col_numeric(
    palette = ceramic_pop,
    domain = range(as.matrix(age_numeric[, ..year_cols]))
  )(as.matrix(age_numeric[, ..year_cols]))
)

ft_age

#Vaccination coverage by age group and sex over the years


# Filter only F and M
hpv_filtered <- hpv[tp_sexo_paciente %in% c("F", "M")]

# Aggregate by age category, year, and sex
age_sex_table <- hpv_filtered[
  !is.na(idade_cat) & !is.na(ano),
  .N,
  by = .(idade_cat, ano, tp_sexo_paciente)
]

# Compute total per year (or per age+year if you prefer relative to age)
age_sex_table[, total := sum(N), by = .(ano, idade_cat)]
age_sex_table[, percent := round(100 * N / total, 2)]

# Reshape to wide: rows = idade_cat + sex, columns = year
age_sex_wide <- dcast(
  age_sex_table,
  idade_cat + tp_sexo_paciente ~ ano,
  value.var = "percent",
  fill = 0
)

# Copy numeric values for gradient
age_numeric <- copy(age_sex_wide)
year_cols <- setdiff(names(age_numeric), c("idade_cat","tp_sexo_paciente"))

# Optional: display labels with % for readability
age_display <- copy(age_numeric)
age_display[, (year_cols) := lapply(.SD, function(x) sprintf("%.2f%%", x)), .SDcols = year_cols]

# Create flextable
ft_age_sex <- flextable(age_display) |>
  theme_vanilla() |>
  fontsize(size = 9, part = "all") |>
  bold(part = "header") |>
  align(align = "center", part = "all") |>
  set_caption("HPV Vaccination Coverage by Age, Sex, and Year") |>
  add_footer_lines("Data: PNI / Ministry of Health") |>
  bg(part = "header", bg = ceramic_pop[1]) |>
  color(part = "header", color = "white")

# Apply color gradient based on numeric percentages
numeric_matrix <- as.matrix(age_numeric[, ..year_cols])
ft_age_sex <- bg(
  ft_age_sex,
  j = year_cols,
  bg = col_numeric(
    palette = ceramic_pop,
    domain = range(numeric_matrix, na.rm = TRUE)
  )(numeric_matrix)
)

#bar plot for coverage for each sex
# Aggregate by year, sex, and age category
sex_age_year_data <- hpv[
  !is.na(ano) & !is.na(tp_sexo_paciente) & tp_sexo_paciente != "I" & !is.na(idade_cat),
  .N,
  by = .(ano, tp_sexo_paciente, idade_cat)
][
  , percent := N / sum(N), by = .(ano, idade_cat)
]

# Bar plot with faceting by age category
ggplot(sex_age_year_data, aes(x = factor(ano), y = percent, fill = tp_sexo_paciente)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("F" = "#F7C6D0", "M" = "#6EC6C1")) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "Year",
    y = "Percentage of Vaccinations",
    fill = "Sex",
    title = "HPV Vaccination Coverage by Sex, Year, and Age Group"
  ) +
  facet_wrap(~idade_cat) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    plot.title = element_text(size = 14, face = "bold")
  )

#prepare to build shiny app
saveRDS (hpv, "hpv.rds")
saveRDS (pop, "pop.rds")
saveRDS(coverage_uf, "coverage_uf.rds")
saveRDS(coverage_uf_9_14, "coverage_uf_9_14.rds")
saveRDS(br_states, "br_states.rds")

coverage <- readRDS("data/coverage.rds")

coverage_uf_age_sex <- coverage[
  !is.na(coverage_pct),
  .(
    vaccinated = sum(vaccinated, na.rm = TRUE),
    population = sum(pop, na.rm = TRUE)
  ),
  by = .(uf, ano, idade, sexo)
]

coverage_uf_age_sex[, coverage_pct := vaccinated / population * 100]
coverage_uf_age_sex[, uf := sprintf("%02d", as.numeric(uf))]

saveRDS(coverage_uf_age_sex, "data/coverage_uf_age_sex.rds")
