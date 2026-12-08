################################################################################
## Table 1
################################################################################

data <- pfts %>%
  mutate (spirometry = case_when (
    fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & tlc_z_score < -1.645 ~ 1,
    fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & tlc_z_score >= -1.645 ~ 2,
    TRUE ~ 3)
  ) %>%
  mutate (spirometry = factor (spirometry, levels = c ("1", "2", "3"))) %>%
  mutate (cough = factor (cough)) %>% 
  mutate (dyspnea = factor (dyspnea)) %>% 
  mutate (wheeze = factor (wheeze)) %>%
  mutate (asthma = factor (asthma)) %>% 
  mutate (bronchiectasis = factor (bronchiectasis)) %>% 
  mutate (chest_wall = factor (chest_wall)) %>% 
  mutate (copd = factor (copd)) %>% 
  mutate (ild = factor (ild)) %>% 
  mutate (neuromuscular = factor (neuromuscular)) %>%
  mutate (none = factor (none)) %>% 
  mutate (thickening = as.factor (thickening)) %>%
  mutate (emphysema = as.factor (emphysema)) %>%
  mutate (honeycombing = as.factor (honeycombing)) %>%
  mutate (reticulation = as.factor (reticulation)) %>%
  mutate (traction = as.factor (traction))

table <- table1 (~
  age +
  height +
  sex +
  race +
  ethnicity +
  bmi +
  pack_years +
  cough +
  dyspnea +
  wheeze +
  asthma +
  bronchiectasis +
  chest_wall +
  copd +
  ild +
  neuromuscular +
  none +
  thickening +
  emphysema +
  honeycombing +
  reticulation +
  traction +
  fev1_z_score +
  fvc_z_score +
  fev1_fvc_z_score +
  tlc_z_score +
  rv_z_score +
  dlco_z_score |
  spirometry,
  data = data,
  big.mark =",",
  render.categorical = render_categorical,
  render.continuous = render_continuous
)

table <- as.data.frame (table)

table <- paste(
  "#table(\n\t",
  "inset: (x: 4pt, y: 2.5pt),\n\t",
  "columns: 4,\n\t",
  "align: (left, center, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 2, [*Normal Spirometry*]), [],\n\t",
  "table.hline(start:1, end:3),\n\t",
  "[], [*Restriction*], [*No Restriction*], [*All*],\n\t",
  "[],",
  "[($n=", comma(parse_number(table[[1,2]])), "$)], [($n=",
  comma(parse_number(table[[1,3]])), "$)], [($n=",
  comma(parse_number(table[[1,5]])), "$)],\n\t",
  "table.hline(),\n\t",
  "[*Age, yr*],",
  "[", table[[which(table[,1] == "age"), 2]], "], [",
  table[[which(table[,1] == "age"), 3]], "], [",
  table[[which(table[,1] == "age"), 5]], "],\n\t",
  "[*Height, cm*],",
  "[", table[[which(table[,1] == "height"), 2]], "], [",
  table[[which(table[,1] == "height"), 3]], "], [",
  table[[which(table[,1] == "height"), 5]], "],\n\t",
  "[*Sex*], [], [], [],\n\t",
  "[#h(1em)Men],",
  "[", table[[which(table[,1] == "sex") + 1, 2]], "], [",
  table[[which(table[,1] == "sex") + 1, 3]], "], [",
  table[[which(table[,1] == "sex") + 1, 5]], "],\n\t",
  "[#h(1em)Women],",
  "[", table[[which(table[,1] == "sex") + 2, 2]], "], [",
  table[[which(table[,1] == "sex") + 2, 3]], "], [",
  table[[which(table[,1] == "sex") + 2, 5]], "],\n\t",
  "[*Race*], [], [], [],\n\t",
  "[#h(1em)White],",
  "[", table[[which(table[,1] == "race") + 1, 2]], "], [",
  table[[which(table[,1] == "race") + 1, 3]], "], [",
  table[[which(table[,1] == "race") + 1, 5]], "],\n\t",
  "[#h(1em)Black],",
  "[", table[[which(table[,1] == "race") + 2, 2]], "], [",
  table[[which(table[,1] == "race") + 2, 3]], "], [",
  table[[which(table[,1] == "race") + 2, 5]], "],\n\t",
  "[#h(1em)Asian],",
  "[", table[[which(table[,1] == "race") + 3, 2]], "], [",
  table[[which(table[,1] == "race") + 3, 3]], "], [",
  table[[which(table[,1] == "race") + 3, 5]], "],\n\t",
  "[#h(1em)Other],",
  "[", table[[which(table[,1] == "race") + 4, 2]], "], [",
  table[[which(table[,1] == "race") + 4, 3]], "], [",
  table[[which(table[,1] == "race") + 4, 5]], "],\n\t",
  "[*Ethnicity*], [], [], [],\n\t",
  "[#h(1em)Hispanic],",
  "[", table[[which(table[,1] == "ethnicity") + 1, 2]], "], [",
  table[[which(table[,1] == "ethnicity") + 1, 3]], "], [",
  table[[which(table[,1] == "ethnicity") + 1, 5]], "],\n\t",
  "[#h(1em)Not Hispanic],",
  "[", table[[which(table[,1] == "ethnicity") + 2, 2]], "], [",
  table[[which(table[,1] == "ethnicity") + 2, 3]], "], [",
  table[[which(table[,1] == "ethnicity") + 2, 5]], "],\n\t",
  "[*BMI, kg/m#super[2]*],",
  "[", table[[which(table[,1] == "bmi"), 2]], "], [",
  table[[which(table[,1] == "bmi"), 3]], "], [",
  table[[which(table[,1] == "bmi"), 5]], "],\n\t",
  "[*Pack Years, yr*],",
  "[", table[[which(table[,1] == "pack_years"), 2]], "], [",
  table[[which(table[,1] == "pack_years"), 3]], "], [",
  table[[which(table[,1] == "pack_years"), 5]], "],\n\t",
  "[*Respiratory Symptoms*], [], [], [],\n\t",
  "[#h(1em)Cough],",
  "[", table[[which(table[,1] == "cough") + 2, 2]], "], [",
  table[[which(table[,1] == "cough") + 2, 3]], "], [",
  table[[which(table[,1] == "cough") + 2, 5]], "],\n\t",
  "[#h(1em)Dyspnea],",
  "[", table[[which(table[,1] == "dyspnea") + 2, 2]], "], [",
  table[[which(table[,1] == "dyspnea") + 2, 3]], "], [",
  table[[which(table[,1] == "dyspnea") + 2, 5]], "],\n\t",
  "[#h(1em)Wheeze],",
  "[", table[[which(table[,1] == "wheeze") + 2, 2]], "], [",
  table[[which(table[,1] == "wheeze") + 2, 3]], "], [",
  table[[which(table[,1] == "wheeze") + 2, 5]], "],\n\t",
  "[*Respiratory Disease*], [], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[", table[[which(table[,1] == "asthma") + 2, 2]], "], [",
  table[[which(table[,1] == "asthma") + 2, 3]], "], [",
  table[[which(table[,1] == "asthma") + 2, 5]], "],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[", table[[which(table[,1] == "bronchiectasis") + 2, 2]], "], [",
  table[[which(table[,1] == "bronchiectasis") + 2, 3]], "], [",
  table[[which(table[,1] == "bronchiectasis") + 2, 5]], "],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[", table[[which(table[,1] == "chest_wall") + 2, 2]], "], [",
  table[[which(table[,1] == "chest_wall") + 2, 3]], "], [",
  table[[which(table[,1] == "chest_wall") + 2, 5]], "],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[", table[[which(table[,1] == "copd") + 2, 2]], "], [",
  table[[which(table[,1] == "copd") + 2, 3]], "], [",
  table[[which(table[,1] == "copd") + 2, 5]], "],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[", table[[which(table[,1] == "ild") + 2, 2]], "], [",
  table[[which(table[,1] == "ild") + 2, 3]], "], [",
  table[[which(table[,1] == "ild") + 2, 5]], "],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[", table[[which(table[,1] == "neuromuscular") + 2, 2]], "], [",
  table[[which(table[,1] == "neuromuscular") + 2, 3]], "], [",
  table[[which(table[,1] == "neuromuscular") + 2, 5]], "],\n\t",
  "[#h(1em)None],",
  "[", table[[which(table[,1] == "none") + 2, 2]], "], [",
  table[[which(table[,1] == "none") + 2, 3]], "], [",
  table[[which(table[,1] == "none") + 2, 5]], "],\n\t",
  "[*Computed Tomography*], [], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[", table[[which(table[,1] == "thickening") + 2, 2]], "], [",
  table[[which(table[,1] == "thickening") + 2, 3]], "], [",
  table[[which(table[,1] == "thickening") + 2, 5]], "],\n\t",
  "[#h(1em)Emphysema],",
  "[", table[[which(table[,1] == "emphysema") + 2, 2]], "], [",
  table[[which(table[,1] == "emphysema") + 2, 3]], "], [",
  table[[which(table[,1] == "emphysema") + 2, 5]], "],\n\t",
  "[#h(1em)Honeycombing],",
  "[", table[[which(table[,1] == "honeycombing") + 2, 2]], "], [",
  table[[which(table[,1] == "honeycombing") + 2, 3]], "], [",
  table[[which(table[,1] == "honeycombing") + 2, 5]], "],\n\t",
  "[#h(1em)Reticulation],",
  "[", table[[which(table[,1] == "reticulation") + 2, 2]], "], [",
  table[[which(table[,1] == "reticulation") + 2, 3]], "], [",
  table[[which(table[,1] == "reticulation") + 2, 5]], "],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[", table[[which(table[,1] == "traction") + 2, 2]], "], [",
  table[[which(table[,1] == "traction") + 2, 3]], "], [",
  table[[which(table[,1] == "traction") + 2, 5]], "],\n\t",
  "[*Dynamic Lung Volumes, z-score*], [], [], [],\n\t",
  "[#h(1em)FEV#sub[1]],",
  "[", table[[which(table[,1] == "fev1_z_score"), 2]], "], [",
  table[[which(table[,1] == "fev1_z_score"), 3]], "], [",
  table[[which(table[,1] == "fev1_z_score"), 5]], "],\n\t",
  "[#h(1em)FVC],",
  "[", table[[which(table[,1] == "fvc_z_score"), 2]], "], [",
  table[[which(table[,1] == "fvc_z_score"), 3]], "], [",
  table[[which(table[,1] == "fvc_z_score"), 5]], "],\n\t",
  "[#h(1em)FEV#sub[1]/FVC],",
  "[", table[[which(table[,1] == "fev1_fvc_z_score"), 2]], "], [",
  table[[which(table[,1] == "fev1_fvc_z_score"), 3]], "], [",
  table[[which(table[,1] == "fev1_fvc_z_score"), 5]], "],\n\t",
  "[*Static Lung Volumes, z-score*], [], [], [],\n\t",
  "[#h(1em)TLC],",
  "[", table[[which(table[,1] == "tlc_z_score"), 2]], "], [",
  table[[which(table[,1] == "tlc_z_score"), 3]], "], [",
  table[[which(table[,1] == "tlc_z_score"), 5]], "],\n\t",
  "[#h(1em)RV],",
  "[", table[[which(table[,1] == "rv_z_score"), 2]], "], [",
  table[[which(table[,1] == "rv_z_score"), 3]], "], [",
  table[[which(table[,1] == "rv_z_score"), 5]], "],\n\t",
  "[*Diffusing Capacity, z-score*], [], [], [],\n\t",
  "[#h(1em)D#sub[LCO]],",
  "[", table[[which(table[,1] == "dlco_z_score"), 2]], "], [",
  table[[which(table[,1] == "dlco_z_score"), 3]], "], [",
  table[[which(table[,1] == "dlco_z_score"), 5]], "],\n\t",
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/table-1.txt")

################################################################################
## e-Table 7 - PFT Characteristics by Pulmonary Diagnostic Lab
################################################################################

data <- pfts %>%
  mutate (spirometry = case_when (
    interpretation == "Normal" ~ 1,
    interpretation == "Non-Specific" ~ 2,
    interpretation == "Obstructive" ~ 3,
    interpretation == "Restrictive with Normal Spirometry" ~ 4,
    interpretation == "Restrictive with Abnormal Spirometry" ~ 5,
    interpretation == "Mixed" ~ 6)
  ) %>%
  mutate (spirometry = factor (
    spirometry,
    levels = c ("1", "2", "3", "4", "5", "6"))
  ) %>% 
  filter (is.na (lab) == 0) %>%
  mutate (lab = as.factor (lab)) %>%
  mutate (asthma = as.factor (asthma)) %>% 
  mutate (bronchiectasis = as.factor (bronchiectasis)) %>% 
  mutate (chest_wall = as.factor (chest_wall)) %>% 
  mutate (copd = as.factor (copd)) %>% 
  mutate (ild = as.factor (ild)) %>% 
  mutate (neuromuscular = as.factor (neuromuscular)) %>% 
  mutate (none = as.factor (none)) %>% 
  mutate (emphysema = as.factor (emphysema)) %>% 
  mutate (honeycombing = as.factor (honeycombing)) %>% 
  mutate (reticulation = as.factor (reticulation)) %>% 
  mutate (thickening = as.factor (thickening)) %>% 
  mutate (traction = as.factor (traction))

table <- table1 (~
  age +
  height +
  sex +
  race +
  ethnicity +
  bmi +
  pack_years +
  cough +
  dyspnea +
  wheeze +
  asthma +
  bronchiectasis +
  chest_wall +
  copd +
  ild +
  neuromuscular +
  none +
  thickening +
  emphysema +
  honeycombing +
  reticulation +
  traction +    
  spirometry +
  fev1_z_score +
  fvc_z_score +
  fev1_fvc_z_score +
  tlc_z_score +
  rv_z_score +
  dlco_z_score |
  lab,
  data = data,
  big.mark =",",
  render.categorical = render_categorical,
  render.continuous = render_continuous 
)

table <- as.data.frame (table)

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 2pt),\n\t",
  "columns: 5,\n\t",
  "align: (left, center, center, center, center),\n\t",
  "table.hline(),\n\t",
  "[], [*Lab 1*], [*Lab 2*], [*Lab 3*], [*Lab 4*],\n\t",
  "[],", 
  "[($n=",
  comma (parse_number (table [[1,2]])), 
  "$)], [($n=",
  comma (parse_number (table [[1,3]])), 
  "$)], [($n=",
  comma (parse_number (table [[1,4]])), 
  "$)], [($n=",
  comma (parse_number (table [[1,5]])), 
  "$)],\n\t",
  "table.hline(),\n\t",
  "[*Age, yrs*], [",
  table [[which (table [,1] == "age"), 2]],
  "], [",
  table [[which (table [,1] == "age"), 3]],
  "], [",
  table [[which (table [,1] == "age"), 4]],
  "], [",
  table [[which (table [,1] == "age"), 5]],
  "],\n\t",
  "[*Height, cm*], [",
  table [[which (table [,1] == "height"), 2]],
  "], [",
  table [[which (table [,1] == "height"), 3]],
  "], [",
  table [[which (table [,1] == "height"), 4]],
  "], [",
  table [[which (table [,1] == "height"), 5]],
  "],\n\t",  
  "[*Sex*], [], [], [], [],\n\t",
  "[#h(1em)Male], [",
  table [[which (table [,1] == "sex") + 1, 2]],
  "], [",
  table [[which (table [,1] == "sex") + 1, 3]],
  "], [",  
  table [[which (table [,1] == "sex") + 1, 4]],
  "], [",  
  table [[which (table [,1] == "sex") + 1, 5]],
  "],\n\t",
  "[#h(1em)Female], [",
  table [[which (table [,1] == "sex") + 2, 2]],
  "], [",
  table [[which (table [,1] == "sex") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "sex") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "sex") + 2, 5]],
  "],\n\t",
  "[*Race*], [], [], [], [],\n\t",
  "[#h(1em)White], [",
  table [[which (table [,1] == "race") + 1, 2]],
  "], [",
  table [[which (table [,1] == "race") + 1, 3]],
  "], [",  
  table [[which (table [,1] == "race") + 1, 4]],
  "], [",  
  table [[which (table [,1] == "race") + 1, 5]],
  "],\n\t",
  "[#h(1em)Black], [",
  table [[which (table [,1] == "race") + 2, 2]],
  "], [",
  table [[which (table [,1] == "race") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "race") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "race") + 2, 5]],
  "],\n\t",
  "[#h(1em)Asian], [",
  table [[which (table [,1] == "race") + 3, 2]],
  "], [",
  table [[which (table [,1] == "race") + 3, 3]],
  "], [",  
  table [[which (table [,1] == "race") + 3, 4]],
  "], [",  
  table [[which (table [,1] == "race") + 3, 5]],
  "],\n\t",
  "[#h(1em)Other], [",
  table [[which (table [,1] == "race") + 4, 2]],
  "], [",
  table [[which (table [,1] == "race") + 4, 3]],
  "], [",  
  table [[which (table [,1] == "race") + 4, 4]],
  "], [",  
  table [[which (table [,1] == "race") + 4, 5]],
  "],\n\t",  
  "[*Ethnicity*], [], [], [], [],\n\t",
  "[#h(1em)Hispanic], [",
  table [[which (table [,1] == "ethnicity") + 1, 2]],
  "], [",
  table [[which (table [,1] == "ethnicity") + 1, 3]],
  "], [",  
  table [[which (table [,1] == "ethnicity") + 1, 4]],
  "], [",  
  table [[which (table [,1] == "ethnicity") + 1, 5]],
  "],\n\t",
  "[#h(1em)Not Hispanic], [",
  table [[which (table [,1] == "ethnicity") + 2, 2]],
  "], [",
  table [[which (table [,1] == "ethnicity") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "ethnicity") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "ethnicity") + 2, 5]],
  "],\n\t",  
  "[*BMI, kg/m#super[2]*],",
  "[",
  table [[which (table [,1] == "bmi"), 2]],
  "], [",
  table [[which (table [,1] == "bmi"), 3]],
  "], [",
  table [[which (table [,1] == "bmi"), 4]],
  "], [",
  table [[which (table [,1] == "bmi"), 5]],
  "],\n\t",  
  "[*Pack Years, yr*],",
  "[",
  table [[which (table [,1] == "pack_years"), 2]],
  "], [",
  table [[which (table [,1] == "pack_years"), 3]],
  "], [",
  table [[which (table [,1] == "pack_years"), 4]],
  "], [---],\n\t",
  # table [[which (table [,1] == "pack_years"), 5]],
  # "],\n\t",
  "[*Respiratory Symptoms*], [], [], [], [],\n\t",
  "[#h(1em)Cough], [",
  table [[which (table [,1] == "cough") + 2, 2]],
  "], [",
  table [[which (table [,1] == "cough") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "cough") + 2, 4]],
  "], [---],\n\t",  
  #table [[which (table [,1] == "cough") + 2, 5]],
  #"],\n\t",
  "[#h(1em)Dyspnea], [",
  table [[which (table [,1] == "dyspnea") + 2, 2]],
  "], [",
  table [[which (table [,1] == "dyspnea") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "dyspnea") + 2, 4]],
  "], [---],\n\t",  
  # table [[which (table [,1] == "dyspnea") + 2, 5]],
  # "],\n\t",
  "[#h(1em)Wheeze], [",
  table [[which (table [,1] == "wheeze") + 2, 2]],
  "], [",
  table [[which (table [,1] == "wheeze") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "wheeze") + 2, 4]],
  "], [---],\n\t",  
  # table [[which (table [,1] == "wheeze") + 2, 5]],
  # "],\n\t",   
  "[*Respiratory Diseases*], [], [], [], [],\n\t",
  "[#h(1em)Asthma], [",
  table [[which (table [,1] == "asthma") + 2, 2]],
  "], [",
  table [[which (table [,1] == "asthma") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "asthma") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "asthma") + 2, 5]],
  "],\n\t",
  "[#h(1em)Bronchiectasis], [",
  table [[which (table [,1] == "bronchiectasis") + 2, 2]],
  "], [",
  table [[which (table [,1] == "bronchiectasis") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "bronchiectasis") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "bronchiectasis") + 2, 5]],
  "],\n\t",
  "[#h(1em)Chest Wall Disorder], [",
  table [[which (table [,1] == "chest_wall") + 2, 2]],
  "], [",
  table [[which (table [,1] == "chest_wall") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "chest_wall") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "chest_wall") + 2, 5]],
  "],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease], [",
  table [[which (table [,1] == "copd") + 2, 2]],
  "], [",
  table [[which (table [,1] == "copd") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "copd") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "copd") + 2, 5]],
  "],\n\t",
  "[#h(1em)Interstitial Lung Disease], [",
  table [[which (table [,1] == "ild") + 2, 2]],
  "], [",
  table [[which (table [,1] == "ild") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "ild") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "ild") + 2, 5]],
  "],\n\t",
  "[#h(1em)Neuromuscular Disorder], [",
  table [[which (table [,1] == "neuromuscular") + 2, 2]],
  "], [",
  table [[which (table [,1] == "neuromuscular") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "neuromuscular") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "neuromuscular") + 2, 5]],
  "],\n\t",
  "[#h(1em)None], [",
  table [[which (table [,1] == "none") + 2, 2]],
  "], [",
  table [[which (table [,1] == "none") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "none") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "none") + 2, 5]],
  "],\n\t",
  "[*Computed Tomography Findings*], [], [], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening], [",
  table [[which (table [,1] == "thickening") + 2, 2]],
  "], [",
  table [[which (table [,1] == "thickening") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "thickening") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "thickening") + 2, 5]],
  "],\n\t",
  "[#h(1em)Emphysema], [",
  table [[which (table [,1] == "emphysema") + 2, 2]],
  "], [",
  table [[which (table [,1] == "emphysema") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "emphysema") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "emphysema") + 2, 5]],
  "],\n\t",
  "[#h(1em)Honeycombing], [",
  table [[which (table [,1] == "honeycombing") + 2, 2]],
  "], [",
  table [[which (table [,1] == "honeycombing") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "honeycombing") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "honeycombing") + 2, 5]],
  "],\n\t",
  "[#h(1em)Reticulation], [",
  table [[which (table [,1] == "reticulation") + 2, 2]],
  "], [",
  table [[which (table [,1] == "reticulation") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "reticulation") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "reticulation") + 2, 5]],
  "],\n\t",
  "[#h(1em)Traction Bronchiectasis], [",
  table [[which (table [,1] == "traction") + 2, 2]],
  "], [",
  table [[which (table [,1] == "traction") + 2, 3]],
  "], [",  
  table [[which (table [,1] == "traction") + 2, 4]],
  "], [",  
  table [[which (table [,1] == "traction") + 2, 5]],
  "],\n\t",    
  "[*Dynamic Lung Volumes, z-score*], [], [], [], [],\n\t",
  "[#h(1em)FEV#sub[1]],",
  "[",
  table [[which (table [,1] == "fev1_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fev1_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "fev1_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "fev1_z_score"), 5]],
  "],\n\t",
  "[#h(1em)FVC],",
  "[",
  table [[which (table [,1] == "fvc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fvc_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "fvc_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "fvc_z_score"), 5]],
  "],\n\t",
  "[#h(1em)FEV#sub[1]/FVC],",
  "[",
  table [[which (table [,1] == "fev1_fvc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fev1_fvc_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "fev1_fvc_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "fev1_fvc_z_score"), 5]],
  "],\n\t",
  "[*Static Lung Volumes, z-score*], [], [], [], [],\n\t",
  "[#h(1em)TLC],",
  "[",
  table [[which (table [,1] == "tlc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "tlc_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "tlc_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "tlc_z_score"), 5]],
  "],\n\t",
  "[#h(1em)RV],",
  "[",
  table [[which (table [,1] == "rv_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "rv_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "rv_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "rv_z_score"), 5]],
  "],\n\t",
  "[*Diffusing Capacity, z-score*], [], [], [], [],\n\t",
  "[#h(1em)D#sub[LCO]],",
  "[",
  table [[which (table [,1] == "dlco_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "dlco_z_score"), 3]],
  "], [",
  table [[which (table [,1] == "dlco_z_score"), 4]],
  "], [",
  table [[which (table [,1] == "dlco_z_score"), 5]],
  "],\n\t",
  "[*Interpretation*], [], [], [], [],\n\t",
  "[#h(1em)Normal],",
  "[",
  table [[which (table [,1] == "spirometry") + 1, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 1, 3]],
  "], [",
  table [[which (table [,1] == "spirometry") + 1, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 1, 5]],
  "],\n\t",
  "[#h(1em)Non-Specific],",
  "[",
  table [[which (table [,1] == "spirometry") + 2, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 2, 3]],
  "], [",
  table [[which (table [,1] == "spirometry") + 2, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 2, 5]],
  "],\n\t",
  "[#h(1em)Obstructive],",
  "[",
  table [[which (table [,1] == "spirometry") + 3, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 3, 3]],
  "], [",
  table [[which (table [,1] == "spirometry") + 3, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 3, 5]],
  "],\n\t",
  "[#h(1em)Restrictive with Normal Spirometry],",
  "[",
  table [[which (table [,1] == "spirometry") + 4, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 4, 3]],
  "], [",
  table [[which (table [,1] == "spirometry") + 4, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 4, 5]],
  "],\n\t",
  "[#h(1em)Restrictive with Abnormal Spirometry],",
  "[",
  table [[which (table [,1] == "spirometry") + 5, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 5, 3]],
  "], [", 
  table [[which (table [,1] == "spirometry") + 5, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 5, 5]],
  "],\n\t",
  "[#h(1em)Mixed],",
  "[",
  table [[which (table [,1] == "spirometry") + 6, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 6, 3]],
  "], [",
  table [[which (table [,1] == "spirometry") + 6, 4]],
  "], [",
  table [[which (table [,1] == "spirometry") + 6, 5]],
  "],\n\t",    
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-7.txt")

################################################################################
## e-table 8 - Baseline Characteristics by Ordering Specialty
################################################################################

data <- pfts %>%
  filter (specialty == 1 | specialty == 2) %>% 
  mutate (spirometry = case_when (
    interpretation == "Normal" ~ 1,
    interpretation == "Non-Specific" ~ 2,
    interpretation == "Obstructive" ~ 3,
    interpretation == "Restrictive with Normal Spirometry" ~ 4,
    interpretation == "Restrictive with Abnormal Spirometry" ~ 5,
    interpretation == "Mixed" ~ 6)
  ) %>%
  mutate (spirometry = factor (
    spirometry,
    levels = c ("1", "2", "3", "4", "5", "6"))
  ) %>% 
  filter (is.na (race) == 0) %>% 
  mutate (race = factor (
    race,
    levels = c ("1", "2", "3", "4", "5"))
  ) %>%
  mutate (sex = as.factor (sex)) %>% 
  mutate (specialty = as.factor (specialty)) %>%
  mutate (cough = as.factor (cough)) %>% 
  mutate (dyspnea = as.factor (dyspnea)) %>% 
  mutate (wheeze = as.factor (wheeze)) %>% 
  mutate (asthma = as.factor (asthma)) %>% 
  mutate (bronchiectasis = as.factor (bronchiectasis)) %>% 
  mutate (chest_wall = as.factor (chest_wall)) %>% 
  mutate (copd = as.factor (copd)) %>% 
  mutate (ild = as.factor (ild)) %>% 
  mutate (neuromuscular = as.factor (neuromuscular)) %>% 
  mutate (none = as.factor (none)) %>%   
  mutate (emphysema = as.factor (emphysema)) %>% 
  mutate (honeycombing = as.factor (honeycombing)) %>% 
  mutate (reticulation = as.factor (reticulation)) %>% 
  mutate (thickening = as.factor (thickening)) %>% 
  mutate (traction = as.factor (traction))

table <- table1 (~
  age +
  height +
  sex +
  race +
  ethnicity +
  bmi +
  pack_years +
  cough + 
  dyspnea +
  wheeze +
  asthma +
  bronchiectasis +
  chest_wall +
  copd +
  ild +
  neuromuscular +
  none +
  thickening +
  emphysema +
  honeycombing +
  reticulation +
  traction +
  spirometry +
  fev1_z_score +
  fvc_z_score +
  fev1_fvc_z_score +
  tlc_z_score +
  rv_z_score +
  dlco_z_score |
  specialty,
  data = data,
  big.mark =",",
  render.categorical = render_categorical,
  render.continuous = render_continuous
)

table <- as.data.frame (table)

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 2pt),\n\t",
  "columns: 3,\n\t",
  "align: (left, center, center),\n\t",
  "table.hline(),\n\t",
  "[], [*Pulmonology*], [*Primary Care*],\n\t",
  "[],", 
  "[($n=",
  comma (parse_number (table [[1,2]])), 
  "$)], [($n=",
  comma (parse_number (table [[1,3]])), 
  "$)],\n\t",
  "table.hline(),\n\t",
  "[*Age, yrs*], [",
  table [[which (table [,1] == "age"), 2]],
  "], [",
  table [[which (table [,1] == "age"), 3]],
  "],\n\t",
  "[*Height, cm*], [",
  table [[which (table [,1] == "height"), 2]],
  "], [",
  table [[which (table [,1] == "height"), 3]],
  "],\n\t",
  "[*Sex*], [], [],\n\t",
  "[#h(1em)Male], [",
  table [[which (table [,1] == "sex") + 1, 2]],
  "], [",
  table [[which (table [,1] == "sex") + 1, 3]],
  "],\n\t",
  "[#h(1em)Female], [",
  table [[which (table [,1] == "sex") + 2, 2]],
  "], [",
  table [[which (table [,1] == "sex") + 2, 3]],
  "],\n\t",  
  "[*Race*], [], [],\n\t",
  "[#h(1em)White], [",
  table [[which (table [,1] == "race") + 1, 2]],
  "], [",
  table [[which (table [,1] == "race") + 1, 3]],
  "],\n\t",
  "[#h(1em)Black], [",
  table [[which (table [,1] == "race") + 2, 2]],
  "], [",
  table [[which (table [,1] == "race") + 2, 3]],
  "],\n\t",
  "[#h(1em)Asian], [",
  table [[which (table [,1] == "race") + 3, 2]],
  "], [",
  table [[which (table [,1] == "race") + 3, 3]],
  "],\n\t",
  "[#h(1em)Other], [",
  table [[which (table [,1] == "race") + 4, 2]],
  "], [",
  table [[which (table [,1] == "race") + 4, 3]],
  "],\n\t",
  "[*Ethnicity*], [], [],\n\t",
  "[#h(1em)Hispanic], [",
  table [[which (table [,1] == "ethnicity") + 1, 2]],
  "], [",
  table [[which (table [,1] == "ethnicity") + 1, 3]],
  "],\n\t",
  "[#h(1em)Not Hispanic], [",
  table [[which (table [,1] == "ethnicity") + 2, 2]],
  "], [",
  table [[which (table [,1] == "ethnicity") + 2, 3]],
  "],\n\t",  
  "[*BMI, kg/m#super[2]*],",
  "[",
  table [[which (table [,1] == "bmi"), 2]],
  "], [",
  table [[which (table [,1] == "bmi"), 3]],
  "],\n\t",  
  "[*Pack Years, yr*],",
  "[",
  table [[which (table [,1] == "pack_years"), 2]],
  "], [",
  table [[which (table [,1] == "pack_years"), 3]],
  "],\n\t",
  "[*Respiratory Symptoms*], [], [],\n\t",
  "[#h(1em)Cough], [",
  table [[which (table [,1] == "cough") + 2, 2]],
  "], [",
  table [[which (table [,1] == "cough") + 2, 3]],
  "],\n\t",
  "[#h(1em)Dyspnea], [",
  table [[which (table [,1] == "dyspnea") + 2, 2]],
  "], [",
  table [[which (table [,1] == "dyspnea") + 2, 3]],
  "],\n\t",
  "[#h(1em)Wheeze], [",
  table [[which (table [,1] == "wheeze") + 2, 2]],
  "], [",
  table [[which (table [,1] == "wheeze") + 2, 3]],
  "],\n\t",    
  "[*Respiratory Diseases*], [], [],\n\t",
  "[#h(1em)Asthma], [",
  table [[which (table [,1] == "asthma") + 2, 2]],
  "], [",
  table [[which (table [,1] == "asthma") + 2, 3]],
  "],\n\t",
  "[#h(1em)Bronchiectasis], [",
  table [[which (table [,1] == "bronchiectasis") + 2, 2]],
  "], [",
  table [[which (table [,1] == "bronchiectasis") + 2, 3]],
  "],\n\t",
  "[#h(1em)Chest Wall Disorder], [",
  table [[which (table [,1] == "chest_wall") + 2, 2]],
  "], [",
  table [[which (table [,1] == "chest_wall") + 2, 3]],
  "],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease], [",
  table [[which (table [,1] == "copd") + 2, 2]],
  "], [",
  table [[which (table [,1] == "copd") + 2, 3]],
  "],\n\t",
  "[#h(1em)Interstitial Lung Disease], [",
  table [[which (table [,1] == "ild") + 2, 2]],
  "], [",
  table [[which (table [,1] == "ild") + 2, 3]],
  "],\n\t",
  "[#h(1em)Neuromuscular Disorder], [",
  table [[which (table [,1] == "neuromuscular") + 2, 2]],
  "], [",
  table [[which (table [,1] == "neuromuscular") + 2, 3]],
  "],\n\t",
  "[#h(1em)None], [",
  table [[which (table [,1] == "none") + 2, 2]],
  "], [",
  table [[which (table [,1] == "none") + 2, 3]],
  "],\n\t",
  "[*Computed Tomography Findings*], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening], [",
  table [[which (table [,1] == "thickening") + 2, 2]],
  "], [",
  table [[which (table [,1] == "thickening") + 2, 3]],
  "],\n\t",
  "[#h(1em)Emphysema], [",
  table [[which (table [,1] == "emphysema") + 2, 2]],
  "], [",
  table [[which (table [,1] == "emphysema") + 2, 3]],
  "],\n\t",
  "[#h(1em)Honeycombing], [",
  table [[which (table [,1] == "honeycombing") + 2, 2]],
  "], [",
  table [[which (table [,1] == "honeycombing") + 2, 3]],
  "],\n\t",
  "[#h(1em)Reticulation], [",
  table [[which (table [,1] == "reticulation") + 2, 2]],
  "], [",
  table [[which (table [,1] == "reticulation") + 2, 3]],
  "],\n\t",   
  "[#h(1em)Traction Bronchiectasis], [",
  table [[which (table [,1] == "traction") + 2, 2]],
  "], [",
  table [[which (table [,1] == "traction") + 2, 3]],
  "],\n\t",  
  "[*Dynamic Lung Volumes, z-score*], [], [],\n\t",
  "[#h(1em)FEV#sub[1]],",
  "[",
  table [[which (table [,1] == "fev1_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fev1_z_score"), 3]],
  "],\n\t",
  "[#h(1em)FVC],",
  "[",
  table [[which (table [,1] == "fvc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fvc_z_score"), 3]],
  "],\n\t",
  "[#h(1em)FEV#sub[1]/FVC],",
  "[",
  table [[which (table [,1] == "fev1_fvc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "fev1_fvc_z_score"), 3]],
  "],\n\t",
  "[*Static Lung Volumes, z-score*], [], [],\n\t",
  "[#h(1em)TLC],",
  "[",
  table [[which (table [,1] == "tlc_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "tlc_z_score"), 3]],
  "],\n\t",
  "[#h(1em)RV],",
  "[",
  table [[which (table [,1] == "rv_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "rv_z_score"), 3]],
  "],\n\t",
  "[*Diffusing Capacity, z-score*], [], [],\n\t",
  "[#h(1em)D#sub[LCO]],",
  "[",
  table [[which (table [,1] == "dlco_z_score"), 2]],
  "], [",
  table [[which (table [,1] == "dlco_z_score"), 3]],
  "],\n\t",
  "[*Interpretation*], [], [],\n\t",
  "[#h(1em)Normal],",
  "[",
  table [[which (table [,1] == "spirometry") + 1, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 1, 3]],
  "],\n\t",
  "[#h(1em)Non-Specific],",
  "[",
  table [[which (table [,1] == "spirometry") + 2, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 2, 3]],
  "],\n\t",
  "[#h(1em)Obstructive],",
  "[",
  table [[which (table [,1] == "spirometry") + 3, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 3, 3]],
  "],\n\t",
  "[#h(1em)Restrictive with Normal Spirometry],",
  "[",
  table [[which (table [,1] == "spirometry") + 4, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 4, 3]],
  "],\n\t",
  "[#h(1em)Restrictive with Abnormal Spirometry],",
  "[",
  table [[which (table [,1] == "spirometry") + 5, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 5, 3]],
  "],\n\t",
  "[#h(1em)Mixed],",
  "[",
  table [[which (table [,1] == "spirometry") + 6, 2]],
  "], [",
  table [[which (table [,1] == "spirometry") + 6, 3]],
  "],\n\t",
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-8.txt")

################################################################################
## e-Table 9 - Missing Data
################################################################################

data <- matrix (nrow = 13, ncol = 2)

# Race

data [1, 1] <- pfts %>% 
  filter (is.na (race)) %>% 
  nrow () %>% 
  comma ()

data [1, 2] <- pfts %>% 
  filter (is.na (race)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Pack Years

data [2, 1] <- pfts %>% 
  filter (is.na (pack_years)) %>% 
  nrow () %>% 
  comma ()

data [2, 2] <- pfts %>% 
  filter (is.na (pack_years)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Cough

data [3, 1] <- pfts %>% 
  filter (is.na (cough)) %>% 
  nrow () %>% 
  comma ()

data [3, 2] <- pfts %>% 
  filter (is.na (cough)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Dyspnea

data [4, 1] <- pfts %>% 
  filter (is.na (dyspnea)) %>% 
  nrow () %>% 
  comma ()

data [4, 2] <- pfts %>% 
  filter (is.na (dyspnea)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Wheeze

data [5, 1] <- pfts %>% 
  filter (is.na (wheeze)) %>% 
  nrow () %>% 
  comma ()

data [5, 2] <- pfts %>% 
  filter (is.na (wheeze)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Respiratory Disease

data [6, 1] <- pfts %>% 
  filter (is.na (copd)) %>% 
  nrow () %>% 
  comma ()

data [6, 2] <- pfts %>% 
  filter (is.na (copd)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# CT Findings

data [7, 1] <- pfts %>% 
  filter (
    is.na (emphysema) &
    is.na (honeycombing) &
    is.na (reticulation) &
    is.na (thickening) &
    is.na (traction)
  ) %>% 
  nrow () %>% 
  comma ()

data [7, 2] <- pfts %>% 
  filter (
    is.na (emphysema) &
    is.na (honeycombing) &
    is.na (reticulation) &
    is.na (thickening) &
    is.na (traction)
  ) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Bronchodilator Response

data [8, 1] <- pfts %>% 
  filter (is.na (response)) %>% 
  nrow () %>% 
  comma ()

data [8, 2] <- pfts %>% 
  filter (is.na (response)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Effort

data [9, 1] <- pfts %>% 
  filter (is.na (effort)) %>% 
  nrow () %>% 
  comma ()

data [9, 2] <- pfts %>% 
  filter (is.na (effort)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# RV

data [10, 1] <- pfts %>% 
  filter (is.na (rv_z_score)) %>% 
  nrow () %>% 
  comma ()

data [10, 2] <- pfts %>% 
  filter (is.na (rv_z_score)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# DLCO

data [11, 1] <- pfts %>% 
  filter (is.na (dlco_z_score)) %>% 
  nrow () %>% 
  comma ()

data [11, 2] <- pfts %>% 
  filter (is.na (dlco_z_score)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Location

data [12, 1] <- pfts %>% 
  filter (is.na (lab)) %>% 
  nrow () %>% 
  comma ()

data [12, 2] <- pfts %>% 
  filter (is.na (lab)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

# Specialty

data [13, 1] <- pfts %>% 
  filter (is.na (specialty)) %>% 
  nrow () %>% 
  comma ()

data [13, 2] <- pfts %>% 
  filter (is.na (specialty)) %>% 
  nrow () %>% 
  divide_by (nrow (pfts)) %>%
  multiply_by (100) %>% 
  round (digits = 1) %>% 
  format (nsmall = 1)

table <- paste (
  "#table(\n\t",
  "columns: 3,\n\t",
	"align: (left, center, center),\n\t",
	"table.hline(),\n\t",
	"[], [*Number of Tests \\ with Observation Missing*], [*Percentage of Tests \\ with Observation Missing*],\n\t",
	"table.hline(),\n\t",
  "[Race and Ethnicity], [",
  data [1, 1],
  "], [",
  data [1, 2],
  "%],\n\t",
  "[Pack Years], [",
  data [2, 1],
  "], [",
  data [2, 2],
  "%],\n\t",
  "[Cough], [",
  data [3, 1],
  "], [",
  data [3, 2],
  "%],\n\t",
  "[Dyspnea], [",
  data [4, 1],
  "], [",
  data [4, 2],
  "%],\n\t",
  "[Wheeze], [",
  data [5, 1],
  "], [",
  data [5, 2],
  "%],\n\t",
  "[Respiratory Disease], [",
  data [6, 1],
  "], [",
  data [6, 2],
  "%],\n\t",
  "[Computed Tomography], [",
  data [7, 1],
  "], [",
  data [7, 2],
  "%],\n\t",
  "[Bronchodilator Response], [",
  data [8, 1],
  "], [",
  data [8, 2],
  "%],\n\t",
  "[Spirometry Effort], [",
  data [9, 1],
  "], [",
  data [9, 2],
  "%],\n\t", 
  "[Residual Volume], [",
  data [10, 1],
  "], [",
  data [10, 2],
  "%],\n\t",
  "[Diffusing Capacity for Carbon Monoxide], [",
  data [11, 1],
  "], [",
  data [11, 2],
  "%],\n\t",
  "[Pulmonary Diagnostic Lab], [",
  data [12, 1],
  "], [",
  data [12, 2],
  "%],\n\t",
  "[Specialty of Referring Provider], [",
  data [13, 1],
  "], [",
  data [13, 2],
  "%],\n\t",  
  "table.hline()\n",
  ")", 
  sep = ""
)  
  
write_lines (table, "../tables/e-table-9.txt")

################################################################################
## e-Table 10 - Demographic, Anthropometric, and Pulmonary Function Test 
## Characteristics Associated with Restriction in Patients with Normal
## Spirometry
################################################################################

data <- pfts %>%
  filter (fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645) %>% 
  mutate (age = age / 10) %>% 
  mutate (bmi = bmi / 10) %>% 
  mutate (pack_years = pack_years / 10)

# Age

model_age <- tidy (
  geeglm (
    formula = restriction ~ age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_age_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ age,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Sex

model_sex <- tidy (
  geeglm (
    formula = restriction ~ sex + age + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_sex_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ sex,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Race

model_race <- tidy (
  geeglm (
    formula = restriction ~ race + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (race),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_race_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ race,
    family = binomial (),
    data = data %>% drop_na (race),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Ethnicity

model_ethnicity <- tidy (
  geeglm (
    formula = restriction ~ ethnicity + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data |> drop_na (ethnicity),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_ethnicity_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ ethnicity,
    family = binomial (),
    data = data |> drop_na (ethnicity),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# BMI

model_bmi <- tidy (
  geeglm (
    formula = restriction ~ bmi + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_bmi_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ bmi,
    family = binomial (),
    data = data,
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Pack Years

model_pack_years <- tidy (
  geeglm (
    formula = restriction ~ pack_years + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (pack_years),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_pack_years_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ pack_years,
    family = binomial (),
    data = data %>% drop_na (pack_years),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Bronchodilator Response

model_response <- tidy (
  geeglm (
    formula = restriction ~ response + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (response),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_response_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ response,
    family = binomial (),
    data = data %>% drop_na (response),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Adequate Effort

model_effort <- tidy (
  geeglm (
    formula = restriction ~ effort + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (effort),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_effort_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ effort,
    family = binomial (),
    data = data %>% drop_na (effort),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Residual Volume

model_rv <- tidy (
  geeglm (
    formula = restriction ~ rv_z_score + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (rv_z_score),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_rv_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ rv_z_score,
    family = binomial (),
    data = data %>% drop_na (rv_z_score),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

# Diffusing Capacity

model_dlco <- tidy (
  geeglm (
    formula = restriction ~ dlco_z_score + age + sex + height + fev1_z_score + fvc_z_score + fev1_fvc_z_score,
    family = binomial (),
    data = data %>% drop_na (dlco_z_score),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

model_dlco_unadjusted <- tidy (
  geeglm (
    formula = restriction ~ dlco_z_score,
    family = binomial (),
    data = data %>% drop_na (dlco_z_score),
    id = mrn,
    corstr = "independence"
  ),
  conf.int = TRUE,
  exponentiate = TRUE
)

table <- paste (
  "#table(\n\t",
	"inset: (x: 10pt, y: 4pt),\n\t",
	"columns: 3,\n\t",
	"align: (left, center, center),\n\t",
	"table.hline(),\n\t",
	"[], [*Unadjusted Odds Ratio (95% CI)*], [*Adjusted Odds Ratio (95% CI)*],\n\t",
	"table.hline(),\n\t",
  "[*Age, yr*],[", print_model (model_age_unadjusted), "],[", print_model (model_age), "],\n\t",
  "[*Sex*],[],[],\n\t",
  "[#h(1em)Male],[1.00 (Reference)],[1.00 (Reference)],\n\t",
  "[#h(1em)Female],[", print_model (model_sex_unadjusted), "],[", print_model (model_sex), "],\n\t",
  "[*Race*],[],[],\n\t",
  "[#h(1em)White],[1.00 (Reference)],[1.00 (Reference)],\n\t",
  "[#h(1em)Black],[", print_model_line (model_race_unadjusted, 2), "],[", print_model_line (model_race, 2), "],\n\t",
  "[#h(1em)Asian],[", print_model_line (model_race_unadjusted, 3), "],[", print_model_line (model_race, 3), "],\n\t",
  "[#h(1em)Other],[", print_model_line (model_race_unadjusted, 4), "],[", print_model_line (model_race, 4), "],\n\t",
  "[*Ethnicity*],[],[],\n\t",
  "[#h(1em)Hispanic],[1.00 (Reference)],[1.00 (Reference)],\n\t",
  "[#h(1em)Not Hispanic],[", print_model_line (model_ethnicity_unadjusted, 2), "],[", print_model_line (model_ethnicity, 2), "],\n\t",  
  "[*BMI, kg/m#super[2]*],[", print_model (model_bmi_unadjusted), "],[", print_model (model_bmi), "],\n\t",
  "[*Pack Years, yr*],[", print_model (model_pack_years_unadjusted), "],[", print_model (model_pack_years), "],\n\t",
  "[*Spirometry*],[],[],\n\t",
  "[#h(1em)Bronchodilator Response],[", print_model (model_response_unadjusted), "],[", print_model (model_response), "],\n\t",
  "[#h(1em)Adequate Effort],[", print_model (model_effort_unadjusted), "],[", print_model (model_effort), "],\n\t",
  "[*Static Lung Volumes*],[],[],\n\t",
  "[#h(1em)RV, z-score],[", print_model (model_rv_unadjusted), "],[", print_model (model_rv), "],\n\t",
  "[*Diffusing Capacity*],[],[],\n\t",
  "[#h(1em)D#sub[LCO], z-score],[", print_model (model_dlco_unadjusted), "],[", print_model (model_dlco), "],\n\t",
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-10.txt")

################################################################################
## e-Table 11 - Clinical Characteristics Associated with Restriction in PFTs
## with Normal Spirometry, by Adjustment
################################################################################

table <- paste (
  "#table(\n\t",
	"inset: (x: 6pt, y: 3pt),\n\t",
	"columns: 3,\n\t",
	"align: (left, center, center),\n\t",
	"table.hline(),\n\t",
  "[], [*Unadjusted*], [*Adjusted*],\n\t",
	"table.hline(),\n\t",
	"[*Respiratory Symptoms*],[], [],\n\t",
	"[#h(1em)Cough],",
  "[", print_model (model_cough_unadjusted), "],",
  "[", print_model (model_cough), "],",
  "\n\t",
	"[#h(1em)Dyspnea],",
  "[", print_model (model_dyspnea_unadjusted), "],",
  "[", print_model (model_dyspnea), "],",
  "\n\t",
	"[#h(1em)Wheeze],",
  "[", print_model (model_wheeze_unadjusted), "],",
  "[", print_model (model_wheeze), "],",
  "\n\t",
	"[*Respiratory Diseases*],[], [],\n\t",
	"[#h(1em)Asthma],",
  "[", print_model (model_asthma_unadjusted), "],",
  "[", print_model (model_asthma), "],",
  "\n\t",
	"[#h(1em)Bronchiectasis],",
  "[", print_model (model_bronchiectasis_unadjusted), "],",
  "[", print_model (model_bronchiectasis), "],",
  "\n\t",
	"[#h(1em)Chest Wall Disorder],",
  "[", print_model (model_chest_wall_unadjusted), "],",
  "[", print_model (model_chest_wall), "],",
  "\n\t",
	"[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[", print_model (model_copd_unadjusted), "],",
  "[", print_model (model_copd), "],",
  "\n\t",
	"[#h(1em)Interstitial Lung Disease],",
  "[", print_model (model_ild_unadjusted), "],",
  "[", print_model (model_ild), "],",
  "\n\t",
	"[#h(1em)Neuromuscular Disease],",
  "[", print_model (model_neuromuscular_unadjusted), "],",
  "[", print_model (model_neuromuscular), "],",
  "\n\t",
	"[*Chest Computed Tomography Findings*],[], [],\n\t",
	"[#h(1em)Bronchial Wall Thickening],",
  "[", print_model (model_thickening_unadjusted), "],",
  "[", print_model (model_thickening), "],",
  "\n\t",
	"[#h(1em)Emphysema],",
  "[", print_model (model_emphysema_unadjusted), "],",
  "[", print_model (model_emphysema), "],",
  "\n\t",
	"[#h(1em)Honeycombing],",
  "[", print_model (model_honeycombing_unadjusted), "],",
  "[", print_model (model_honeycombing), "],",
  "\n\t",
	"[#h(1em)Reticulation],",
  "[", print_model (model_reticulation_unadjusted), "],",
  "[", print_model (model_reticulation), "],",
  "\n\t",
	"[#h(1em)Traction Bronchiectasis],",
  "[", print_model (model_traction_unadjusted), "],",
  "[", print_model (model_traction), "],",
  "\n\t",
	"[*Event*],[], [],\n\t",
	"[#h(1em)ED Visit with Respiratory Complaint],",
  "[", print_model_ph (model_ed_unadjusted), "],",
  "[", print_model_ph (model_ed), "],",
  "\n\t",
	"[#h(1em)Death from Any Cause],",
  "[", print_model_ph (model_death_unadjusted), "],",
  "[", print_model_ph (model_death), "],",
  "\n\t",   
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-11.txt")


################################################################################
## e-Table 12 - Clinical Characteristics Associated with Restriction in PFTs
## with Normal Spirometry, by Sampling
################################################################################

table <- paste (
  "#table(\n\t",
	"inset: (x: 6pt, y: 3pt),\n\t",
	"columns: 5,\n\t",
	"align: (left, center, center),\n\t",
	"table.hline(),\n\t",
  "[], table.cell(colspan:4, [*Pulmonary Function Tests Included*]),\n\t",
  "table.hline(start:1, end:5),\n\t",
	"[], [*All*], [*First*], [*Last*], [*Random*],\n\t",
	"table.hline(),\n\t",
	"[*Respiratory Symptoms*], [], [], [], [],\n\t",
	"[#h(1em)Cough],",
	"[", print_model (model_cough), "],",
	"[", print_model (model_cough_first), "],",
	"[", print_model (model_cough_last), "],",
	"[", print_model (model_cough_random), "],",
  "\n\t",
	"[#h(1em)Dyspnea],",
	"[", print_model (model_dyspnea), "],",
	"[", print_model (model_dyspnea_first), "],",
	"[", print_model (model_dyspnea_last), "],",
	"[", print_model (model_dyspnea_random), "],",
  "\n\t",
	"[#h(1em)Wheeze],",
	"[", print_model (model_wheeze), "],",
	"[", print_model (model_wheeze_first), "],",
	"[", print_model (model_wheeze_last), "],",
	"[", print_model (model_wheeze_random), "],",
  "\n\t",
	"[*Respiratory Diseases*], [], [], [], [],\n\t",
	"[#h(1em)Asthma],",
	"[", print_model (model_asthma), "],",
	"[", print_model (model_asthma_first), "],",
	"[", print_model (model_asthma_last), "],",
	"[", print_model (model_asthma_random), "],",
  "\n\t",
	"[#h(1em)Bronchiectasis],",
	"[", print_model (model_bronchiectasis), "],",
	"[", print_model (model_bronchiectasis_first), "],",
	"[", print_model (model_bronchiectasis_last), "],",
	"[", print_model (model_bronchiectasis_random), "],",
  "\n\t",
	"[#h(1em)Chest Wall Disorder],",
	"[", print_model (model_chest_wall), "],",
	"[", print_model (model_chest_wall_first), "],",
	"[", print_model (model_chest_wall_last), "],",
	"[", print_model (model_chest_wall_random), "],",
  "\n\t",
	"[#h(1em)Chronic Obstructive Pulmonary Disease],",
	"[", print_model (model_copd), "],",
	"[", print_model (model_copd_first), "],",
	"[", print_model (model_copd_last), "],",
	"[", print_model (model_copd_random), "],",
  "\n\t",
	"[#h(1em)Interstitial Lung Disease],",
	"[", print_model (model_ild), "],",
	"[", print_model (model_ild_first), "],",
	"[", print_model (model_ild_last), "],",
	"[", print_model (model_ild_random), "],",
  "\n\t",
	"[#h(1em)Neuromuscular Disease],",
	"[", print_model (model_neuromuscular), "],",
	"[", print_model (model_neuromuscular_first), "],",
	"[", print_model (model_neuromuscular_last), "],",
	"[", print_model (model_neuromuscular_random), "],",
  "\n\t",
	"[*Chest Computed Tomography Findings*], [], [], [], [],\n\t",
	"[#h(1em)Bronchial Wall Thickening],",
	"[", print_model (model_thickening), "],",
	"[", print_model (model_thickening_first), "],",
	"[", print_model (model_thickening_last), "],",
	"[", print_model (model_thickening_random), "],",
  "\n\t",
	"[#h(1em)Emphysema],",
	"[", print_model (model_emphysema), "],",
	"[", print_model (model_emphysema_first), "],",
	"[", print_model (model_emphysema_last), "],",
	"[", print_model (model_emphysema_random), "],",
  "\n\t",
	"[#h(1em)Honeycombing],",
	"[", print_model (model_honeycombing), "],",
	"[", print_model (model_honeycombing_first), "],",
	"[", print_model (model_honeycombing_last), "],",
	"[", print_model (model_honeycombing_random), "],",
  "\n\t",
	"[#h(1em)Reticulation],",
	"[", print_model (model_reticulation), "],",
	"[", print_model (model_reticulation_first), "],",
	"[", print_model (model_reticulation_last), "],",
	"[", print_model (model_reticulation_random), "],",
  "\n\t",
	"[#h(1em)Traction Bronchiectasis],",
	"[", print_model (model_traction), "],",
	"[", print_model (model_traction_first), "],",
	"[", print_model (model_traction_last), "],",
	"[", print_model (model_traction_random), "],",
  "\n\t",
	"[*Events*], [], [], [], [],\n\t",
	"[#h(1em)ED Visit with Respiratory Complaint],",
	"[", print_model_ph (model_ed), "],",
	"[", print_model_ph (model_ed_first), "],",
	"[", print_model_ph (model_ed_last), "],",
	"[", print_model_ph (model_ed_random), "],",
  "\n\t",
	"[#h(1em)Death from Any Cause],",
	"[", print_model_ph (model_death), "],",
	"[", print_model_ph (model_death_first), "],",
	"[", print_model_ph (model_death_last), "],",
	"[", print_model_ph (model_death_random), "],",
  "\n\t",    
	"table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-12.txt")

################################################################################
## e-Table 13 - Clinical Characteristics Associated with Restriction in PFTs
## with Normal Spirometry, by Sex
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 3pt),\n\t",
  "columns: 3,\n\t",
  "align: (left, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 2, [*Patient Sex*]),\n\t",
	"table.hline(start:1, end:3),\n\t",
  "[], [*Male*], [*Female*],\n\t",
  "[], [$n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & sex == 1))),
  "$], [$n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & sex == 2))),
  "$],\n\t",
  "table.hline(),\n\t",
  "[*Respiratory Symptoms*], [], [],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough_sex_1),"],",
  "[",print_model (model_cough_sex_2),"],\n\t",
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea_sex_1),"],",
  "[",print_model (model_dyspnea_sex_2),"],\n\t",
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze_sex_1),"],",
  "[",print_model (model_wheeze_sex_2),"],\n\t",
  "[*Respiratory Disease Diagnoses*], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma_sex_1),"],",
  "[",print_model (model_asthma_sex_2),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis_sex_1),"],",
  "[",print_model (model_bronchiectasis_sex_2),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall_sex_1),"],",
  "[",print_model (model_chest_wall_sex_2),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd_sex_1),"],",
  "[",print_model (model_copd_sex_2),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild_sex_1),"],",
  "[",print_model (model_ild_sex_2),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular_sex_1),"],",
  "[",print_model (model_neuromuscular_sex_2),"],\n\t",
  "[*Chest Computed Tomography Findings*], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening_sex_1),"],",
  "[",print_model (model_thickening_sex_2),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema_sex_1),"],",
  "[",print_model (model_emphysema_sex_2),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing_sex_1),"],",
  "[",print_model (model_honeycombing_sex_2),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation_sex_1),"],",
  "[",print_model (model_reticulation_sex_2),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction_sex_1),"],",
  "[",print_model (model_traction_sex_2),"],\n\t",    
  "[*Event*], [], [],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed_sex_1),"],",
  "[",print_model_ph (model_ed_sex_2),"],\n\t",
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death_sex_1),"],",
  "[",print_model_ph (model_death_sex_2),"],\n\t",  
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-13.txt")

################################################################################
## e-Table 14 - Clinical Characteristics Associatd with Restriction in PFTs with
## Normal Spirometry by Race
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 4pt, y: 4pt),\n\t",
  "columns: 5,\n\t",
  "align: (left, center, center, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 4, [*Adjusted Association (95% CI)*]),\n\t",
	"table.hline(start:1, end:6),\n\t",
  "[], [*White*], [*Black*], [*Asian*], [*Other*],\n\t",
  "[], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & race == 1))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & race == 2))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & race == 3))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & race == 4))),  
  "$)*],\n\t",
  "table.hline(),\n\t",
  "[*Respiratory Symptoms*], [], [], [], [],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough_race_1),"],",
  "[",print_model (model_cough_race_2),"],",
  "[",print_model (model_cough_race_3),"],",
  "[",print_model (model_cough_race_4),"],\n\t",  
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea_race_1),"],",
  "[",print_model (model_dyspnea_race_2),"],",
  "[",print_model (model_dyspnea_race_3),"],",
  "[",print_model (model_dyspnea_race_4),"],\n\t", 
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze_race_1),"],",
  "[",print_model (model_wheeze_race_2),"],",
  "[",print_model (model_wheeze_race_3),"],",
  "[",print_model (model_wheeze_race_4),"],\n\t", 
  "[*Respiratory Disease Diagnoses*], [], [], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma_race_1),"],",
  "[",print_model (model_asthma_race_2),"],",
  "[",print_model (model_asthma_race_3),"],",
  "[",print_model (model_asthma_race_4),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis_race_1),"],",
  "[",print_model (model_bronchiectasis_race_2),"],",
  "[",print_model (model_bronchiectasis_race_3),"],",
  "[",print_model (model_bronchiectasis_race_4),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall_race_1),"],",
  "[",print_model (model_chest_wall_race_2),"],",
  "[",print_model (model_chest_wall_race_3),"],",
  "[",print_model (model_chest_wall_race_4),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd_race_1),"],",
  "[",print_model (model_copd_race_2),"],",
  "[",print_model (model_copd_race_3),"],",
  "[",print_model (model_copd_race_4),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild_race_1),"],",
  "[",print_model (model_ild_race_2),"],",
  "[",print_model (model_ild_race_3),"],",
  "[",print_model (model_ild_race_4),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular_race_1),"],",
  "[",print_model (model_neuromuscular_race_2),"],",
  "[",print_model (model_neuromuscular_race_3),"],",
  "[",print_model (model_neuromuscular_race_4),"],\n\t",
  "[*Chest Computed Tomography Findings*], [], [], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening_race_1),"],",
  "[",print_model (model_thickening_race_2),"],",
  "[",print_model (model_thickening_race_3),"],",
  "[",print_model (model_thickening_race_4),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema_race_1),"],",
  "[",print_model (model_emphysema_race_2),"],",
  "[",print_model (model_emphysema_race_3),"],",
  "[",print_model (model_emphysema_race_4),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing_race_1),"],",
  "[",print_model (model_honeycombing_race_2),"],",
  "[",print_model (model_honeycombing_race_3),"],",
  "[",print_model (model_honeycombing_race_4),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation_race_1),"],",
  "[",print_model (model_reticulation_race_2),"],",
  "[",print_model (model_reticulation_race_3),"],",
  "[",print_model (model_reticulation_race_4),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction_race_1),"],",
  "[",print_model (model_traction_race_2),"],",
  "[",print_model (model_traction_race_3),"],",
  "[",print_model (model_traction_race_4),"],\n\t",
  "[*Event*], [], [], [], [],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed_race_1),"],",
  "[",print_model_ph (model_ed_race_2),"],",
  "[",print_model_ph (model_ed_race_3),"],",
  "[",print_model_ph (model_ed_race_4),"],\n\t",  
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death_race_1),"],",
  "[",print_model_ph (model_death_race_2),"],",
  "[",print_model_ph (model_death_race_3),"],",
  "[",print_model_ph (model_death_race_4),"],\n\t",  
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-14.txt")

################################################################################
## e-Table 15 - Clinical Implications of Restriction in PFTs with
## Normal Spirometry by Lab
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 4pt, y: 4pt),\n\t",
  "columns: 5,\n\t",
  "align: (left, center, center, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 4, [*Adjusted Association (95% CI)*]),\n\t",
	"table.hline(start:1, end:6),\n\t",
  "[], [*Lab 1*], [*Lab 2*], [*Lab 3*], [*Lab 4*],\n\t",
  "[*Outcome*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & lab == 1))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & lab == 2))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & lab == 3))),
  "$)*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & lab == 4))),  
  "$)*],\n\t",
  "table.hline(),\n\t",
  "[*Respiratory Symptoms*], [], [], [], [],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough_lab_1),"],",
  "[",print_model (model_cough_lab_2),"],",
  "[",print_model (model_cough_lab_3),"],",
  "[","---","],\n\t",  
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea_lab_1),"],",
  "[",print_model (model_dyspnea_lab_2),"],",
  "[",print_model (model_dyspnea_lab_3),"],",
  "[","---","],\n\t", 
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze_lab_1),"],",
  "[",print_model (model_wheeze_lab_2),"],",
  "[",print_model (model_wheeze_lab_3),"],",
  "[","---","],\n\t", 
  "[*Respiratory Disease Diagnoses*], [], [], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma_lab_1),"],",
  "[",print_model (model_asthma_lab_2),"],",
  "[",print_model (model_asthma_lab_3),"],",
  "[",print_model (model_asthma_lab_4),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis_lab_1),"],",
  "[",print_model (model_bronchiectasis_lab_2),"],",
  "[",print_model (model_bronchiectasis_lab_3),"],",
  "[",print_model (model_bronchiectasis_lab_4),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall_lab_1),"],",
  "[",print_model (model_chest_wall_lab_2),"],",
  "[","---","],",
  "[","---","],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd_lab_1),"],",
  "[",print_model (model_copd_lab_2),"],",
  "[",print_model (model_copd_lab_3),"],",
  "[",print_model (model_copd_lab_4),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild_lab_1),"],",
  "[",print_model (model_ild_lab_2),"],",
  "[",print_model (model_ild_lab_3),"],",
  "[",print_model (model_ild_lab_4),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular_lab_1),"],",
  "[",print_model (model_neuromuscular_lab_2),"],",
  "[",print_model (model_neuromuscular_lab_3),"],",
  "[",print_model (model_neuromuscular_lab_4),"],\n\t",
  "[*Chest Computed Tomography Findings*], [], [], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening_lab_1),"],",
  "[",print_model (model_thickening_lab_2),"],",
  "[",print_model (model_thickening_lab_3),"],",
  "[",print_model (model_thickening_lab_4),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema_lab_1),"],",
  "[",print_model (model_emphysema_lab_2),"],",
  "[",print_model (model_emphysema_lab_3),"],",
  "[",print_model (model_emphysema_lab_4),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing_lab_1),"],",
  "[",print_model (model_honeycombing_lab_2),"],",
  "[",print_model (model_honeycombing_lab_3),"],",
  "[",print_model (model_honeycombing_lab_4),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation_lab_1),"],",
  "[",print_model (model_reticulation_lab_2),"],",
  "[",print_model (model_reticulation_lab_3),"],",
  "[",print_model (model_reticulation_lab_4),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction_lab_1),"],",
  "[",print_model (model_traction_lab_2),"],",
  "[",print_model (model_traction_lab_3),"],",
  "[",print_model (model_traction_lab_4),"],\n\t",
  "[*Event*], [], [], [], [],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed_lab_1),"],",
  "[",print_model_ph (model_ed_lab_2),"],",
  "[",print_model_ph (model_ed_lab_3),"],",
  "[",print_model_ph (model_ed_lab_4),"],\n\t",  
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death_lab_1),"],",
  "[",print_model_ph (model_death_lab_2),"],",
  "[",print_model_ph (model_death_lab_3),"],",
  "[",print_model_ph (model_death_lab_4),"],\n\t",  
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-15.txt")

################################################################################
## e-Table 16 - Clinical Implications of Restriction in PFTs with Normal
## Spirometry by Referring Specialty
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 3pt),\n\t",
  "columns: 3,\n\t",
  "align: (left, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 2, [*Adjusted Association (95% CI)*]),\n\t",
	"table.hline(start:1, end:3),\n\t",
  "[], [*Pulmonology*], [*Primary Care*],\n\t",
  "[*Outcome*], [*($n = ",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & specialty == 1))),
  "$*)], [*($n =",
  comma (nrow (filter (pfts, fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645 & specialty == 2))),
  "$*)],\n\t",
  "table.hline(),\n\t",
  "[*Respiratory Symptoms*], [], [],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough_specialty_1),"],",
  "[",print_model (model_cough_specialty_2),"],\n\t",
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea_specialty_1),"],",
  "[",print_model (model_dyspnea_specialty_2),"],\n\t",
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze_specialty_1),"],",
  "[",print_model (model_wheeze_specialty_2),"],\n\t",
  "[*Respiratory Disease Diagnoses*], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma_specialty_1),"],",
  "[",print_model (model_asthma_specialty_2),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis_specialty_1),"],",
  "[",print_model (model_bronchiectasis_specialty_2),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall_specialty_1),"],",
  "[",print_model (model_chest_wall_specialty_2),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd_specialty_1),"],",
  "[",print_model (model_copd_specialty_2),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild_specialty_1),"],",
  "[",print_model (model_ild_specialty_2),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular_specialty_1),"],",
  "[",print_model (model_neuromuscular_specialty_2),"],\n\t",
  "[*Chest Computed Tomography Findings*], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening_specialty_1),"],",
  "[",print_model (model_thickening_specialty_2),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema_specialty_1),"],",
  "[",print_model (model_emphysema_specialty_2),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing_specialty_1),"],",
  "[",print_model (model_honeycombing_specialty_2),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation_specialty_1),"],",
  "[",print_model (model_reticulation_specialty_2),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction_specialty_1),"],",
  "[",print_model (model_traction_specialty_2),"],\n\t",    
  "[*Event*], [], [],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed_specialty_1),"],",
  "[",print_model_ph (model_ed_specialty_2),"],\n\t",
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death_specialty_1),"],",
  "[",print_model_ph (model_death_specialty_2),"],\n\t",  
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-16.txt")

################################################################################
## e-Table 17 - Multiple Imputation Analysis for Missing Data
################################################################################

data <- pfts %>%
  filter (fvc_z_score >= -1.645 & fev1_fvc_z_score >= -1.645) %>%
  select (
    mrn,
    date,
    lab,
    age,
    sex,
    height,
    weight,
    bmi,
    race,
    ethnicity,
    pack_years,
    cough,
    dyspnea,
    wheeze,
    fev1_z_score,
    fvc_z_score,
    fev1_fvc_z_score,
    tlc_z_score,
    rv_z_score,
    dlco_z_score,
    kco_z_score,
    source,
    asthma,
    bronchiectasis,
    chest_wall,
    copd,
    ild,
    neuromuscular,
    emphysema,
    honeycombing,
    reticulation,
    thickening,
    traction,
    restriction
  ) %>%
  mutate (cough = as.logical (cough)) %>%
  mutate (dyspnea = as.logical (dyspnea)) %>%
  mutate (wheeze = as.logical (wheeze)) %>%
  mutate (asthma = as.logical (asthma)) %>%
  mutate (bronchiectasis = as.logical (bronchiectasis)) %>%
  mutate (chest_wall = as.logical (chest_wall)) %>%
  mutate (copd = as.logical (copd)) %>%
  mutate (ild = as.logical (ild)) %>%
  mutate (neuromuscular = as.logical (neuromuscular)) %>%
  mutate (emphysema = as.logical (emphysema)) %>%
  mutate (honeycombing = as.logical (honeycombing)) %>%
  mutate (reticulation = as.logical (reticulation)) %>%
  mutate (thickening = as.logical (thickening)) %>%
  mutate (traction = as.logical (traction)) %>%
  mutate (restriction = as.logical (restriction))

method <- make.method (data)

method ["mrn"]    <- ""
method ["date"]   <- ""
method ["source"] <- ""

pmm_vars <- c(
  "age", "height", "weight", "bmi", "pack_years",
  "fev1_z_score", "fvc_z_score", "fev1_fvc_z_score", "tlc_z_score",
  "rv_z_score", "dlco_z_score", "kco_z_score"
)
method [pmm_vars] <- "pmm"

method ["race"]      <- "polyreg"
method ["ethnicity"] <- "polyreg"
method ["lab"] <- "polyreg"

binary_vars <- c(
  "sex", "cough", "dyspnea", "wheeze",
  "asthma", "bronchiectasis", "chest_wall", "copd", "ild",
  "neuromuscular", "emphysema", "honeycombing",
  "reticulation", "thickening", "traction", "restriction"
)

method [binary_vars] <- "logreg"

predictors <- make.predictorMatrix (data)

predictors [, c("mrn", "date")] <- 0

imputation <- mice(
  data,
  method = method,
  predictorMatrix = predictors,
  m = 50,    # 50 imputed datasets
  maxit = 20,    # 20 iterations
  seed = 42,
  printFlag = FALSE
)

data_imputed <- complete (imputation, action = "all")

results <- character (14)

results [1] <- get_result_imputed (data_imputed, "cough")
results [2] <- get_result_imputed (data_imputed, "dyspnea")
results [3] <- get_result_imputed (data_imputed, "wheeze")
results [4] <- get_result_imputed (data_imputed, "asthma")
results [5] <- get_result_imputed (data_imputed, "bronchiectasis")
results [6] <- get_result_imputed (data_imputed, "chest_wall")
results [7] <- get_result_imputed (data_imputed, "copd")
results [8] <- get_result_imputed (data_imputed, "ild")
results [9] <- get_result_imputed (data_imputed, "neuromuscular")
results [10] <- get_result_imputed (data_imputed, "thickening")
results [11] <- get_result_imputed (data_imputed, "emphysema")
results [12] <- get_result_imputed (data_imputed, "honeycombing")
results [13] <- get_result_imputed (data_imputed, "reticulation")
results [14] <- get_result_imputed (data_imputed, "traction")

table <- paste (
  "#table(\n\t",
	  "inset: (x: 10pt, y: 3pt),\n\t",
	  "columns: 4,\n\t",
	  "align: (left, center, center, center),\n\t",
	  "table.hline(),\n\t",
	  "[], [*Excluding Missing Data*], [], [*Imputing Missing Data*],\n\t",
	  "table.hline(start:1, end:2), table.hline(start:3, end:4),\n\t",
	  "[*Outcome*], [*Adjusted Odds Ratio (95% CI)*], [], [*Adjusted Odds Ratio (95% CI)*],\n\t",
	  "table.hline(),\n\t",
    "[*Respiratory Symptoms*], [], [], [],\n\t",
	  "[#h(1em)Cough], [", print_model (model_cough), "], [], [", results [1], "],\n\t",
	  "[#h(1em)Dyspnea], [", print_model (model_dyspnea), "], [], [", results [2], "],\n\t",
	  "[#h(1em)Wheeze], [", print_model (model_wheeze), "], [], [", results [3], "],\n\t",
    "[*Respiratory Diseases*], [], [], [],\n\t",
	  "[#h(1em)Asthma], [", print_model (model_asthma), "], [], [", results [4], "],\n\t",
	  "[#h(1em)Bronchiectasis], [", print_model (model_bronchiectasis), "], [], [", results [5], "],\n\t",
	  "[#h(1em)Chest Wall Disorder], [", print_model (model_chest_wall), "], [], [", results [6], "],\n\t",
	  "[#h(1em)Chronic Obstructive Pulmonary Disease], [", print_model (model_copd), "], [], [", results [7], "],\n\t",
	  "[#h(1em)Interstitial Lung Disease], [", print_model (model_ild), "], [], [", results [8], "],\n\t",
	  "[#h(1em)Neuromuscular Disorder], [", print_model (model_neuromuscular), "], [], [", results [9], "],\n\t",
    "[*Computed Tomography Findings*], [], [], [],\n\t",
	  "[#h(1em)Bronchial Wall Thickening], [", print_model (model_thickening), "], [], [", results [10], "],\n\t",
	  "[#h(1em)Emphysema], [", print_model (model_emphysema), "], [], [", results [11], "],\n\t",
	  "[#h(1em)Honeycombing], [", print_model (model_honeycombing), "], [], [", results [12], "],\n\t",
	  "[#h(1em)Reticulation], [", print_model (model_reticulation), "], [], [", results [13], "],\n\t",
	  "[#h(1em)Traction Bronchiectasis], [", print_model (model_traction), "], [], [", results [14], "],\n\t",
	  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-17.txt")

################################################################################
## e-Table 18 - Tipping Point Analysis for Missing Data
################################################################################

results <- matrix (data = NA, nrow = 14, ncol = 6)

results [1,] <- get_tipping_point (pfts, "cough")
results [2,] <- get_tipping_point (pfts, "dyspnea")
results [3,] <- get_tipping_point (pfts, "wheeze")
results [4,] <- get_tipping_point (pfts, "asthma")
results [5,] <- get_tipping_point (pfts, "bronchiectasis")
results [6,] <- get_tipping_point (pfts, "chest_wall")
results [7,] <- get_tipping_point (pfts, "copd")
results [8,] <- get_tipping_point (pfts, "ild")
results [9,] <- get_tipping_point (pfts, "neuromuscular")
results [10,] <- get_tipping_point (pfts, "thickening")
results [11,] <- get_tipping_point (pfts, "emphysema")
results [12,] <- get_tipping_point (pfts, "honeycombing")
results [13,] <- get_tipping_point (pfts, "reticulation")
results [14,] <- get_tipping_point (pfts, "traction")

table <- paste (
  "#table(\n\t",
	"inset: (x: 6pt, y: 3pt),\n\t",
	"columns: 8,\n\t",
	"align: (left, center, center, center, center, center, center, center),\n\t",
	"table.hline(),\n\t",
  "[], table.cell(colspan: 3, [*Results Observed in PFTs with Normal Spirometry*]), [], table.cell(colspan: 3, [*Results Needed in PFTs with Normal Spirometry*]),\n\t",
  "[], table.cell(colspan: 3, [*and Documented Outcomes*]), [], table.cell(colspan: 3, [*and Missing Outcomes to Lose Statistical Significance*]),\n\t",
  "table.hline(start:1, end:4), table.hline(start:5, end:8),\n\t",
  "[], [*Prevalence of*], [*Prevalence of*], [], [], [*Prevalence of*], [*Prevalence of*], [],\n\t",
  "[], [*Outcome in PFTs*], [*Outcome in PFTs*], [*Odds Ratio*], [], [*Outcome in PFTs*], [*Outcome in PFTs*], [*Odds Ratio*],\n\t",
  "[*Outcome*], [*with Restriction*], [*without Restriction*], [*of Outcome*], [], [*with Restriction*], [*without Restriction*], [*of Outcome*],\n\t",
  "table.hline(),\n\t",
  "table.cell(colspan: 8, [*Respiratory Symptoms*]),\n\t",
  print_tipping_point ("Cough", results [1,]),
  print_tipping_point ("Dyspnea", results [2,]),
  print_tipping_point ("Wheeze", results [3,]),
  "table.cell(colspan: 8, [*Respiratory Diseases*]),\n\t",
  print_tipping_point ("Asthma", results [4,]),
  print_tipping_point ("Bronchiectasis", results [5,]),
  print_tipping_point ("Chest Wall Disorder", results [6,]),
  print_tipping_point ("Chronic Obstructive Pulmonary Disease", results [7,]),
  print_tipping_point ("Interstitial Lung Disease", results [8,]),
  print_tipping_point ("Neuromuscular Disorder", results [9,]),
  "table.cell(colspan: 8, [*Chest Computed Tomography Findings*]),\n\t",
  print_tipping_point ("Bronchial Wall Thickening", results [10,]),
  print_tipping_point ("Emphysema", results [11,]),
  print_tipping_point ("Honeycombing", results [12,]),
  print_tipping_point ("Reticulation", results [13,]),
  print_tipping_point ("Traction Bronchiectasis", results [14,]),  
	"table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-18.txt")

################################################################################
## e-Table 19 - Differences in the Association of Respiratory Diseases with
## Restriction in PFTs with Normal Spirometry Using the MAP Algorithm versus the
## Presence of at least One ICD-10 Code
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 3pt),\n\t",
  "columns: 3,\n\t",
  "align: (left, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 2, [*Adjusted Odds Ratio (95% CI)*]),\n\t",
	"table.hline(start:1, end:3),\n\t",
  "[*Respiratory Disease*], [*MAP Algorithm*], [*$>=$ 1 ICD Code*],\n\t",
  "table.hline(),\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma),"],",
  "[",print_model (model_asthma_icd),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis),"],",
  "[",print_model (model_bronchiectasis_icd),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall),"],",
  "[",print_model (model_chest_wall_icd),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd),"],",
  "[",print_model (model_copd_icd),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild),"],",
  "[",print_model (model_ild_icd),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular),"],",
  "[",print_model (model_neuromuscular_icd),"],\n\t",
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-19.txt")

################################################################################
## e-Table 20 - Differences in Outcomes Associated with Restriction in PFTs with
## Normal Spirometry when Normal Spirometry Is Defined with Race-Specific versus
## Race-Neutral Reference Equations
################################################################################

table <- paste (
  "#table(\n\t",
  "inset: (x: 10pt, y: 4pt),\n\t",
  "columns: 3,\n\t",
  "align: (left, center, center),\n\t",
  "table.hline(),\n\t",
  "[], table.cell(colspan: 2, [*Adjusted Association (95% CI)*]),\n\t",
	"table.hline(start:1, end:3),\n\t",
  "[*Outcome*], [*Race-Neutral Equations*], [*Race-Specific Equations*],\n\t",
  "table.hline(),\n\t",
  "[*Respiratory Symptoms*], [], [],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough),"],",
  "[",print_model (model_cough_specific),"],\n\t",
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea),"],",
  "[",print_model (model_dyspnea_specific),"],\n\t",
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze),"],",
  "[",print_model (model_wheeze_specific),"],\n\t",
  "[*Respiratory Disease Diagnoses*], [], [],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma),"],",
  "[",print_model (model_asthma_specific),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis),"],",
  "[",print_model (model_bronchiectasis_specific),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall),"],",
  "[",print_model (model_chest_wall_specific),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd),"],",
  "[",print_model (model_copd_specific),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild),"],",
  "[",print_model (model_ild_specific),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular),"],",
  "[",print_model (model_neuromuscular_specific),"],\n\t",
  "[*Chest Computed Tomography Findings*], [], [],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening),"],",
  "[",print_model (model_thickening_specific),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema),"],",
  "[",print_model (model_emphysema_specific),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing),"],",
  "[",print_model (model_honeycombing_specific),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation),"],",
  "[",print_model (model_reticulation_specific),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction),"],",
  "[",print_model (model_traction_specific),"],\n\t",    
  "[*Event*], [], [],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed),"],",
  "[",print_model_ph (model_ed_specific),"],\n\t",
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death),"],",
  "[",print_model_ph (model_death_specific),"],\n\t",  
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-20.txt")

################################################################################
## e-Table 21 - Differences in Outcomes Associated with Restriction in PFTs with
## Normal Spirometry when Normal Spirometry Is Defined with Race-Specific versus
## Race-Neutral Reference Equations, by Race
################################################################################

table <- paste (
  "#table(\n\t",
	"inset: (x: 6pt, y: 4pt),\n\t",
	"columns: 6,\n\t",
	"align: (left, center, center, center, center, center),\n\t",
	"table.hline(),\n\t",
	"[], table.cell(colspan: 5, [*Adjusted Association (95% CI)*]),\n\t",
	"table.hline(start:1, end:6),\n\t",
  "[],table.cell(colspan: 2, [*White Patients*]),[],table.cell(colspan: 2, [*Black Patients*]),\n\t",
  "table.hline(start:1, end:3), table.hline(start:4, end:6),\n\t",
  "[*Outcome*],[*Race-Neutral*],[*Race-Specific*],[],[*Race-Neutral*],[*Race-Specific*],\n\t",
	"table.hline(),\n\t",
  "[*Respiratory Symptoms*],[],[],[],[],[],\n\t",
  "[#h(1em)Cough],",
  "[",print_model (model_cough_race_1),"],",
  "[",print_model (model_cough_specific_race_1),"],",
  "[],",
  "[",print_model (model_cough_race_2),"],",
  "[",print_model (model_cough_specific_race_2),"],\n\t",
  "[#h(1em)Dyspnea],",
  "[",print_model (model_dyspnea_race_1),"],",
  "[",print_model (model_dyspnea_specific_race_1),"],",
  "[],",
  "[",print_model (model_dyspnea_race_2),"],",
  "[",print_model (model_dyspnea_specific_race_2),"],\n\t",
  "[#h(1em)Wheeze],",
  "[",print_model (model_wheeze_race_1),"],",
  "[",print_model (model_wheeze_specific_race_1),"],",
  "[],",
  "[",print_model (model_wheeze_race_2),"],",
  "[",print_model (model_wheeze_specific_race_2),"],\n\t",
  "[*Respiratory Diseases*],[],[],[],[],[],\n\t",
  "[#h(1em)Asthma],",
  "[",print_model (model_asthma_race_1),"],",
  "[",print_model (model_asthma_specific_race_1),"],",
  "[],",
  "[",print_model (model_asthma_race_2),"],",
  "[",print_model (model_asthma_specific_race_2),"],\n\t",
  "[#h(1em)Bronchiectasis],",
  "[",print_model (model_bronchiectasis_race_1),"],",
  "[",print_model (model_bronchiectasis_specific_race_1),"],",
  "[],",
  "[",print_model (model_bronchiectasis_race_2),"],",
  "[",print_model (model_bronchiectasis_specific_race_2),"],\n\t",
  "[#h(1em)Chest Wall Disorder],",
  "[",print_model (model_chest_wall_race_1),"],",
  "[",print_model (model_chest_wall_specific_race_1),"],",
  "[],",
  "[",print_model (model_chest_wall_race_2),"],",
  "[",print_model (model_chest_wall_specific_race_2),"],\n\t",
  "[#h(1em)Chronic Obstructive Pulmonary Disease],",
  "[",print_model (model_copd_race_1),"],",
  "[",print_model (model_copd_specific_race_1),"],",
  "[],",
  "[",print_model (model_copd_race_2),"],",
  "[",print_model (model_copd_specific_race_2),"],\n\t",
  "[#h(1em)Interstitial Lung Disease],",
  "[",print_model (model_ild_race_1),"],",
  "[",print_model (model_ild_specific_race_1),"],",
  "[],",
  "[",print_model (model_ild_race_2),"],",
  "[",print_model (model_ild_specific_race_2),"],\n\t",
  "[#h(1em)Neuromuscular Disorder],",
  "[",print_model (model_neuromuscular_race_1),"],",
  "[",print_model (model_neuromuscular_specific_race_1),"],",
  "[],",
  "[",print_model (model_neuromuscular_race_2),"],",
  "[",print_model (model_neuromuscular_specific_race_2),"],\n\t",
  "[*Computed Tomography Findings*],[],[],[],[],[],\n\t",
  "[#h(1em)Bronchial Wall Thickening],",
  "[",print_model (model_thickening_race_1),"],",
  "[",print_model (model_thickening_specific_race_1),"],",
  "[],",
  "[",print_model (model_thickening_race_2),"],",
  "[",print_model (model_thickening_specific_race_2),"],\n\t",
  "[#h(1em)Emphysema],",
  "[",print_model (model_emphysema_race_1),"],",
  "[",print_model (model_emphysema_specific_race_1),"],",
  "[],",
  "[",print_model (model_emphysema_race_2),"],",
  "[",print_model (model_emphysema_specific_race_2),"],\n\t",
  "[#h(1em)Honeycombing],",
  "[",print_model (model_honeycombing_race_1),"],",
  "[",print_model (model_honeycombing_specific_race_1),"],",
  "[],",
  "[",print_model (model_honeycombing_race_2),"],",
  "[",print_model (model_honeycombing_specific_race_2),"],\n\t",
  "[#h(1em)Reticulation],",
  "[",print_model (model_reticulation_race_1),"],",
  "[",print_model (model_reticulation_specific_race_1),"],",
  "[],",
  "[",print_model (model_reticulation_race_2),"],",
  "[",print_model (model_reticulation_specific_race_2),"],\n\t",
  "[#h(1em)Traction Bronchiectasis],",
  "[",print_model (model_traction_race_1),"],",
  "[",print_model (model_traction_specific_race_1),"],",
  "[],",
  "[",print_model (model_traction_race_2),"],",
  "[",print_model (model_traction_specific_race_2),"],\n\t",
  "[*Events*],[],[],[],[],[],\n\t",
  "[#h(1em)ED Visit with Respiratory Complaint],",
  "[",print_model_ph (model_ed_race_1),"],",
  "[",print_model_ph (model_ed_specific_race_1),"],",
  "[],",
  "[",print_model_ph (model_ed_race_2),"],",
  "[",print_model_ph (model_ed_specific_race_2),"],\n\t",
  "[#h(1em)Death from Any Cause],",
  "[",print_model_ph (model_death_race_1),"],",
  "[",print_model_ph (model_death_specific_race_1),"],",
  "[],",
  "[",print_model_ph (model_death_race_2),"],",
  "[",print_model_ph (model_death_specific_race_2),"],\n\t",    
  "table.hline()\n",
  ")",
  sep = ""
)

write_lines (table, "../tables/e-table-21.txt")
