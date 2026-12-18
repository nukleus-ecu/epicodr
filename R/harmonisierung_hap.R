# Project: Laboratory value harmonization NAPKON data HAP and SUEP cohort
# Description:Harmonisation of all laboratory values from the HAP cohort to the specified SI units.
# authors:Katharina Wendt

############################################################

############################################################
# 1. Setup
##########################################################

# load packages
library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(readxl)

#Functions-Harmonise laboratory data from the HAP cohort
harmonise_laboratory_data_hap <- function(
  data,
  data_dictionary_path,
  si_unit_override = NULL
) {
  
  unit <- filter_units_hap(data_dictionary_path)
  
  labvalue <- add_si_unit_hap(
    einheiten = unit,
    si_unit_override = si_unit_override
  )
  
  conversion <- add_factor_formula_hap(labvalue)
  
  data_harmonised <- create_harmonised_dataset_hap(
  data = data,
  unit_table = conversion
  )
  
  
  return(data_harmonised)
}


#Step 1: Find all laboratory values and unit codes in dataset
filter_variable_names_hap <- function(data) {
  
  # select tables with laboratory values
  tables <- data[c("cc01", "cc02", "blut")]
  
  # select coloumns with laboratory values 
  relevante_tabelle <- lapply(names(tables), function(tab_name) {
    
    df <- tables[[tab_name]]
    
    # remove specific columns (variables with the same suffix)
    df <- df %>%
      dplyr::select(
        -dplyr::any_of(c(
          "labcc_0011",
          "labcc_0012",
          "lab_0011",
          "lab_0012",
          "lab_0091",
          "lab_0181",
          "lab_0241"
        ))
      )
    
    # keep columns with suffix 1 (laboratory value) or 2 (value unit)
    relevante_spalten <- names(df)[
      stringr::str_detect(names(df), "[12]$")
    ]
    
    data.frame(
      Tabelle = tab_name,
      Spaltenname = relevante_spalten,
      stringsAsFactors = FALSE
    )
  #create a table with all detectet columns ( values and values units)  
  }) %>%
    dplyr::bind_rows()
  
  return(relevante_tabelle)
}


#Step 2: Filter unit for unit codes
filter_units_hap <- function(data_dictionary_path) {
  
  sheets <- c("_cc01", "_cc02", "_blut")
  
  meta <- lapply(sheets, function(sheet_name) {
    
    readxl::read_excel(
      data_dictionary_path,
      sheet = sheet_name,
      skip = 2
    ) %>%
      dplyr::mutate(
        Tabelle = sheet_name
      )
    
  }) %>%
    dplyr::bind_rows()
  
  
  einheiten <- meta %>%
    dplyr::filter(
      stringr::str_detect(Variablenname, "2$")
    ) %>%
    
    dplyr::mutate(
      
      Variablenname = stringr::str_replace(
        Variablenname,
        "2$",
        "1"
      )
    ) %>%
    
    
    tidyr::separate_rows(
      Werte,
      sep = ",\\s*"
    ) %>%
    
 
    tidyr::extract(
      Werte,
      into = c("Code", "Einheit"),
      regex = "(-?\\d+)\\s*=\\s*(.*)"
    ) %>%
    
    dplyr::mutate(
      Code = as.numeric(Code),
      
    
      Einheit = stringr::str_trim(Einheit),
      #clean Unit-column (more than one unit per column)
      # remove [] 
      Einheit = stringr::str_remove_all(
        Einheit,
        "\\[|\\]"
      ),
      
      # remove all after " o." 
      Einheit = stringr::str_remove(
        Einheit,
        "\\s*o\\..*$"
      ),
      
      # remove all after "=" e
      Einheit = stringr::str_remove(
        Einheit,
        "=.*$"
      ),
      
      
      Einheit = stringr::str_trim(Einheit)
    ) %>%
    
    dplyr::select(
      Tabelle,
      Variablenname,
      Code,
      Einheit
    )
  
  
  return(einheiten)
}

#Step 3 Define target unit (SI- Unit)
add_si_unit_hap<-  function(
    einheiten,
    si_unit_override = NULL) {
  

  #create overview table with SI-Unit and molar mass for laboratory values
  si_table <- tibble::tribble(
    ~Name, ~Englisch, ~SI_Einheit, ~Stoffmenge, ~HAP, ~SUEP, ~Datensatz,
    
    "Haptoglobin", "Haptoglobin", "g/L", 86000, "labcc_0031", "hapto", "cc01",
    "ALT", "Glutamate-Pyruvate Transaminase", "U/L", 54000, "labcc_0041", "gec_alt", "cc01",
    "AST", "Glutamate-oxaloacetate transaminase", "U/L", 46500, "labcc_0051", "gec_ast", "cc01",
    "Bilirubin-total", "Total bilirubin", "umol/L", 584.66, "labcc_0061", "gec_bilitotal", "cc01",
    "AP", "Alkaline phosphatase", "U/L", 160000, "labcc_0071", "ap", "cc01",
    "gGT", "Gamma-glutamyltransferase", "U/L", 70000, "labcc_0081", "gec_ygt", "cc01",
    "Glukose", "Glucose", "mmol/L", 180.16, "labcc_0091", "glc", "cc01",
    "HBA1c", "Glycated haemoglobin (HbA1c)", "mmol/mol", 64.5, "labcc_0101", "bc_hba1c", "cc01",
    "HBA1c", "Glycated haemoglobin (HbA1c)", "mmol/mol", NA, "labcc_0111", NA, "cc01",
    "Laktat", "Lactate", "mmol/L", 90.08, "labcc_0121", "gec_lactate", "cc01",
    "Kreatinin", "Creatinine", "mmol/L", 113.2, "labcc_0131", "gec_crea", "cc01",
    "Harnstoff", "Urea", "mmol/L", 60.06, "labcc_0141", "urea", "cc01",
    "Natrium", "Sodium", "mmol/L", 22.99, "labcc_0151", "elytes_na", "cc01",
    "Kalium", "Potassium", "mmol/L", 39.1, "labcc_0161", "elytes_k", "cc01",
    "Osmolalität", "Osmolality", NA, NA, "labcc_0171", NA, "cc01",
    "Phosphat", "Phosphate", "mmol/L", 94.97, "labcc_0181", "elytes_phosph", "cc01",
    "GFR", "Estimated glomerular filtration rate", "mL/min", NA, "labcc_0191", "gfr", "cc01",
    
    "Magnesium", "Magnesium", "mmol/L", 24.31, "labcc_0191", NA, "cc02",
    "Calcium", "Calcium", "mmol/L", 40.08, "labcc_0201", "elytes_caion", "cc02",
    "Procalcitonin", "Procalcitonin", "ug/L", 13000, "labcc_0211", "gec_pct", "cc02",
    "CRP", "C-reactive protein", "mg/L", 115000, "labcc_0221", "gec_crp", "cc02",
    "Creatinkinase", "Creatine kinase", "U/L", 82000, "labcc_0231", "ck", "cc02",
    "CK-MB", "CK-MB", "U/L", 84000, "labcc_0241", "ckmb", "cc02",
    "NT-ProBNP", "NT-ProBNP", "ng/L", 8500, "labcc_0251", "gec_ntprobnp", "cc02",
    "Copeptin", "Copeptin", NA, 5100, "labcc_0261", NA, "cc02",
    "Troponin", "High-sensitivity troponin ", "ng/L", 37000, "labcc_0271", NA, "cc02",
    "Ferritin", "Ferritin", "ug/L", 450000, "labcc_0281", "gec_ferritin", "cc02",
    "ACE", "ACE", NA, 170000, "labcc_0291", NA, "cc02",
    "Cholesterol", "Cholesterol", "mmol/L", 386.65, "labcc_0301", "choltotal", "cc02",
    "HDL", "HDL Cholesterol", "mmol/L", 386.65, "labcc_0311", "hdl", "cc02",
    "LDL", "LDL Cholesterol", "mmol/L", 386.65, "labcc_0321", "ldl", "cc02",
    "Triglyceride", "Triglycerides", "mmol/L", 885.46, "labcc_0331", "triglyc", "cc02",
    
    "Natrium im Spontanurin", "Sodium in a spontaneous urine sample", NA, 22.99, "labcc_0341", NA, "cc02",
    "Albumin im Spontanurin", "Albumin in a spot urine sample", NA, 66500, "labcc_0351", NA, "cc02",
    "Transferrin", "Transferrin", NA, 79500, "labcc_0361", NA, "cc02",
    "LDH", "Lactate dehydrogenase", "U/L", 140000, "labcc_0371", "gec_ldh", "cc02",
    "Albumin", "Albumin", "g/L", 66500, "labcc_0381", "gec_albumin", "cc02",
    "Aldosteron", "Aldosterone", "ng/L", 360.45, "labcc_0391", NA, "cc02",
    "Renin", "Renin", NA, 37000, "labcc_0401", NA, "cc02",
    "Amylase", "Amylase", "U/L", 55000, "labcc_0411", NA, "cc02",
    "Lipase", "Lipase", "U/L", 50000, "labcc_0421", "lipase", "cc02",
    "Neuronenspezifische Enolase", "Neuron-specific enolase", "ug/L", 78000, "labcc_0431", NA, "cc02",
    
    "Hämoglobin", "Haemoglobin concentration", "g/dL", 64500, "lab_0021", "gec_bc_hb", "blut",
    "freies Hämoglobin", "Free haemoglobin", "g/dL", 64500, "lab_0031", NA, "blut",
    "Hämatokrit", "Haematocrit percentage", "%", NA, "lab_0041", "bc_hct", "blut",
    "Leukozyten", "White blood cell (leukocyte) count", "10^9/L", NA, "lab_0051", "gec_bc_wbc", "blut",
    "Lymphozyten", "Lymphocyte count", "10^9/L", NA, "lab_0061", "gec_bc_lymphoc", "blut",
    "Monozyten", "Monocyten count", "10^9/L", NA, NA, "bc_monoc", "blut",
    "Neutrophile", "Neutrophil count", "10^9/L", NA, "lab_0071", "gec_bc_neutroph", "blut",
    "Thrombozyten", "Platelet count", "10^9/L", NA, "lab_0081", "gec_bc_platelet", "blut",
    "Aktivierte partielle Thromboplastinzeit", "Activated partial thromboplastin time", "s", NA, "lab_0101", "gec_coag_aptt", "blut",
    "Quick", "Prothrombin time", "s", NA, "lab_0111", "tct", "blut",
    "INR", "INR", NA, NA, "lab_0121", NA, "blut",
    "D-Dimere", "D-Dimer", "mg/L", NA, "lab_0131", "gec_coag_ddimer", "blut",
    "Fibrinogen", "Fibrinogen", "g/L", 340000, "lab_0141", "gec_coag_fibrinog", "blut",
    "AT3", "AT3", "%", 58000, "lab_0151", NA, "blut",
    "Protein C", "Protein-C", NA, 62000, "lab_0161", NA, "blut",
    "Protein S", "Protein-S", NA, 75000, "lab_0171", NA, "blut",
    "CD4+T-Zellen", "CD4-Tcells", "/uL", NA, "lab_0191", "cd4", "blut",
    "CD8+T-Zellen", "CD8-Tcells", "/uL", NA, "lab_0201", "cd8", "blut",
    "CD169/Siglec-1", "CD169/Siglec-1", "/uL", NA, "lab_0211", NA, "blut",
    "IL-6", "Interleukin-6", "ng/L", 21000, "lab_0221", "gec_il6", "blut",
    "IL-8", "Interleukin-8", "ng/L", 8400, "lab_0231", NA, "blut",
    "TSH", "Thyroid-stimulating hormone", "mIU/L", 28000, "lab_0251", "tsh", "blut",
    "fT4", "fT4", "ng/L", 776.87, "lab_0261", NA, "blut",
    "Cortisol", "Cortisol", "nmol/L", 362.46, "lab_0271", "cortisol", "blut",
    
    "Bilirubin direkt", "Bilirubin direct", "umol/L", 584.66, NA, "bilidir", NA,
    "Folsäure", "Folic acid", "nmol/L", 441.4, NA, "folicacid", NA,
    "Glucose Minimum", "Glucose Minimum", "mmol/L", 180.16, NA, "glcmin", NA,
    "Glucose Maximum", "Glucose Maximum", "mmol/L", 180.16, NA, "glcmax", NA,
    "Harnsäure", "Uric acid", "umol/L", 168.11, NA, "uricacid", NA,
    "Cholinesterase", "Cholinesterase", "U/L", 340000, NA, "che", NA,
    "Glutamatdehydrogenase", "Glutamate dehydrogenase", "U/L", 56000, NA, "gldh", NA,
    "Gesamteiweiß", "Total protein", "g/L", NA, NA, "protein", NA,
    "Immunglobulin G", "Immunoglobulin G", "g/L", 150000, NA, "igg", NA,
    "Soluble interleukin-2 receptor", "Soluble interleukin-2 receptor", "U/mL", 60000, NA, "sil2r", NA,
    "Troponin T hs", "High-sensitivity troponin T", "ng/L", 37000, NA, "gec_tropt", NA,
    "Troponin I hs", "High-sensitivity troponin I", "ng/L", 24000, NA, "gec_tropi", NA,
    "Anti-Xa-Aktivität", "Anti-Xa activity", "IU/mL", NA, NA, "coag_antixa", NA,
    "CD19/CD20 Zellzahl", "CD19/CD20", "/uL", NA, NA, "cd19cd20", NA,
    "Eosinophile", "Eosinophil count", "10^9/L", NA, NA, "bc_eoph", NA,
    "MCH", "Mean corpuscular hemoglobin", "pg", NA, NA, "bc_mch", NA,
    "MCHC", "Mean corpuscular hemoglobin concentration", "g/L", NA, NA, "bc_mchc", NA,
    "MCV", "Mean corpuscular volume", "fL", NA, NA, "bc_mcv", NA,
    "Retikulozyten", "Reticulocyte count", "10^9/L", NA, NA, "bc_retic", NA,
    "25-Hydroxyvitamin D", "25-Hydroxyvitamin D", "ug/L", 400.64, NA, "vitd25oh", NA,
    "Homocystein", "Homocysteine", "mg/L", 135.17, NA, "homocys", NA,
    "Löslicher Transferrin Rezeptor", "Soluble transferrin receptor", "mg/L", 85000, NA, "stransfr", NA,
    "Transferrin-Sättigung", "Transferrin saturation", "%", NA, NA, "transfs", NA,
    "Vitamin B12", "Vitamin B12", "ng/L", 1355.38, NA, "vitb12", NA,
    "Anti-Müller-Hormon", "Anti-Müllerian hormone", "ng/mL", 140000, NA, "amh", NA,
    "Follikelstimulierendes Hormon", "Follicle-stimulating hormone", "U/L", 30000, NA, "fsh", NA,
    "C-Peptid", "C-peptide", "ug/L", 3020, NA, "cpeptid", NA,
    "Insulin (nüchtern)", "Insulin", "mU/L", 5808, NA, "insulin", NA,
    "Gesamt-IgE", "Immunoglobulin E", "IU/mL", 188000, NA, "igetotal", NA,
    "Tryptase", "Tryptase", "ug/L", 33000, NA, "trypt", NA,
    
    "Standard-Bicarbonat", "Standard bicarbonate", "mmol/L", 61.02, NA, "bga_hco3", NA,
    "pO2", "pO2", "kPa", NA, NA, "gec_bga_po2", NA,
    "pCO2", "pCO2", "kPa", NA, NA, "gec_bga_pco2", NA,
    "Base Excess", "Base Excess", "mmol/L", NA, NA, "bga_be", NA,
    "PEEP", "Positive end-expiratory pressure", "cmH2O", NA, NA, "oxy_peep", NA,
    "Ptief", "Minimum airway pressure", "cmH2O", NA, NA, "oxy_plow", NA,
    "Pinsp", "Inspiratory pressure", "cmH2O", NA, NA, "oxy_pinsp", NA,
    "Phoch", "Maximum airway pressure", "cmH2O", NA, NA, "oxy_phigh", NA,
    "Pplateau", "Plateau pressure", "cmH2O", NA, NA, "oxy_pplat", NA,
    "Pmax", "Maximum airway pressure", "cmH2O", NA, NA, "oxy_pmax", NA,
    "Endtidales CO2", "End-tidal CO2", "kPa", NA, NA, "oxy_etco2", NA
  )
  
  
 # Optional: own SI_Unit
  if (!is.null(si_unit_override)) {
    
    
    erforderliche_spalten <- c(
      "HAP",
      "neue_SI_Einheit"
    )
    
    fehlende_spalten <- setdiff(
      erforderliche_spalten,
      names(si_unit_override)
    )
    
    if (length(fehlende_spalten) > 0) {
      stop(
        "In si_unit_override fehlen folgende Spalten: ",
        paste(fehlende_spalten, collapse = ", ")
      )
    }
    
    
    doppelte_hap <- si_unit_override$HAP[
      duplicated(si_unit_override$HAP)
    ]
    
    if (length(doppelte_hap) > 0) {
      stop(
        "Folgende HAP-Werte kommen in si_unit_override mehrfach vor: ",
        paste(unique(doppelte_hap), collapse = ", ")
      )
    }
    
    
    si_table <- si_table %>%
      dplyr::left_join(
        si_unit_override %>%
          dplyr::select(
            HAP,
            neue_SI_Einheit
          ),
        by = "HAP"
      ) %>%
      dplyr::mutate(
        SI_Einheit = dplyr::coalesce(
          neue_SI_Einheit,
          SI_Einheit
        )
      ) %>%
      dplyr::select(
        -neue_SI_Einheit
      )
  }
  
  
  #combine SI-unit and molar mass with datatable
  
  si_table <- si_table %>%
    dplyr::rename(
      Variablenname = HAP
    ) %>%
    dplyr::select(
      Variablenname,
      SI_Einheit,
      Stoffmenge
    ) %>%
    dplyr::filter(
      !is.na(Variablenname),
      Variablenname != ""
    )
  
  laborwerte <- einheiten %>%
    dplyr::left_join(
      si_table,
      by = "Variablenname",
      relationship = "many-to-many"
    )
  
  return(laborwerte)
}

#Step 4: Add conversion formula

add_factor_formula_hap <- function(laborwerte) {
  

  conversion_matrix <-  tibble::tribble(
     ~Einheit,~SI_Einheit,~Faktor,
"mmol/L","mmol/L",1,
"µmol/L","µmol/L",1,
"nmol/L","nmol/L",1,
"pmol/L","pmol/L",1,
"g/L","g/L",1,
"mg/L","mg/L",1,
"µg/L","µg/L",1,
"ng/L","ng/L",1,
"µkat/L","µkat/L",1,
"%","%",1,
"mU/L","mU/L",1,
"mIU/L","mIU/L",1,
"IU/ml","IU/ml",1,
"U/ml","U/ml",1,
"U/L","U/L",1,
"fl","fl",1,
"s","s",1,
"ml/min","ml/min",1,
"mm/h","mm/h",1,
"cmH2O","cmH2O",1,
"kPA","kPA",1,
"/µl","/µl",1,
"10^9/L","10^9/L",1,
"Verhältnis","%",1,
"L/L","L/L",1,
"pg","pg",1,
"pg/ml","pg/ml",1,
"mol/L","mmol/L",1000,
"mmol/L","µmol/L",1000,
"µmol/L","mmol/L",0.001,
"nmol/L","µmol/L",0.001,
"nmol/L","mmol/L",1e-06,
"mmol/L","nmol/L",1e+06,
"nmol/mL","µmol/L",1,
"nmol/mL","nmol/L",1000,
"nmol/mL","mmol/L",0.001,
"mg/L","g/L",0.001,
"µg/L","g/L",1e-06,
"ng/L","g/L",1e-09,
"mg/dL","g/L",0.01,
"ng/mL","g/L",1e-06,
"ng/dL","g/L",1e-08,
"mg/mL","g/L",1,
"g/dL","g/L",10,
"µg/mL","mg/L",1,
"ng/mL","µg/L",1,
"mg/L","µg/L",1000,
"mg/dL","mg/L",10,
"g/L","mg/L",1000,
"µg/L","mg/L",0.001,
"ng/mL","mg/L",0.001,
"d/L","g/L",1,
"µg/dL","µg/L",10,
"ng/dL","ng/L",10,
"pg/dL","ng/L",0.01,
"pg/L","ng/L",0.001,
"µg/L","ng/L",1000,
"pg/mL","ng/L",1,
"µg/L","ng/mL",1,
"mg/L","ng/mL",1000,
"ng/L","ng/mL",0.001,
"ng/dL","ng/mL",0.01,
"ng/mL","ng/L",1000,
"ng/L","pg/mL",1,
"nkat/L","U/L",0.06,
"µkat/L","U/L",60,
"kU/L","U/L",1000,
"U/L","µkat/L",0.01667,
"nkat/L","µkat/L",0.001,
"U/mL","IU/mL",1,
"%","U/ml",0.01,
"%","L/L",0.01,
"mg/dL","mmol/L",10,
"mg/L","mmol/L",1,
"g/L","mmol/L",1000,
"µg/L","nmol/L",1000,
"ng/L","pmol/L",1000,
"mg/dL","µmol/L",10000,
"mg/L","µmol/L",1000,
"µg/dL","nmol/L",10000,
"pg/L","pmol/L",1000,
"ng/mL","pmol/L",1000,
"ng/mL","nmol/L",1000,
"pmol/L","ng/L",1000,
"nmol/L","ng/mL",1000,
"nmol/L","mg/L",1e-06,
"nmol/mL","g/L",1e-06,
"pmol/L","µg/L",1e-06,
"nmol/L","µg/L",0.001,
"nmol/L","g/L",1e-09,
"pmol/L","g/L",1e-12,
"µmol/L","g/L",1e-06,
"mmol/L","g/L",0.001,
"fmol","pg",0.001,
"1/pl","10^9/L",1000,
"Tpt/l","10^9/L",1000,
"Gpt/l","10^9/L",1,
"10E9/l","10^9/L",1,
"10E3/µ","10^9/L",1,
"/nl","/µl",1000,
"x10^3/µl","/µl",1000,
"Ts/µl","/µl",1000,
"x1E9/l","/µl",1000,
"Gpt/l","/µl",1000,
"/nl","10^9/L",1,
"x10^3/µl","10^9/L",1,
"x1E9/l","10^9/L",1,
"/µl","10^9/L",0.001,
"Ts/µl","10^9/L",1,
"K/µl","10^9/L",1,
"mmHg","kPA",0.133322,
"mbar","cmH2O",1.01972,
"mmHg","cmH2O",1.35951
    
)
  # preprocessing unit, matching spellings
  unit_table <- laborwerte %>%
    dplyr::mutate(
      
      Einheit_match = Einheit %>%
        stringr::str_to_lower() %>%
        stringr::str_remove("^\\[|\\]$") %>%
        stringr::str_split(" o\\.|oder|/o\\.") %>%
        purrr::map_chr(~ .x[1]) %>%
        stringr::str_trim(),
      
      SI_match = `SI_Einheit` %>%
        stringr::str_to_lower() %>%
        stringr::str_trim()
    )
  
  
  #  preprocessing unit, matching spellings
  conversion_matrix <- conversion_matrix %>%
    dplyr::mutate(
      Einheit_match = stringr::str_to_lower(Einheit),
      SI_match = stringr::str_to_lower(SI_Einheit)
    )
  
  
  # add conversion factor
  unit_table <- unit_table %>%
    dplyr::left_join(
      conversion_matrix %>%
        dplyr::select(
          Einheit_match,
          SI_match,
          Faktor
        ),
      by = c(
        "Einheit_match",
        "SI_match"
      )
    ) %>%
    dplyr::select(
      -Einheit_match,
      -SI_match
    )
  
  
  #define conversion formula for molare mass
  unit_table <- unit_table %>%
    dplyr::mutate(
      
      Typ_von = dplyr::case_when(
        stringr::str_detect(Einheit, "mol") ~ "Stoffmenge",
        stringr::str_detect(Einheit, "g") ~ "Masse",
        TRUE ~ "Sonstiges"
      ),
      
      Typ_nach = dplyr::case_when(
        stringr::str_detect(SI_Einheit, "mol") ~ "Stoffmenge",
        stringr::str_detect(SI_Einheit, "g") ~ "Masse",
        TRUE ~ "Sonstiges"
      ),
      
      Formel = dplyr::case_when(
        Typ_von == "Stoffmenge" &
          Typ_nach == "Masse" ~
          "Faktor * Stoffmenge",
        
        Typ_von == "Masse" &
          Typ_nach == "Stoffmenge" ~
          "Faktor / Stoffmenge",
        
        TRUE ~
          "Faktor"
      )
    ) %>%
    dplyr::select(
      -Typ_von,
      -Typ_nach
    )
  
  
  return(unit_table)
  
} 


#Step 5: Laboratory conversion
create_harmonised_dataset_hap <- function(data,unit_table) {

  
#Define relevant table
 
  cc01 <- data$cc01
  cc02 <- data$cc02
 blood <- data$blut
  
  
  #  change decimal separator
  
  
  cc01 <- cc01 %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.character),
        ~ gsub(",", ".", .x)
      )
    )
  
 cc02 <- cc02 %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.character),
        ~ gsub(",", ".", .x)
      )
    )
  
 blood <- blood %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.character),
        ~ gsub(",", ".", .x)
      )
    )
  
  
  
  #  keep relevant timepoints

  
  relevante_zeitpunkte <- c(
    "Screening / V1",
    "Discharge",
    "Follow-Up M3",
    "Follow-Up M12"
  )
  
 cc01 <- cc01 %>%
    dplyr::filter(
      mnpvislabel %in% relevante_zeitpunkte
    )
  
  cc02 <- cc02 %>%
    dplyr::filter(
      mnpvislabel %in% relevante_zeitpunkte
    )
  
  blood <- blood %>%
    dplyr::filter(
      mnpvislabel %in% relevante_zeitpunkte
    )
  
  
  
  #  Determining laboratory values from a conversion table

  
  laborwerte <- unique(
    unit_table$Variablenname
  )
  
  
  # 
  spalten_behalten <- c(
    rbind(
      laborwerte,
      paste0(laborwerte, "2$")
    )
  )
  
  
 
  #  Keep only the relevant columns from the three tables

  
  cco1_gefiltert <- cc01 %>%
    dplyr::select(
      export_psn,
      mnpvislabel,
      dplyr::any_of(spalten_behalten)
    )
  
  cco2_gefiltert <- cc02 %>%
    dplyr::select(
      export_psn,
      mnpvislabel,
      dplyr::any_of(spalten_behalten)
    )
  
  blood_gefiltert <- blood %>%
    dplyr::select(
      export_psn,
      mnpvislabel,
      dplyr::any_of(spalten_behalten)
    )
  
  
  
  # Merging tables

  
  lab_hap_gesamt <- cco1_gefiltert %>%
    dplyr::full_join(
      cco2_gefiltert,
      by = c(
        "export_psn",
        "mnpvislabel"
      )
   
    ) %>%
    dplyr::full_join(
      blood_gefiltert,
      by = c(
        "export_psn",
        "mnpvislabel"
      )
    )
  
  
 
  #  Clean up the formula
  
  
  Konvertierungstabelle <- unit_table %>%
    dplyr::mutate(
      Formel = trimws(Formel)
    )
  
  
  
  #  Copy dataset

  
  Lab_hap_gesamt_konvertiert <- lab_hap_gesamt
  
  
  
  # conversion
  
  
  for (laborwert in laborwerte) {
    
    wert_spalte <- laborwert
    einheit_spalte <- paste0(laborwert, "2$")
    
    # Check whether both columns are present
    if (
      wert_spalte %in% names(Lab_hap_gesamt_konvertiert) &&
      einheit_spalte %in% names(Lab_hap_gesamt_konvertiert)
    ) {
      
      for (i in seq_len(nrow(Lab_hap_gesamt_konvertiert))) {
        
        #unitcode
        code <- as.character(
          Lab_hap_gesamt_konvertiert[[einheit_spalte]][i]
        )
        
        # Find a suitable rule
        regel <- Konvertierungstabelle %>%
          dplyr::filter(
            Variablenname == laborwert,
            as.character(Code) == code
          )
        
        # Only if there is a suitable rule
        if (nrow(regel) > 0) {
          
          # laboratory value
          wert <- suppressWarnings(
            as.numeric(
              gsub(
                ",",
                ".",
                as.character(
                  Lab_hap_gesamt_konvertiert[[wert_spalte]][i]
                )
              )
            )
          )
          
          # factor
          faktor <- suppressWarnings(
            as.numeric(
              as.character(regel$Faktor[1])
            )
          )
          
          # molare mass
          stoffmenge <- suppressWarnings(
            as.numeric(
              as.character(regel$Stoffmenge[1])
            )
          )
          
          #formula
          formel <- trimws(
            as.character(regel$Formel[1])
          )
          
          # Convert only if the value and factor are present
          if (!is.na(wert) && !is.na(faktor)) {
            
            if (formel == "Faktor") {
              
              neuer_wert <- wert * faktor
              
            } else if (formel == "Faktor / Stoffmenge") {
              
              if (!is.na(stoffmenge) && stoffmenge != 0) {
                
                neuer_wert <- wert * faktor / stoffmenge
                
              } else {
                
                neuer_wert <- wert
              }
              
            } else if (formel == "Faktor * Stoffmenge") {
              
              if (!is.na(stoffmenge)) {
                
                neuer_wert <- wert * faktor * stoffmenge
                
              } else {
                
                neuer_wert <- wert
              }
              
            } else {
              
              neuer_wert <- wert
            }
            
            # Write back the converted value
            Lab_hap_gesamt_konvertiert[[wert_spalte]][i] <- neuer_wert
          }
        }
      }
    }
  }
  
  
  
  
  
  
 
  # Return the result
  
  
  return(
    Lab_hap_gesamt_konvertiert
  )
}

