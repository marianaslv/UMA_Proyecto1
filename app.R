library(shiny)
library(bslib)
library(tidyverse)
library(DT)

# Cargar artefactos precalculados generados por el informe Quarto
artifacts <- readRDS("cdss_artifacts.rds")
wide_df         <- artifacts$wide_df
triage_df       <- artifacts$triage_df
X_triage_scaled <- artifacts$X_triage_scaled
rules_df        <- artifacts$rules_df

# Función compartida de escalado conceptual (idéntica al informe Quarto)
scale_single_patient <- function(p) {
  bin_part <- p %>% select(starts_with("RF_"), starts_with("SYM_"), starts_with("LAB_"))
  num_part <- tibble(
    Sex_Female = as.integer(p$Biological_Sex == "F"),
    Sex_Male   = as.integer(p$Biological_Sex == "M"),
    Age_65_Plus = as.integer(!is.na(p$Age_Years) & p$Age_Years >= 65),
    Age_75_Plus = as.integer(!is.na(p$Age_Years) & p$Age_Years >= 75),
    SBP_Hypotension_Lt90   = as.integer(!is.na(p$Systolic_BP_mmHg) & p$Systolic_BP_mmHg < 90),
    SBP_Hypertension_Ge160 = as.integer(!is.na(p$Systolic_BP_mmHg) & p$Systolic_BP_mmHg >= 160),
    HR_Tachycardia_Ge100 = as.integer(!is.na(p$Heart_Rate_bpm) & p$Heart_Rate_bpm >= 100),
    HR_SevereTachy_Ge120 = as.integer(!is.na(p$Heart_Rate_bpm) & p$Heart_Rate_bpm >= 120),
    SpO2_Hypoxemia_Lt92   = as.integer(!is.na(p$SpO2_pct) & p$SpO2_pct < 92),
    SpO2_SevereHypox_Lt88 = as.integer(!is.na(p$SpO2_pct) & p$SpO2_pct < 88),
    Temp_Fever_Ge38 = as.integer(!is.na(p$Temp_C) & p$Temp_C >= 38.0),
    WBC_Leukocytosis_Ge11 = as.integer(!is.na(p$WBC_10e3_uL) & p$WBC_10e3_uL >= 11.0),
    WBC_Severe_Ge18       = as.integer(!is.na(p$WBC_10e3_uL) & p$WBC_10e3_uL >= 18.0),
    Trop_Elevated_Gt40  = as.integer(!is.na(p$Troponin_I_ng_L) & p$Troponin_I_ng_L > 40),
    Trop_Critical_Gt200 = as.integer(!is.na(p$Troponin_I_ng_L) & p$Troponin_I_ng_L > 200),
    Lactate_Elevated_Gt2 = as.integer(!is.na(p$Lactate_mmol_L) & p$Lactate_mmol_L > 2.0),
    Lactate_Shock_Gt4    = as.integer(!is.na(p$Lactate_mmol_L) & p$Lactate_mmol_L > 4.0),
    Creat_Elevated_Gt1_5 = as.integer(!is.na(p$Creatinine_mg_dL) & p$Creatinine_mg_dL > 1.5),
    Creat_Severe_Gt3_0   = as.integer(!is.na(p$Creatinine_mg_dL) & p$Creatinine_mg_dL > 3.0),
    Gluc_Hyperglycemia_Gt250 = as.integer(!is.na(p$Glucose_mg_dL) & p$Glucose_mg_dL > 250),
    Gluc_SevereDKA_Gt400     = as.integer(!is.na(p$Glucose_mg_dL) & p$Glucose_mg_dL > 400)
  )
  bind_cols(num_part, bin_part)
}

all_flag_choices <- c(
  "SYM_Chest_Pain_Oppressive",
  "SYM_Left_Arm_Jaw_Radiation",
  "SYM_Active_GI_Bleeding_Melena",
  "RF_Prior_Peptic_Ulcer_GI_Bleed",
  "SYM_Dyspnea",
  "SYM_Pulmonary_Crackles_Edema",
  "SYM_High_Fever",
  "SYM_Productive_Cough",
  "SYM_Oliguria_Anuria",
  "SYM_Sudden_Hemiparesis",
  "SYM_Kussmaul_Breathing",
  "SYM_Malar_Rash_Arthralgia",
  "LAB_ECG_ST_Elevation",
  "LAB_NTproBNP_Elevated",
  "LAB_D_Dimer_Positive",
  "LAB_Procalcitonin_High",
  "LAB_Ketones_Metabolic_Acidosis",
  "LAB_Hyperkalemia_K_High",
  "LAB_Brain_CT_Ischemic_Sign",
  "LAB_ANA_Anti_dsDNA_Pos"
)

ui <- page_navbar(
  title = "CDSS Urgencias Hospitalarias · Reglas y FCA",
  theme = bs_theme(version = 5, bootswatch = "cosmo", primary = "#0F2C5A"),
  
  nav_panel(
    title = "1. Simulador de Triaje y Recomendador v2",
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        selectInput("triage_case", "Seleccionar Caso de Triaje:",
                    choices = c("Perfil Manual Personalizado", triage_df$Case_ID),
                    selected = "TRIAGE_02"),
        hr(),
        h6("Constantes Vitales y Biomarcadores (En Vivo)"),
        numericInput("age", "Edad (Años):", value = 73, min = 18, max = 105),
        numericInput("sbp", "PAS Sistólica (mmHg):", value = 112, min = 40, max = 250),
        numericInput("hr", "Frecuencia Cardíaca (lpm):", value = 104, min = 30, max = 220),
        numericInput("spo2", "SpO2 (%):", value = 94, min = 50, max = 100),
        numericInput("temp", "Temperatura (°C):", value = 36.5, step = 0.1),
        numericInput("trop", "Troponina I (ng/L, vacío = NA):", value = 185),
        numericInput("lactate", "Lactato (mmol/L, vacío = NA):", value = 1.6, step = 0.1),
        numericInput("creat", "Creatinina (mg/dL):", value = 1.1, step = 0.1),
        numericInput("gluc", "Glucosa (mg/dL):", value = 112),
        hr(),
        checkboxGroupInput(
          "key_flags", "Síntomas, Antecedentes y Pruebas Clave:",
          choices = all_flag_choices
        )
      ),
      
      uiOutput("safety_banner"),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Diagnósticos Recomendados (DX_)"),
          uiOutput("dx_output")
        ),
        card(
          card_header("Acciones Terapéuticas Recomendadas (REC_ v2)"),
          uiOutput("rec_output")
        )
      ),
      card(
        card_header("Atributos Formales Escalados Activos y Reglas Activadas"),
        verbatimTextOutput("active_attrs_text"),
        DTOutput("matched_rules_table")
      )
    )
  ),
  
  nav_panel(
    title = "2. Explorador de Reglas y Conocimiento Clínico",
    card(
      card_header("Filtrar Reglas de Asociación Descubiertas por Consecuente"),
      selectInput("filter_rhs", "Filtrar por Diagnóstico o Tratamiento:",
                  choices = c("Todos", sort(unique(rules_df$RHS_clean)))),
      DTOutput("all_rules_table")
    )
  )
)

server <- function(input, output, session) {
  
  # Actualizar controles laterales al seleccionar un caso TRIAGE_01..15
  observeEvent(input$triage_case, {
    req(input$triage_case != "Perfil Manual Personalizado")
    row <- triage_df %>% filter(Case_ID == input$triage_case)
    updateNumericInput(session, "age", value = row$Age_Years)
    updateNumericInput(session, "sbp", value = row$Systolic_BP_mmHg)
    updateNumericInput(session, "hr", value = row$Heart_Rate_bpm)
    updateNumericInput(session, "spo2", value = row$SpO2_pct)
    updateNumericInput(session, "temp", value = row$Temp_C)
    updateNumericInput(session, "trop", value = row$Troponin_I_ng_L)
    updateNumericInput(session, "lactate", value = row$Lactate_mmol_L)
    updateNumericInput(session, "creat", value = row$Creatinine_mg_dL)
    updateNumericInput(session, "gluc", value = row$Glucose_mg_dL)
    
    active_preset <- all_flag_choices[vapply(all_flag_choices, function(col) {
      val <- row[[col]]
      !is.na(val) && val == 1
    }, logical(1))]
    updateCheckboxGroupInput(session, "key_flags", selected = active_preset)
  })
  
  # Construir perfil actual del paciente preservando tipos de columna
  current_scaled <- reactive({
    base_row <- triage_df[1, ]
    bin_cols <- grep("^(RF_|SYM_|LAB_)", colnames(base_row), value = TRUE)
    base_row[, bin_cols] <- 0L
    
    base_row$Biological_Sex <- if (input$triage_case != "Perfil Manual Personalizado") {
      triage_df %>% filter(Case_ID == input$triage_case) %>% pull(Biological_Sex)
    } else "M"
    
    base_row$Age_Years        <- as.numeric(input$age)
    base_row$Systolic_BP_mmHg <- as.numeric(input$sbp)
    base_row$Heart_Rate_bpm   <- as.numeric(input$hr)
    base_row$SpO2_pct         <- as.numeric(input$spo2)
    base_row$Temp_C           <- as.numeric(input$temp)
    base_row$WBC_10e3_uL      <- if (input$triage_case != "Perfil Manual Personalizado") {
      triage_df %>% filter(Case_ID == input$triage_case) %>% pull(WBC_10e3_uL)
    } else 9.0
    base_row$Troponin_I_ng_L  <- as.numeric(input$trop)
    base_row$Lactate_mmol_L   <- as.numeric(input$lactate)
    base_row$Creatinine_mg_dL <- as.numeric(input$creat)
    base_row$Glucose_mg_dL    <- as.numeric(input$gluc)
    
    if (input$triage_case != "Perfil Manual Personalizado") {
      preset_row <- triage_df %>% filter(Case_ID == input$triage_case)
      other_bin_cols <- setdiff(bin_cols, all_flag_choices)
      base_row[, other_bin_cols] <- preset_row[, other_bin_cols]
    }
    
    for (fl in input$key_flags) {
      if (fl %in% colnames(base_row)) base_row[[fl]] <- 1L
    }
    
    scale_single_patient(base_row)
  })
  
  inference_res <- reactive({
    sc <- current_scaled()
    active_items <- names(sc)[which(as.numeric(sc[1, ]) == 1)]
    
    # Comprobación de anomalía de datos
    sys_count <- sum(c(
      any(c("LAB_ECG_ST_Elevation", "SYM_Chest_Pain_Oppressive") %in% active_items),
      any(c("LAB_Brain_CT_Ischemic_Sign", "SYM_Sudden_Hemiparesis") %in% active_items),
      any(c("LAB_Ketones_Metabolic_Acidosis", "SYM_Kussmaul_Breathing") %in% active_items),
      any(c("LAB_ANA_Anti_dsDNA_Pos", "SYM_Malar_Rash_Arthralgia") %in% active_items),
      ("SYM_Expiratory_Wheezing" %in% active_items)
    ))
    vitals_ok <- (!is.na(input$hr) && input$hr < 100) && (!is.na(input$spo2) && input$spo2 >= 95)
    
    if (sys_count >= 3 && vitals_ok) {
      return(list(
        active_items = active_items,
        quarantine = TRUE,
        alerts = "CUARENTENA POR ANOMALÍA CRÍTICA: Marcadores multisistémicos implausibles con constantes normales. Verificar historia clínica.",
        dxs = "REGISTRO EN CUARENTENA",
        recs = "Detener protocolo automático; revisión clínica manual obligatoria",
        matched = tibble()
      ))
    }
    
    # Emparejar reglas cuyos antecedentes estén activos
    lhs_tokens <- str_split(rules_df$LHS_clean, ",\\s*")
    keep <- vapply(lhs_tokens, function(toks) all(toks %in% active_items), logical(1))
    matched <- rules_df[keep, ] %>% arrange(desc(confidence), desc(lift))
    
    dxs  <- unique(matched$RHS_clean[str_starts(matched$RHS_clean, "DX_")])
    recs <- unique(matched$RHS_clean[str_starts(matched$RHS_clean, "REC_")])
    
    # Respaldo pre-analítico si los biomarcadores son NA
    if (length(dxs) == 0 && "SYM_High_Fever" %in% active_items && "SYM_Productive_Cough" %in% active_items) {
      dxs  <- "DX_Bacterial_Pneumonia (Respaldo Clínico Pre-Analítico)"
      recs <- "REC_IV_Broad_Spectrum_Antibiotics"
    }
    
    alerts <- character(0)
    if ("SYM_Active_GI_Bleeding_Melena" %in% active_items || "LAB_Severe_Thrombocytopenia" %in% active_items) {
      blocked <- intersect(recs, c("REC_Dual_Antiplatelet_Heparin", "REC_CT_Angiogram_Anticoagulation", "REC_Stroke_Unit_IV_Thrombolysis"))
      if (length(blocked) > 0) {
        recs <- union(setdiff(recs, blocked), "REC_Avoid_Anticoagulation_IVC_Filter_Endoscopy")
        alerts <- c(alerts, paste("CONTRAINDICACIÓN HEMORRÁGICA: Bloqueado", paste(blocked, collapse = ", ")))
      }
    }
    if (any(c("SYM_Pulmonary_Crackles_Edema", "LAB_NTproBNP_Elevated") %in% active_items) &&
        "REC_ICU_Norepinephrine_Fluids" %in% recs) {
      recs <- union(setdiff(recs, "REC_ICU_Norepinephrine_Fluids"), "REC_Restrict_Fluids_Early_Vasopressors")
      alerts <- c(alerts, "ALERTA EDEMA PULMONAR: Cambio a protocolo restrictivo de fluidos y vasopresores")
    }
    
    list(
      active_items = active_items,
      quarantine = FALSE,
      alerts = alerts,
      dxs = if (length(dxs) == 0) "Ningún diagnóstico supera el umbral" else dxs,
      recs = if (length(recs) == 0) "Monitorización estándar en triaje" else recs,
      matched = matched %>%
        mutate(across(c(support, confidence, lift, kulczynski), ~ round(., 3))) %>%
        select(LHS, RHS_clean, support, confidence, lift, kulczynski)
    )
  })
  
  output$safety_banner <- renderUI({
    res <- inference_res()
    if (res$quarantine || length(res$alerts) > 0) {
      div(class = "alert alert-danger fw-bold", paste(res$alerts, collapse = " | "))
    } else {
      div(class = "alert alert-success", "Verificación de Seguridad Superada: Sin contraindicaciones farmacológicas ni anomalías de registro.")
    }
  })
  
  output$dx_output <- renderUI({
    tags$ul(lapply(inference_res()$dxs, tags$li))
  })
  
  output$rec_output <- renderUI({
    tags$ul(lapply(inference_res()$recs, tags$li))
  })
  
  output$active_attrs_text <- renderText({
    paste("Atributos Formales Activos:", paste(inference_res()$active_items, collapse = ", "))
  })
  
  output$matched_rules_table <- renderDT({
    datatable(inference_res()$matched, options = list(pageLength = 6, scrollX = TRUE))
  })
  
  output$all_rules_table <- renderDT({
    df <- rules_df %>%
      mutate(across(c(support, confidence, lift, kulczynski), ~ round(., 3))) %>%
      select(LHS, RHS_clean, support, confidence, lift, kulczynski)
    if (input$filter_rhs != "Todos") {
      df <- df %>% filter(RHS_clean == input$filter_rhs)
    }
    datatable(df %>% arrange(desc(lift)), options = list(pageLength = 12, scrollX = TRUE))
  })
}

shinyApp(ui, server)