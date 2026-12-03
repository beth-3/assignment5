#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
library(DT)
library(table1)
library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(tidyverse)
library(plotly)
library(survival)

# Define server logic required to draw a histogram
data_dig <- read.csv("DIG-1.csv")

data_dig$SEX <- factor(data_dig$SEX, levels = c(1,2), labels = c("Male", "Female"))
data_dig$RACE <- factor(data_dig$RACE, levels = c(1,2), labels = c("White", "Nonwhite"))
data_dig$TRTMT <- factor(data_dig$TRTMT, levels = c(0,1), labels = c("Placebo", "Digoxin"))
data_dig$ANGINA <- factor(data_dig$ANGINA, levels = c(0,1), labels = c("No", "Yes"))
data_dig$PREVMI <- factor(data_dig$PREVMI, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DIABETES <- factor(data_dig$DIABETES, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$HYPERTEN <- factor(data_dig$HYPERTEN, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DIGUSE <- factor(data_dig$DIGUSE, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DIURETK <- factor(data_dig$DIURETK, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DIURET <- factor(data_dig$DIURET, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$KSUPP <- factor(data_dig$KSUPP, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$ACEINHIB <- factor(data_dig$ACEINHIB, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$NITRATES <- factor(data_dig$NITRATES, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$HYDRAL <-factor(data_dig$HYDRAL, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$VASOD <- factor(data_dig$VASOD, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DEATH <- factor(data_dig$DEATH, levels = c(0,1 ), labels = c("Alive", "Death"))
data_dig$CVD <- factor(data_dig$CVD, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$WHF <- factor(data_dig$WHF, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DIG <- factor(data_dig$DIG, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$MI <- factor(data_dig$MI, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$UANG <- factor(data_dig$UANG, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$STRK <- factor(data_dig$STRK, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$SVA <- factor(data_dig$SVA, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$VENA <- factor(data_dig$VENA, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$CREV <- factor(data_dig$CREV, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$OCVD <- factor(data_dig$OCVD, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$RINF <- factor(data_dig$RINF, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$OTH <- factor(data_dig$OTH, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$HOSP <- factor(data_dig$HOSP, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$DWHF <- factor(data_dig$DWHF, levels = c(0,1 ), labels = c("No", "Yes"))
data_dig$REASON <- factor(data_dig$REASON, levels = c(1, 2, 3, 4, 5 ))
data_dig$EJFMETH <- factor(data_dig$EJFMETH, levels = c(1, 2, 3 ))
data_dig$RALES <- factor(data_dig$RALES, levels = c(0, 1, 2, 3 ))
data_dig$ELEVJVP <- factor(data_dig$ELEVJVP, levels = c(0, 1, 2, 3 ))
data_dig$PEDEMA <- factor(data_dig$PEDEMA, levels = c(0, 1, 2, 3 ))
data_dig$RESTDYS <- factor(data_dig$RESTDYS, levels = c(0, 1, 2, 3 ))
data_dig$EXERTDYS <- factor(data_dig$EXERTDYS, levels = c(0, 1, 2, 3 ))
data_dig$ACTLIMIT <- factor(data_dig$ACTLIMIT, levels = c(0, 1, 2, 3 ))
data_dig$S3 <- factor(data_dig$S3, levels = c(0, 1, 2, 3 ))
data_dig$PULCONG <- factor(data_dig$PULCONG, levels = c(0, 1, 2, 3 ))
data_dig$NSYM <- factor(data_dig$NSYM, levels = c(0, 1, 2, 3, 4 ))
data_dig$FUNCTCLS <- factor(data_dig$FUNCTCLS, levels = c( 1, 2, 3, 4 ))
data_dig$CHFETIOL <- factor(data_dig$CHFETIOL, levels = c( 1, 2, 3, 4, 5, 6 ))


data_dig_clean <- data_dig %>%
  rename( Dose_of_Digoxin_or_Placebo_Prescribed = DIGDOSE, Age = AGE, Race = RACE, Body_Mass_Index = BMI, Sex = SEX, History_of_Hypertension = HYPERTEN,  Chest_Xray = CHESTX,  Treatment = TRTMT, Ejection_Fraction_Percent = EJF_PER, Ejection_Fraction_Method = EJFMETH , Serum_Potassium = KLEVEL, Serum_Creatinine = CREAT, Heart_Rate = HEARTRTE,  Diastolic_BP = DIABP, Systolic_BP = SYSBP, Previous_Myocardial = PREVMI, Current_Angina = ANGINA, History_of_Diabetes = DIABETES , Recommended_Digoxin_Dose = DIGDOSER, Rales = RALES, Elevated_Jugular_Venous_Pressure = ELEVJVP, Peripheral_Edema = PEDEMA, Dyspnea_at_Rest = RESTDYS, Dyspnea_on_Exertion = EXERTDYS, Limitation_of_Activity = ACTLIMIT, S3_Gallop = S3, Pulmonary_Congestion = PULCONG,  Duration_of_CHF = CHFDUR, NYHA_Functional_Class = FUNCTCLS, CHF_Etiology = CHFETIOL, Digoxin_Within_Past_Week = DIGUSE, Potassium_Sparing_Diuretics = DIURETK, Other_Diuretics = DIURET, Potassium_Supplements = KSUPP, Ace_Inhibitors = ACEINHIB, Nitrates = NITRATES, Hydralazine = HYDRAL, Other_Vasodilators = VASOD, Dose_of_Digoxin_or_Placebo_Prescribed = DIGDOSE, Cardiovascular_Disease_Hosp = CVD, Worsening_Heart_Failure_Hosp  = WHF, Digoxin_Toxicity_Hosp = DIG, Myocardial_Infartion_Hosp = MI, Unstable_Angina_Hosp = UANG, Stroke_Hosp = STRK, Supraventricular_Arrhythmia_Hosp = SVA, Ventricular_Arrhythmia_Hosp = VENA, Coronary_Revascularization_Hosp = CREV, Other_Cardiovascular_Event_Hosp = OCVD, Respiratory_Infection_Hosp = RINF, Other_Noncardiac_Nonvascular_Hosp = OTH, Any_Hospitalization_Hosp = HOSP, Number_of_Hospitalizations = NHOSP, Death_Status = DEATH, Days_Till_Last_Followup_or_Death = DEATHDAY, Primary_Endpoint_Death_or_Hosp_From_HF = DWHF, Cause_of_Death = REASON, Days_to_First_Cardiovascular_Hosp = CVDDAYS, Days_to_First_Worsening_Heart_Failure_Hosp = WHFDAYS, Days_to_First_Digoxin_Tox_Hosp = DIGDAYS, Days_to_First_Myocardial_Infarction_Hosp = MIDAYS, Days_to_First_Unstable_Angina_Hosp = UANGDAYS, Days_to_First_Stroke_Hosp = STRKDAYS, Days_to_First_Supraventricular_Arrhythmia_Hosp = SVADAYS, Days_to_First_Ventricular_Arrhythmia_Hosp = VENADAYS, Days_to_First_Coronary_Revascularization_Hosp = CREVDAYS, Days_to_First_Other_Cardiovascular_Event_Hosp = OCVDDAYS, Days_to_First_Respiratory_Infection_Hosp = RINFDAYS, Days_to_First_Other_Noncardiac_Nonvascular_Hosp = OTHDAYS, Days_to_First_Any_Hosp = HOSPDAYS, Days_to_Death_or_Hosp_From_Worsening_Heart_Failure = DWHFDAYS)

data_digTRTMT <- data_dig_clean %>% 
  group_by(Treatment) %>% 
  summarise(Proportion_Patients = n()) %>% 
  mutate(Proportion = round((Proportion_Patients / sum(Proportion_Patients) * 100), 2))

function(input, output, session){
  output$rawtable = DT::renderDataTable(data_dig, server = F, selection = 'single', options = list(scrollX = T))
  output$genderplot = renderPlotly({
    a <- ggplot(data_dig_clean, aes(x = Treatment,  fill = Treatment)) + 
      labs(title = "Gender split by treatment group", x = "Treatment", y = "Number of Patients") + 
      facet_wrap(~Sex) +
      geom_bar(position = "dodge", na.rm = T) +
      scale_fill_manual(values = c("pink", "paleturquoise3")) +
      theme_grey()
    ggplotly(a)
    
  })
  output$test = renderPlotly({
    p <- ggplot(data_digTRTMT, aes(x = Treatment, y = Proportion_Patients, fill = Treatment)) +
      geom_col() +
      labs(title = "Number of patients in each treatment group", y = "No. of patients", ) +
      scale_fill_manual(values = c("royalblue2", "plum3")) +
      theme_grey()+
      theme(
        plot.title = element_text(size  = 11))
    
    
    ggplotly(p)
  }  )
  output$baseline = DT::renderDataTable({ 
    req(input$selected_variale)
    selectedcol <- data_dig_clean[[input$selected_variale]]
    if (is.numeric(selectedcol)) {
      data_dig_clean %>%
        group_by(Treatment) %>%
        summarise(
          Mean = round(mean(.data[[input$selected_variale]], na.rm = TRUE), 2),
          SD = round(sd(.data[[input$selected_variale]], na.rm = TRUE), 2),
          Range = round(
            max(.data[[input$selected_variale]], na.rm = TRUE) -
              min(.data[[input$selected_variale]], na.rm = TRUE), 2),
          IQR = round(IQR(.data[[input$selected_variale]], na.rm = TRUE), 2),
          .groups = "drop"
        )}
    else {
      data_dig_clean %>%
        filter(!is.na(Treatment), !is.na(selectedcol)) %>%
        count(Treatment, Category = .data[[input$selected_variale]], name = "Number_of_Patients") %>%
        group_by(Treatment) %>%
        mutate(Percent = round(Number_of_Patients / sum(Number_of_Patients) * 100, 1)) %>%
        ungroup()
    }
    
  }, options = list(searching = F, paging = F))
  output$treatment_plot = renderPlotly({
    req(input$selected_variale)
    selected_v <- data_dig_clean[[input$selected_variale]]
    if (is.numeric(selected_v)) {
      l <- ggplot(data_dig_clean, aes(x = Treatment, y = .data[[input$selected_variale]], 
                                      fill = Treatment)) +
        geom_boxplot(alpha = 0.8, na.rm = T) +
        theme_grey() +
        scale_fill_manual(values = c("green", "pink")) +
        labs(title = "Variable vs Treatment", x = "Treatment Type", y = input$selected_variale)
      ggplotly(l)
    }
    else{
      data_dig_cleanerv <- data_dig_clean %>% 
        filter(!is.na(Treatment), !is.na(.data[[input$selected_variale]]))
      l <- ggplot(data_dig_cleanerv, aes(x = Treatment, fill = .data[[input$selected_variale]])) +
        geom_bar(position = "dodge", na.rm = T) +
        theme_grey() +
        scale_fill_manual(values = c("royalblue3", "plum", "firebrick", "darkgoldenrod")) +
        labs(title = "Variable vs Treatment", x = "Treatment Type", y = input$selected_variale)
      
      
      ggplotly(l) }
    
    
  })
  output$uni_table = DT::renderDataTable({
    req(input$select_input)
    svariable <- reactive(data_dig_clean[[input$select_input]])
    if(is.numeric(svariable)){
      data_dig_clean %>% 
        filter(!is.na(svariable)) %>%
        group_by(Treatment) %>% 
        summarise(Mean = mean(svariable, na.rm = T), Min = min(svariable, na.rm = T), Max = max(svariable, na.rm = T), SD = sd(svariable, na.rm = T), IQR = IQR(svariable, na.rm = T), Median = median(svariable, na.rm = T))
    }else{
      data_dig_clean %>% 
        filter(!is.na(.data[[input$select_input]])) %>% 
        group_by(Treatment) %>% 
        count(Treatment, svariable = .data[[input$select_input]], name = "Number_of_Patients") %>% 
        mutate(Percent = round(Number_of_Patients / sum(Number_of_Patients) * 100, 1)) %>% 
        rename(!!input$select_input := svariable)}
    
  }, options = list(searching = F))
  
  output$unianalysis_plot = renderPlotly({
    req(input$select_input)
    v1 <- data_dig_clean[[input$select_input]]
    if(is.numeric(v1)){
      w <- ggplot(data_dig_clean, aes(
        x = Treatment, y = .data[[input$select_input]], fill = Treatment)) +
        geom_boxplot(alpha = 0.8, na.rm = T) +
        labs(x = "Treatment") +
        theme_grey() + 
        scale_fill_brewer(palette = "Set2")
      
    }else{ 
      data_clean <- data_dig_clean %>% 
        filter(!is.na(.data[[input$select_input]]))
      w <- ggplot(data_clean, aes(
        x = Treatment, fill = .data[[input$select_input]])) +
        geom_bar(position = "dodge", na.rm = T) +
        labs(x = "Treatment", y = "Number of Patients") +
        theme_grey() +
        scale_fill_manual(values = c("brown2", "chocolate2", "darkgoldenrod2", "darkolivegreen1", "cyan3"))
    }
    ggplotly(w)
  })
  output$comparison_plot = renderPlotly({
    req(input$select) 
    t <- ggplot(data_dig_clean, aes(
      x = .data[[input$select[1]]], y = .data[[input$select[2]]], shape = .data[[input$select[3]]])) +
      theme_grey() +
      geom_point(alpha = 0.8, size = 1) +
      facet_wrap(~Treatment)
    ggplotly(t)
  }) 
  data_dig_clean2 <- reactive({data_dig_clean %>% 
      filter(Body_Mass_Index >= input$bmi[1] & Body_Mass_Index <= input$bmi[2]) %>% 
      filter(Age >= input$age[1] & Age <= input$age[2]) %>% 
      filter(Heart_Rate >= input$heart[1] & Heart_Rate <= input$heart[2]) %>% 
      filter(Systolic_BP >= input$systolic[1] & Systolic_BP <= input$systolic[2]) %>% 
      filter(Diastolic_BP >= input$diastolic[1] & Diastolic_BP <= input$diastolic) %>% 
      filter(Dose_of_Digoxin_or_Placebo_Prescribed >= input$dose[1] & Dose_of_Digoxin_or_Placebo_Prescribed <= input$dose[2])
    
  })
  output$bi_plot = renderPlotly({
    req(length(input$select_bi) >=2)
    bi1 <- input$select_bi[1]
    bi2 <- input$select_bi[2]
    data_dig_cleaner2 <- data_dig_clean2() %>%
      filter(!is.na(.data[[bi1]]), !is.na(.data[[bi2]]))
    y <- ggplot(data_dig_cleaner2, aes(
      x = .data[[input$select_bi[1]]], fill = .data[[input$select_bi[2]]])) +
      theme_gray() +
      geom_bar(alpha = 0.6, size = 1, position = "dodge", na.rm = T) +
      theme_grey() +
      labs(y = "Number of Patients") +
      facet_wrap(~Treatment) +
      scale_fill_manual(values = c("peachpuff", "seagreen", "royalblue", "gold", "hotpink2"))
    ggplotly(y)
  })
    output$bi_table = DT::renderDataTable({
      req(length(input$select_bi) >=2) 
        bi1 <- input$select_bi[1]
        bi2 <- input$select_bi[2]
      data_dig_clean2() %>% 
        filter(!is.na(.data[[bi1]]),!is.na(.data[[bi2]]), !is.na(Treatment)) %>%
        group_by(Treatment) %>%
        count(Variable_1 = .data[[bi1]], Variable_2 = .data[[bi2]], name = "Total") %>%
        mutate(Percent = round(Total / sum(Total) * 100, 1)) %>% 
        rename(!!bi1 := Variable_1, !!bi2 := Variable_2)
  })
    output$deathoralive = renderPlotly({
      deadalive <- data_dig_clean %>% 
        group_by(Treatment, Death_Status) %>% 
        summarise(count = n(), .groups = "drop_last") %>% 
        mutate(Percent = (count / sum(count)) * 100) %>% 
        ggplot(aes(
          x = Death_Status, y = Percent, fill = Death_Status)) +
        geom_bar(alpha = 0.8, position = "dodge", stat = "identity") + 
        facet_wrap(~Treatment) + 
        scale_fill_manual(values = c("red", "green"))
        
      ggplotly(deadalive)
    }) 
    output$reasond = renderPlotly({
      reasondead <- data_dig_clean %>% 
        filter(!is.na(Cause_of_Death)) %>%
        group_by(Treatment, Cause_of_Death) %>% 
        summarise(count = n()) %>% 
        ggplot(aes(
          x = Cause_of_Death, y = count, fill = Cause_of_Death
        ))+
        geom_bar(alpha = 0.8, stat = "identity", position = "dodge") +
        facet_wrap(~Treatment) +
        labs(title = "Reasons for death and number of patients in each category", y = "Number of Patients") +
        scale_fill_manual(values = c("brown2", "chocolate2", "darkgoldenrod2", "darkolivegreen1", "cyan1")) +
        theme_grey()
      
        
      ggplotly(reasondead)
        
    }) 
    output$deathc = renderPlotly({
      data_dig_clean3 <- data_dig_clean %>% 
        mutate(D_Status = ifelse(Death_Status == "Death", 1, 0), Month = round(Days_Till_Last_Followup_or_Death / 30))
      survfit_datadig3 = summary(survfit(Surv(Month, D_Status) ~Treatment, data = data_dig_clean3))
      d_risk <- data.frame(Month=survfit_datadig3$time, cumulative_mortality = 1 - survfit_datadig3$surv, Treatment = survfit_datadig3$strata)
      Mortality_Month <- ggplot(d_risk, aes(
        x = Month, y = 100*cumulative_mortality, colour = Treatment)) + 
        geom_line(linewidth = 0.8) + 
        geom_smooth(method = "lm", colour = "darkgoldenrod1") +
        labs(title = "Cumulative Mortality shown over Months", y = "Cumulative Mortality Rate") +
        scale_colour_manual(values = c("slateblue4", "orangered3"))
        theme_minimal()
      ggplotly(Mortality_Month)
      
    })
    output$hosp = renderPlotly({
      hospvar <- data_dig_clean %>% 
        ggplot(aes(
          x = .data[[input$hosp_var]], y = 100*(after_stat(count))/tapply(after_stat(count), ..x.. ,sum)[..x..], 
          fill = Any_Hospitalization_Hosp)) +
        geom_bar(alpha = 0.8, position = "dodge") +
        facet_wrap(~Treatment) + 
        scale_fill_manual(values = c("purple3", "forestgreen")) +
        labs(title = "Association between selected variable and Hospitalizations", x = input$hosp_var, y = "Percent")
      ggplotly(hospvar)
      
      
    })
      output$dayshosp = renderPlotly({
        req(input$hospday)
        days_hosp <- data_dig_clean %>% 
          group_by(.data[[input$hospday]], Treatment) %>%
          filter(!is.na(.data[[input$hospday]])) %>% 
          summarise(count = n(), .groups = "drop") %>%
          ggplot(aes(
            x = .data[[input$hospday]], y = count, fill = Treatment)) + 
          geom_bar(alpha = 1, na.rm = T, position = "dodge", stat = "identity") +
          theme_grey() + 
          facet_wrap(~Treatment) +
          labs(title = "Days until hospitalization due to selected variables", y = "Number of Patients")+
          scale_fill_manual(values = c("firebrick1", "dodgerblue1"))
        ggplotly(days_hosp)
      })
      output$follow_up = renderPlotly({
        data_dig_clean3 <- data_dig_clean %>% 
          mutate(D_Status = ifelse(Death_Status == "Death", 1, 0), Month = round(Days_Till_Last_Followup_or_Death / 30))
        followup <- ggplot(data_dig_clean3, aes(
          x = Month, fill = Death_Status)) +
          geom_bar(alpha = 0.8) + 
          scale_fill_manual(values = c("green", "red")) +
          theme_grey() +
          labs(y = "Number of Patients")
        
        ggplotly(followup)
      })
      output$deathc = renderPlotly({ 
        req(input$cumula_select)
        reactive(input$cumula_select)
        selectedvar <- .data[[input$cumula_select]]
        data_dig_clean4 <- data_dig_clean %>% 
          mutate(D_Status = ifelse(Death_Status == "Death", 1, 0), Month = round(Days_Till_Last_Followup_or_Death / 30))
        survfit_datadig3 = summary(survfit(Surv(Month, D_Status) ~Treatment + selectedvar, data = data_dig_clean4))
        d_risk2 <- data.frame(Month=survfit_datadig3$time, cumulative_mortality = 1 - survfit_datadig3$surv, Treatment = survfit_datadig3$strata)
       cumulativemortvar <- ggplot(d_risk2, aes(x = Month, y = cumulative_mortality, colour = Treatment)) +
         geom_line() + 
         labs(x = "Month", y = "Mortality rate") +
         theme_grey()
       ggplotly(cumulativemortvar)
         })
}