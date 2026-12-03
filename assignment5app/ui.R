#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
library(DT)
library(plotly)
library(table1)
library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(tidyverse)
library(survival)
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

sidebar <- dashboardSidebar(
  width = 300,
  sidebarMenu(
    menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
    menuItem("Univariate Analysis", tabName = "univariate_analysis", icon = icon("chart-simple")),
    menuItem("Multivariate Analysis", tabName = "multivariate_analysis", icon = icon("chart-line")),
    menuItem("Hospitalizations", tabName = "hosps", icon = icon("hospital")),
    menuItem("Outcomes", tabName = "analysis", icon = icon("skull-crossbones")), 
    menuItem("Baseline characteristics comparison", tabName = "treatment_groups", icon = icon("table-columns")),
    menuItem("Raw data", tabName = "raw_data", icon = icon("table"))
    
  )
)

body <- dashboardBody( tags$head(tags$style(HTML('
     .main-header  .logo{
        font-family: "TT Chocolates", "ttchocolate", sans-serif;
        font-weight: bold;
        font-size: 25px;
     }                                          
     .info-box-number{
     font-size: 28px;
     }
     .info-box-text{
     font-size: 22px;
     }
     .box-header .box-title{
     font-size: 22px;
     }
     .box{
     font-size: 17px;
     }
     .nav-tabs-custom{
     font-size: 17px;
     }
'))
                                 
),
tabItems(
  tabItem(tabName = "dashboard",
          h1("Dashboard"),
          fluidRow(
             width = 6,
             box(title = "Background information",status = "primary", solidHeader = T, width = 12,
                        "The Digitalis Investigation Group (DIG) dataset consists of baseline and outcome data from the main DIG trial. In the main trial, heart failure patients meeting the eligibility criterion and whose ejection fraction was 45% or less were randomized to receive either a placebo or digoxin. Outcomes assessed in the trial included: cardiovascular mortality, hospitalization or death from worsening heart failure, hospitalization due to other cardiovascular causes and hospitalization due to non-cardiovascular causes." ),
               infoBox("Total Number of Patients", 68 * 100, icon = icon('users'), color = "maroon", width = 6),
             infoBox("Digoxin", title = "Drug Studied", icon = icon('tablets'), color = "green", width = 6),
            ),
            fluidRow( width = 6,
                    tabBox( title = "Study Proportions", height = 600, width = 12,
                    tabPanel(title = "Graph of gender split between the two treatment groups",
                        plotlyOutput("genderplot", height = 475)),
                    tabPanel(title = "Graph of patients in each treatment group", 
                        plotlyOutput("test", height = 475))
                    )
          )),
  tabItem(tabName = "univariate_analysis",
          h1("Univariate analysis"),
          fluidRow(
            box(title = "Variable selection for univariate analysis between treatment groups",status = "warning",width = 12, solidHeader = T, 
                selectInput(inputId = "select_input", label = "Select variable for analysis", choices = c("Cardiovascular_Disease_Hosp", "Worsening_Heart_Failure_Hosp",  'Digoxin_Toxicity_Hosp', 'Myocardial_Infartion_Hosp', 'Unstable_Angina_Hosp', 'Stroke_Hosp', 'Supraventricular_Arrhythmia_Hosp' , 'Ventricular_Arrhythmia_Hosp' , 'Coronary_Revascularization_Hosp' , 'Other_Cardiovascular_Event_Hosp', 'Respiratory_Infection_Hosp', 'Other_Noncardiac_Nonvascular_Hosp', 'Any_Hospitalization_Hosp', 'Number_of_Hospitalizations', 'Death_Status', "Days_Till_Last_Followup_or_Death", "Primary_Endpoint_Death_or_Hosp_From_HF", "Cause_of_Death"))),
            box(title = "Table of analysis for selcted varaible between treatment groups", status = "info", width = 12, solidHeader = T, 
                hr(), DT::dataTableOutput("uni_table")),
            box(title = "Graph of analysis for selcted varaible between treatment groups", height = 600, background = "maroon", width = 12, solidHeader = T,
                plotlyOutput("unianalysis_plot",, height = 525))
            
          )
  ),
  tabItem(tabName = "multivariate_analysis",
          h1("Multivariate analysis"),
          fluidRow(
            box(title= "Variable selection for mulivariate analysis between treatment groups", status = "warning",width = 12, solidHeader = T,
                selectizeInput(inputId = "select_bi", label = "Select two variables for analysis", choices = c("Cardiovascular_Disease_Hosp", "Worsening_Heart_Failure_Hosp",  'Digoxin_Toxicity_Hosp', 'Myocardial_Infartion_Hosp', 'Unstable_Angina_Hosp', 'Stroke_Hosp', 'Supraventricular_Arrhythmia_Hosp' , 'Ventricular_Arrhythmia_Hosp' , 'Coronary_Revascularization_Hosp' , 'Other_Cardiovascular_Event_Hosp', 'Respiratory_Infection_Hosp', 'Other_Noncardiac_Nonvascular_Hosp', 'Any_Hospitalization_Hosp', 'Death_Status', "Primary_Endpoint_Death_or_Hosp_From_HF", "Cause_of_Death", "Sex", "Race", 'History_of_Hypertension', 'Previous_Myocardial',  'Current_Angina',  'History_of_Diabetes',  "Pulmonary_Congestion", "Rales", "Limitation_of_Activity", "Peripheral_Edema",  "Elevated_Jugular_Venous_Pressure", "Ace_Inhibitors", "Other_Vasodilators", "Dyspnea_at_Rest", "Dyspnea_on_Exertion"), multiple = T, options = list(maxItems = 2, minItems = 2)), 
                sliderInput(inputId= "bmi", label = "BMI", min = 18.29, max= 42.913, value = c(19,26)), 
                sliderInput(inputId = "age", label= "Age", min = 33, max =83, value = c(40,70)), 
                sliderInput(inputId = "heart", label= "Heart rate", min = 40, max =156, value = c(60,100)),
                sliderInput(inputId= "systolic", label = "Systolic BP", min = 74, max= 220, value = c(75,120)), 
                sliderInput(inputId = "diastolic", label= "Diastolic BP", min = 25, max =184, value = c(80, 140)), 
                sliderInput(inputId = "dose", label= "Dose of placebo or digoxin", min = 0, max =0.5, value = c(0, 0.25))),
            box(title = "Table for multivariate analysis of selected variables between treatment groups", status = "info", width = 12, solidHeader = T, 
                hr(), DT::dataTableOutput("bi_table")),
            box(title = "Graph for multivariate analysis of selected variables between treatment groups", background = "maroon",  height = 600, width = 12, solidHeader = T,
                plotlyOutput("bi_plot", height = 525))
          )
          
  ),
  tabItem(tabName = "hosps", 
          h1("Hospitalizations"),
          fluidRow(
            tabBox(title = "Hospitalizations", height = 600, width = 12,
            tabPanel(title = "Graph of number of hospitalizations caused by different variables", 
                     selectInput(inputId = "hosp_var", label = "Choose cause of hospitalization variable", choices = c("Cardiovascular_Disease_Hosp", "Worsening_Heart_Failure_Hosp",  'Digoxin_Toxicity_Hosp', 'Myocardial_Infartion_Hosp', 'Unstable_Angina_Hosp', 'Stroke_Hosp', 'Supraventricular_Arrhythmia_Hosp' , 'Ventricular_Arrhythmia_Hosp' , 'Coronary_Revascularization_Hosp' , 'Other_Cardiovascular_Event_Hosp', 'Respiratory_Infection_Hosp', 'Other_Noncardiac_Nonvascular_Hosp')),
                     plotlyOutput("hosp", height = 450)),
            tabPanel(title = "Graph of days till hospitalization caused by selected variable", 
                     selectInput(inputId = "hospday", label = "Choose hospitalization cause", choices = c('Days_to_First_Cardiovascular_Hosp', 'Days_to_First_Worsening_Heart_Failure_Hosp', 'Days_to_First_Digoxin_Tox_Hosp', 'Days_to_First_Myocardial_Infarction_Hosp', 'Days_to_First_Unstable_Angina_Hosp', 'Days_to_First_Stroke_Hosp', 'Days_to_First_Supraventricular_Arrhythmia_Hosp', 'Days_to_First_Ventricular_Arrhythmia_Hosp' , 'Days_to_First_Coronary_Revascularization_Hosp', 'Days_to_First_Other_Cardiovascular_Event_Hosp', 'Days_to_First_Respiratory_Infection_Hosp', 'Days_to_First_Other_Noncardiac_Nonvascular_Hosp', "Days_to_First_Any_Hosp")), 
                     plotlyOutput("dayshosp", height = 500))
            ))
    
  ),
  
  tabItem(tabName = "analysis",
          h1("Outcomes"),
          fluidRow(
            tabBox(title = "Mortality", height = 600, width = 12,
                tabPanel(title = "Graph of mortality status between treatment groups", 
                         plotlyOutput("deathoralive", height = 525)),
                tabPanel(title = "Graph of reason for death", 
                         plotlyOutput("reasond", height = 525) ),
                tabPanel(title = "Graph of patient follow up duration in months or death", 
                         plotlyOutput("follow_up", height = 525) ),
                tabPanel(title = "Graph of cumulative mortality over the trial between treatment groups", 
                         plotlyOutput("deathc", height = 525)),
                tabPanel(title = "Graph of cumulative mortality over the trial between treatment groups with selected variable", 
                         selectInput(inputId = "cumula_select", label = "Choose cause of hospitalization variable", choices = c("Cardiovascular_Disease_Hosp", "Worsening_Heart_Failure_Hosp")),
                         plotlyOutput("deathc", height = 525))
                )
                 )
                   
  ),
  tabItem(tabName = "treatment_groups",
          h1("Treatment groups baseline characteristics comparison"),
          fluidRow(
            box(title = "Variable selection for baseline characteristics comparison between treatment groups",status = "warning",width = 12, solidHeader = T , 
                selectInput(inputId = "selected_variale", label = "Select Baseline Charateristic to Compare", choices = c("Age", "Sex", "Body_Mass_Index", "Race", 'History_of_Hypertension', 'Chest_Xray', 'Ejection_Fraction_Percent', 'Serum_Potassium', 'Serum_Creatinine', 'Heart_Rate', 'Diastolic_BP', 'Systolic_BP', 'Previous_Myocardial',  'Current_Angina',  'History_of_Diabetes', "Nitrates",  "Dose_of_Digoxin_or_Placebo_Prescribed",  "Pulmonary_Congestion", "Rales", "Limitation_of_Activity", "Peripheral_Edema", "Duration_of_CHF",  "Elevated_Jugular_Venous_Pressure", "Ace_Inhibitors", "Other_Vasodilators", "Dyspnea_at_Rest", "Dyspnea_on_Exertion"))),
            box( title =  "Table of baseline characteristics", status = "info",width = 12, solidHeader = T ,
                 hr(),  DT::dataTableOutput("baseline")),
            box(title = "Analysis of baseline charaterisitcs between treatment groups", width = 12, height = 600,background = "maroon", solidHeader = T, 
                plotlyOutput("treatment_plot", height = 525)),
          )
          
  ),
  tabItem(tabName = "raw_data",
          h1("Raw data table"),
          hr(),
          DT::dataTableOutput("rawtable"),
  )
)

)

dashboardPage(
  skin = "purple",
  dashboardHeader(title = "Data analysis of digioxin treatment trial", titleWidth = 450),
  sidebar,
  body
)