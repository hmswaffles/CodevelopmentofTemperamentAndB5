# =====================================================================================================
# Shared settings for the three scripts
#   Final_1_ReversingAndParcelingTemperamentData.qmd   item responses -> reverse-scored, parcelled and
#                                                      z-scored child temperament and parent personality
#                                                      data, and scale descriptives
#   Final_2_AutoGenerateLGCModels_<date>.qmd           measurement invariance, growth models, moderators
#                                                      -> one results file
#   Final_3_TablesFiguresAndNumbers_<date>.qmd         results file -> Word tables, the figure, and every
#                                                      number quoted in the text
#
# Each script begins with source("config.R"), so this file must sit in the same folder as the scripts.
# Everything a rerun might need to change is here: the run stamp, the paths, what is modelled, the model
# decisions, and the display names. (Table numbers and table fonts are set at the top of script 3.)
# =====================================================================================================

# ---- The run -----------------------------------------------------------------------------------------
# One literal stamp for the whole pipeline. It is NOT Sys.Date(): a run that crosses midnight, or is
# resumed the next day, would otherwise write and read files under two different names.
# RULE: any change to script 1, script 2, this file or the data = a new RunStamp, hence an empty output
# folder, and all three scripts run again from the top. Results from different versions of the code never
# share a folder. (Script 3 only presents results: it can be edited and re-run on the same results file.)
RunStamp  <- "11_22_2026"
SmokeTest <- FALSE   # TRUE = 2 temperament constructs x 2 parent traits, written to its own folder, to check
                     # that everything runs end to end before the full run. Script 1 is the same either way.

# ---- Where things live (absolute paths, so interactive runs and quarto render behave the same) --------
ProjectRoot <- "/Users/evan/Dropbox/Academia/Projects/ParentChildCoDevelopment"
if (nzchar(Sys.getenv("CODEV_PROJECT_ROOT"))) ProjectRoot <- Sys.getenv("CODEV_PROJECT_ROOT")   # for running elsewhere
AnalysisDir    <- file.path(ProjectRoot, "CoDevOfTemperament", "Analyses_CodeAndData")
DataDir        <- file.path(AnalysisDir, "Data")
CFPDataDir     <- file.path(ProjectRoot, "CFP_DATA")
OutputDir      <- file.path(AnalysisDir, paste0("Output_", RunStamp, if (SmokeTest) "_SMOKE"))
# Every file scripts 2 and 3 write or re-read goes through Out(), i.e. into OutputDir by absolute path.
Out <- function(FileName) file.path(OutputDir, FileName)

# Inputs to script 1
BaseDataFile <- file.path(DataDir, "<path to Big Five Codevelopment (11-23-24) file>.sav")   # family ID, child sex, nativity, ages
EATQItemFile <- "<path to CFP Data File >.sav"   # EATQ-R items
if (nzchar(Sys.getenv("CODEV_EATQ_ITEM_FILE"))) EATQItemFile <- Sys.getenv("CODEV_EATQ_ITEM_FILE")
BFIItemFile  <- file.path(CFPDataDir, "path to CFP Data File (7-4-23)>.sav")                    # Big Five Inventory items

# Written by script 1, read by scripts 2 and 3
TemperamentFile             <- file.path(DataDir, paste0("ChildTemperamentCFP_Parceled_Composite_Self_ParentOnly_MomOnly_", RunStamp, ".csv"))
ZTemperamentFile            <- file.path(DataDir, paste0("ZSCORED_ChildTemperamentCFP_Parceled_Composite_Self_ParentOnly_MomOnly_", RunStamp, ".csv"))
ReporterCompositionFile     <- file.path(DataDir, paste0("ReporterCompositionByWave_", RunStamp, ".csv"))
TemperamentDescriptivesFile <- file.path(DataDir, paste0("TemperamentDescriptives_", RunStamp, ".csv"))
PersonalityFile             <- file.path(DataDir, paste0("ParentPersonalityCFP_Parceled_", RunStamp, ".csv"))          # parent Big Five parcels, original metric
ZPersonalityFile            <- file.path(DataDir, paste0("ZSCORED_ParentPersonalityCFP_Parceled_", RunStamp, ".csv"))  # the same parcels, z-scored

# Input to script 2 (besides what script 1 writes)
ParentAgeFile <- file.path(CFPDataDir, "<path to CFP Data (2-20-24)>.sav")
# Optional: which person filled the mother and the father role at each wave (last cell of script 2 only)
MomPIDFile <- "<path to Full_MomIDVectors_CFP__11_25_2024>.csv"
DadPIDFile <- "<path to Full_DADIDVectors_CFP__11_25_2024>.csv"

# ---- What is modelled ----------------------------------------------------------------------------------
# Names are the ones used in the data columns and in the model syntax. Display names are further down.
Waves <- c("W01", "W03", "W05", "W07")                       # child ages 10, 12, 14, 16
WaveAges <- c(W01 = 10, W03 = 12, W05 = 14, W07 = 16)

# The four sources of child temperament ratings ("informants"). Each is a set of columns written by script 1.
Informants <- c("parent_child_mean",   # mean of all available ratings: child, mother and (ages 14, 16) father
                "child_mean",          # child self-report
                "mom_dad_mean",        # parent report: mother at ages 10 and 12, mother and father at 14 and 16
                "mom_only")            # mother's report alone
PrimaryInformant     <- "parent_child_mean"   # preregistered primary measure
RobustnessInformants <- "mom_only"            # not preregistered: supplement only, excluded from the moderators

TemperamentConstructs <- c("EffortfulControl", "Activation", "Attentional", "Inhibitory",
                           "NegativeEmotionality", "Fear", "Frustration", "DepressedM",
                           "Aggression", "Shyness", "Surgency", "Affiliation")
TemperamentDomains    <- c("EffortfulControl", "NegativeEmotionality", "Surgency", "Affiliation")   # everything else is a facet
ParentTraits <- c("Extraversion", "Agreeableness", "Conscientiousness", "Neuroticism", "Openness")
Parents      <- c("Mom", "Dad")
if (SmokeTest) {
  TemperamentConstructs <- c("EffortfulControl", "Surgency")
  ParentTraits          <- c("Extraversion", "Conscientiousness")
}
# The conceptually homotypic pairs: the focal tests
FocalPairs <- data.frame(
  Construct_Temp = c("EffortfulControl",  "NegativeEmotionality", "Surgency",     "Affiliation"),
  Construct_Pers = c("Conscientiousness", "Neuroticism",          "Extraversion", "Agreeableness")
)

# ---- Model decisions -----------------------------------------------------------------------------------
GrowthModelBasis <- "strong"   # "strong": every growth model is built on the (partial) strong-invariance model.
                               # "highest": use the strict model wherever strict invariance holds.
MaxIterations    <- 10000      # lavaan's own default limit, used for every model. The number of iterations each
                               # model took is saved with its diagnostics.
Alpha            <- .05

# ---- Group codes for the two-group moderators -------------------------------------------------------------
# lavaan orders groups by first appearance in the data, so labels are attached by VALUE (read from each
# fit), never by position. Script 2 stops if these keys are not exactly the values found in the data.
NativityValueLabels <- c("1" = "Born in US", "0" = "Born in Mexico")
GenderValueLabels   <- c("1" = "Female", "2" = "Male")

# ---- Display names (the manuscript's wording; edit here, nowhere else) ------------------------------------
InformantNames <- c(parent_child_mean = "Parent–child composite", mom_dad_mean = "Parent report",
                    mom_only = "Mother-only report", child_mean = "Child self-report")
TemperamentLabels <- c(EffortfulControl = "Effortful Control", Activation = "Activation Control",
                       Attentional = "Attentional Control", Inhibitory = "Inhibitory Control",
                       NegativeEmotionality = "Negative Emotionality", DepressedM = "Depressed Mood",
                       Fear = "Fear", Frustration = "Frustration", Aggression = "Aggression",
                       Shyness = "Shyness", Surgency = "Surgency", Affiliation = "Affiliation")
ParentNames <- c(Mom = "Mother", Dad = "Father")
# Returns the display name where there is one and the input otherwise (so applying it twice is harmless)
LabelFrom <- function(x, map) ifelse(x %in% names(map), unname(map[x]), x)

# ---- Running the models (script 2) ------------------------------------------------------------------------
# With a *new RunStamp* the output folder is empty and every stage is fit, whatever these say. They matter
# only when a run is interrupted and resumed under the same stamp: FALSE reuses what that run already
# finished, TRUE refits the stage.
Refit <- list(MeasurementInvariance = FALSE, Univariate = FALSE, Bivariate = FALSE, Moderators = FALSE)



# Every parallel worker is a separate R process holding its own copy of the data and of the model it is
# fitting; the two-group models are the largest. If memory runs out in that stage, lower this.
WorkersForGroupModels <- max(1, parallelly::availableCores() - 1)
