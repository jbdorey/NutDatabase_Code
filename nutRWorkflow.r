# This code was written in order to: 
  # Calculate nut content of recipes that contain recipes within; this is for foods reported in the
  # most-recent Australia nhealth survey
# This code was written by: 
  # Dr Cassandra Nikodijevic, Lecturer in Nutrition and Dietetics at the University of Wollongong and
  # Dr James B. Dorey, Lecturer in Biological Sciences at the University of Wollongong 
# This code was written starting: 
  # 2026-04-24
# For help or queries please contact: 
  # cassandran@uow.edu.au

#### 0.0 Script preparation ####
  ##### 0.1 Working directory ####
# Choose the path to the root folder in which all other folders can be found
  # James' path
RootPath <- "/Users/jamesdorey/Desktop/Uni/My_papers/NutDatabase/NutDatabase_Code"
  # Cass' path
RootPath <- normalizePath("C:/Users/cassandran/Documents/GitHub/NutDatabase_Code")

# Set the working directory
setwd(RootPath)

  ##### 0.2 Install packages (if needed) #####
# (1) define the packages that we want
# Choose packages that need to be installed/loaded
list.of.packages <- c("tidyr",      #  Part of the tidyverse
                      "magrittr",   # to use pipes
                      "ggplot2",    #  Creates many easthetic plots
                      "dplyr",      #  Part of the tidyverse
                      "tibble",     # To use tibbles
                      "stringr",    #  Part of the tidyverse — works with text strings
                      "lubridate",  #  Part of the tidyverse — works with dates
                      "tidyselect", #  Makes ggplot2 create north arrows or scale bars
                      "readr",      # This lets you read in tab and comma-separated files
                      "readxl"      # This will let you read in excel files
                      )

# (2) check if they are installed
# Find the packages that aren't yet installed to install if needed 
# (this is simply a text vector)
uninstalled.packages <- list.of.packages[!list.of.packages %in% installed.packages()[,1]]

# (3) install those that are not yet installed
# List the new (not installed) packages and then if there are any, install them.
utils::install.packages(pkgs = c(uninstalled.packages)) 

# (4) load the packages in to you R session
# Load all packages from the list specified above,
base::lapply(X = c(list.of.packages), 
             FUN = library, 
             character.only = TRUE)

#### 1.0 Read data ####
  ##### 1.1 Nut database ####
  # Let's read in the excel spreadsheet foudn at the path below
newNutDB_all <- readxl::read_xlsx(path = "dataR/AUSNUT 2023 - Food details - New Nut Database 2026.xlsx",
                                # Read in the sheet called "NEW NUT DB 2026"
                              sheet = "NEW NUT DB 2026", 
                                # Skip the first four rows to get the column headers correct
                              skip = 4, 
                                # Ask R to "guess" the type of data in each column across all 3800 rows
                              guess_max = 3800) %>%
    # Let's take the original column names and start to simpify them to make our lives easier
  setNames(object = ., colnames(.) %>% 
              # Let's first replace the spaces here with underscores (which R prefers to read)
             stringr::str_replace_all(" ", "_") %>%
              # Remove all special characters that are ? OR ( OR ) OR % OR /
             stringr::str_remove_all("\\?|\\(|\\)|\\%|\\/") %>%
              # Replace all hyphens with underscores
             stringr::str_replace_all("-", "_") %>% 
              # Remove the underscores that occur at the END ($) of a string
             stringr::str_remove("_$") %>% 
              # Replace double underscores with single ones 
             stringr::str_replace_all("__","_")) %>%
  # If Contains_Nuts_YN is empty: i) 2011-13 nut content data greater than 0, copied
  # nut content = Y, OR ii) 2011-13 content = 0, nut content = N
   dplyr::mutate(Contains_Nuts_YN = dplyr::if_else(is.na(Contains_Nuts_YN),
                                                  dplyr::if_else(!Nut_Content_of_AUSNUT_2011_13_food > 0,
                                                                 "N","Y"),
                                                  Contains_Nuts_YN)) %>% 
 #If Nut_Content is empty, copied nut content from 2011-13. If Nut_Content is
  # non-numeric, deleted (n = 1). 
   dplyr::mutate(Nut_Content = dplyr::if_else(is.na(Nut_Content),
                                             Nut_Content_of_AUSNUT_2011_13_food,
                                             Nut_Content %>% as.numeric()))
  # For the sake of the functions, remove all of ther non-recipe rows
newNutDB <- newNutDB_all %>%    
    # ONLY select the rows that are recipes
  dplyr::filter(Derivation == "Recipe")

  ##### 1.2 Recipes ####
  # Read in the recipes database from ABS website
  # Please pop in the link to where it was downloaded from 
  # https://www.foodstandards.gov.au/science-data/food-nutrient-databases/ausnut/data-files
recipeDB <- readxl::read_xlsx(path = "dataR/AUSNUT 2023 - Food nutrient recipes.xlsx",
                                # Read in the sheet called "Food nutrient recipes"
                              sheet = "Food nutrient recipes", 
                                # Skip the first four rows to get the column headers correct
                              skip = 2, 
                                # Ask R to "guess" the type of data in each column across all 3800 rows
                              guess_max = 10000) %>%
  # Let's take the original column names and start to simpify them to make our lives easier
  setNames(object = ., colnames(.) %>% 
             # Let's first replace the spaces here with underscores (which R prefers to read)
             stringr::str_replace_all(" ", "_") %>%
             # Remove all special characters that are ? OR ( OR ) OR % OR /
             stringr::str_remove_all("\\?|\\(|\\)|\\/|\\%") %>%
             # Remove the underscores that occur at the END ($) of a string
             stringr::str_remove("_$") %>% 
             # Replace double underscores with single ones 
             stringr::str_replace_all("__","_")) %>%
  dplyr::left_join(., y = newNutDB_all %>%
                     dplyr::select(Survey_ID, Nut_Content),
                   by = c("Ingredient_survey_ID" = "Survey_ID"))

#### 2.0 Extract Ingredients ####
  ##### 2.1 Prepare data ####
# For this example, lets take one Survey_ID at a time and try to figure out the content 
  # Come back to "22202005"
testSurvey <- newNutDB %>%
  dplyr::group_by(dplyr::row_number()) %>%
  dplyr::group_split()
  
  ##### 2.2 Create functions ####
ingredientSearcher <- function(
    dataIn = testSurvey[[445]],
    recipeDB_in = recipeDB
){
  Overall_SurveyID <- dataIn$Survey_ID
  Overall_FoodName <- dataIn$Food_name_2023
  # First of all, let's look to find the Ingredient_survey_ID 
  surveyID_db <- recipeDB_in %>% 
      # Take out the rows that match only the Survey_IDs for our first recipe
    dplyr::filter(., Survey_ID == Overall_SurveyID) %>%
      # Group them by row and split them into a list
    dplyr::group_by(dplyr::row_number()) %>%
    dplyr::group_split()
    
    # Make  function to keep searching until it runs out of nested recipes
  nestedSearcher <- function(nestedDataIn = surveyID_db[[3]]){
    # Take the over-arching weight of the initial product
    productWeight <- nestedDataIn$Ingredient_Weight_g
    # Search for recipes
    recipeFound <- recipeDB_in %>% 
      # Take out the rows that match only the Survey_IDs for our first recipe
      dplyr::filter(Survey_ID == nestedDataIn$Ingredient_survey_ID) %>%
      dplyr::mutate(totalWeight = Ingredient_Weight_g %>% sum(.),
                    proportionWeight = (Ingredient_Weight_g/totalWeight),
                    correctedWeight = proportionWeight*productWeight,
                    .before = Ingredient_Weight_g)  %>%
      dplyr::mutate(final = "NO", .before = 1)
      # If the recipe provided is the end-of-the-line, then just return the input
    if(nrow(recipeFound) == 0){
      recipeFound <- nestedDataIn %>%
        dplyr::mutate(final = "YES", 
                      .before = 1) 
      # Add in the required columns, if they are missing
      if(!any(colnames(recipeFound) %in% "correctedWeight")){
        recipeFound <- recipeFound %>%
          dplyr::mutate(correctedWeight = NA_integer_)
      }
      
    }
    # Return the data
    return(recipeFound)
  }
  
    # Run a loop that checks for the length (number of) ingredients that are NOT at the final level
    # and keep running that loop until we reach thefinal level of every single recipe
    # We are interested in collating all of the ingredients in "completedIngredients"
         # Set an inital "placeholder" loopList
         incompleteIngredients <- surveyID_db
         # make an empty df called completedIngredients
         completedIngredients <- dplyr::tibble()
    # Run the while loop
  while(length(incompleteIngredients) > 0){
      # Apply the first nestedSearcher Function to create a loopList
    loopList <- lapply(
      X = incompleteIngredients,
      FUN = nestedSearcher
    ) 
    # Take out the completed ingredients from loopList and bind them together
    completedIngredients <- completedIngredients %>% 
      dplyr::bind_rows(lapply(
        X = loopList,
        FUN = function(x){
          x <- x %>%
            dplyr::filter(final == "YES")
          }
        ) %>%
          dplyr::bind_rows())
    # Bind any ingredients from loopList that require further searching
    incompleteIngredients <- lapply(
      X = loopList,
      FUN = function(x){
        x <- x %>%
          dplyr::filter(final == "NO")
      }
    ) %>%
      dplyr::bind_rows() %>% 
      # Every time the loop runs and turns out incomplete recipes, replace the ingredient weights
      # with the corrected ones
      dplyr::mutate(Ingredient_Weight_g = correctedWeight) %>%
    # Group them by row and split them into a list
      dplyr::group_by(dplyr::row_number()) %>%
      dplyr::group_split()
  } # END while(length(incompleteIngredients) > 0)
  
  # For ingredients that reached their final level right away
completedIngredients <- completedIngredients %>%
  dplyr::mutate(correctedWeight = dplyr::if_else(
    is.na(correctedWeight), Ingredient_Weight_g, correctedWeight)
    ) %>%
    # Add in the OVERALL Survey_ID from the top-level
  dplyr::mutate(OVERALL_Survey_ID = dataIn$Survey_ID) %>%
  dplyr::relocate(OVERALL_Survey_ID, .before = 1) %>%
  # Add in the OVERALL survey name from the top-level
  dplyr::mutate(Overall_FoodName = Overall_FoodName) %>%
  dplyr::relocate(Overall_FoodName, .after = 1) %>%
    # OVERWRITE the correctedWeight data with the Ingredient_Weight_g coumn
  dplyr::mutate(Ingredient_Weight_g = correctedWeight) %>% 
  dplyr::select(!tidyselect::any_of(c("final", "dplyr::row_number()", "correctedWeight", 
                                      "totalWeight", "proportionWeight")))

# Return the final object from the ingredientSearcher function
return(completedIngredients)
} # END ingredientSearcher function
  

  ##### 2.3 Run function ####
  # Extract all of the ingredients into a dingle object called "extractedData"
extractedData <- parallel::mclapply(
  X = testSurvey,
  FUN = ingredientSearcher,
    # ON PC you will need to set mc.cores to = 1
  mc.cores = 14) %>% 
  dplyr::bind_rows()

# Save this version of the data as a .csv fiel to start
readr::write_excel_csv(extractedData, "outputsR/2.3_extractedData.csv")

#### 3.0 Find nuts ####
  ##### 3.1 Find Survey IDs ####
nutIDs <- extractedData %>%
  dplyr::filter(stringr::str_detect(Ingredient_food_name, "^Nut\\,")) %>%
  dplyr::select(Ingredient_survey_ID, Ingredient_food_name, Nut_Content) %>%
  unique()

  ##### 3.2 Calculate proportions ####
calculatedNutContents <- extractedData %>% 
  dplyr::group_by(OVERALL_Survey_ID) %>%
    # Produce a proportion of nuts using ingredient weight and nut content — for those without recipes
  dplyr::mutate(nutWeight_noRecipe = Ingredient_Weight_g*Nut_Content,
                nutProp_noRecipe = sum(nutWeight_noRecipe)/sum(Ingredient_Weight_g)) %>%
  # Join in the nut ingredient proportion (almost all == 1)
  dplyr::left_join(., nutIDs %>% 
                     dplyr::select(Ingredient_survey_ID, Nut_Content) %>%
                     dplyr::rename(nutIngredient_prop = Nut_Content),
                   by = "Ingredient_survey_ID") %>%
    # produce a proportion of nuts using ingredient weight and nut ingredients 12511009
  dplyr::mutate(nutIngredient_prop = dplyr::if_else(is.na(nutIngredient_prop),
                                                      0, nutIngredient_prop),
                nutWeight_withRecipe = Ingredient_Weight_g*nutIngredient_prop,
                nutProp_withRecipe = sum(nutWeight_withRecipe)/sum(Ingredient_Weight_g)) %>%
    # We tested both methods and found that the former was better. Remove the latter's columns,
    # But keep in the calculations in case they need to be check again with new data
  dplyr::select(!tidyselect::any_of(c("nutIngredient_prop", "nutWeight_withRecipe",
                                     "nutProp_withRecipe" )))

  # Save these data 
readr::write_excel_csv(calculatedNutContents, file = "outputsR/calculatedNutContents.csv")
  

  ##### 3.3 Return proportions ####
# We want to now 
TEST <- calculatedNutContents %>% 
  dplyr::distinct(OVERALL_Survey_ID, nutProp_noRecipe)






