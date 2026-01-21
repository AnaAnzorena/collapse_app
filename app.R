
library(shiny)
library(tidyverse)
library(stringi)
library(ipfr)
library(questionr)
library(writexl)
library(readxl)
library(ipfr)
library(shinythemes)
library(shinyfullscreen)


process_data <- function(APC_DATA, OD, O2O, sampling) {
  # Load necessary libraries (if not already loaded)

  
  
  # Adjust your code to use the function's arguments
  O2O <- O2O %>% mutate(FINAL_ROUTE_DIRECTION = stri_trans_general(FINAL_ROUTE_DIRECTION, "latin-ascii"))
  OD <- OD %>% mutate(FINAL_ROUTE_DIRECTION = stri_trans_general(FINAL_ROUTE_DIRECTION, "latin-ascii"))
  
  # Rest of your code goes here, adjusted to work within the function
  # Replace all instances of global variables with local variables
  # Example adjustment:
  
  # Check if 'FINAL_ROUTE_DIRECTION' is not in 'APC_DATA'
  if (!"FINAL_ROUTE_DIRECTION" %in% colnames(APC_DATA)) {
    # Create 'NAMES' data frame by counting occurrences in 'OD'
    NAMES <- OD %>%
      count(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION) %>%
      select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION)
    
    # Check if 'ROUTE_SURVEY' already exists in 'APC_DATA'
    if ("ROUTE_SURVEY" %in% colnames(APC_DATA)) {
      # 'ROUTE_SURVEY' exists; skip renaming
      message("'ROUTE_SURVEY' already exists in 'APC_DATA'. Skipping renaming step.")
      
      APC_DATA <- APC_DATA %>%
        select(-any_of("X")) %>%  # Remove 'X' column if it exists
        rename_with(~ str_remove_all(.x, "X"), .cols = everything()) %>%
        left_join(NAMES, by = "ROUTE_SURVEY") %>%
        select(
          ROUTE_SURVEY,
          Segment = SEGMENT,  # Ensure 'Segment' column exists, rename if necessary
          FINAL_ROUTE_DIRECTION,
          any_of(ends_with('_ON')),
          any_of(ends_with('_OFF'))
        )
    } else {
      # 'ROUTE_SURVEY' does not exist; perform renaming
      message("'ROUTE_SURVEY' does not exist in 'APC_DATA'. Performing renaming step.")
      
      APC_DATA <- APC_DATA %>%
        rename(ROUTE_SURVEY = ETC_ROUTE_ID) %>%
        select(-any_of("X")) %>%  # Remove 'X' column if it exists
        rename_with(~ str_remove_all(.x, "X"), .cols = everything()) %>%
        left_join(NAMES, by = "ROUTE_SURVEY") %>%
        select(
          ROUTE_SURVEY,
          Segment = SEGMENT,  # Rename 'SEGMENT' to 'Segment'
          FINAL_ROUTE_DIRECTION,
          any_of(ends_with('_ON')),
          any_of(ends_with('_OFF'))
        )
    }
  }
  
  APC_DATA <- APC_DATA %>%
    mutate(FINAL_ROUTE_DIRECTION = stri_trans_general(FINAL_ROUTE_DIRECTION, "latin-ascii"))
  
  num_on_vars <- APC_DATA %>%
    select(ends_with('_ON')) %>%
    ncol()
  
  route<-APC_DATA %>% count(FINAL_ROUTE_DIRECTION) %>% select(1) %>% 
    as_vector() %>% rep(num_on_vars)
  
  route<- route %>% as_tibble() %>% arrange(value)%>% as_vector()
  
  
  # Get the '_ON' variable names and extract their numbers
  on_var_numbers <- APC_DATA %>%
    select(ends_with('_ON')) %>%
    names() %>%
    str_remove("_ON") %>%   # Remove '_ON' from the names
    as.integer() %>%        # Convert the remaining part to integers
    sort()                  # Sort the numbers
  
  # Get the number of unique 'FINAL_ROUTE_DIRECTION'
  num_routes <- APC_DATA %>%
    distinct(FINAL_ROUTE_DIRECTION) %>%
    nrow()
  
  # Generate the 'time' vector
  time <- rep(on_var_numbers, num_routes)
  
  period_values <- paste0(on_var_numbers, "_")
  
  period <- rep(period_values, num_routes)
  
  table<-paste(route,time)
  
  missings = data.frame()
  
  for(i in 1:length(table)) { 
    
    tryCatch({
      
      O2O1 <- O2O %>% filter(FINAL_ROUTE_DIRECTION == route[i] & TIME_PERIOD == time[i])
      
      OD1<-OD%>% filter(FINAL_ROUTE_DIRECTION == route[i]	& TIME_PERIOD ==time[i]) %>% select(5,6)%>% 
        
        rename(Boarding =BOARDING_SEG, Alighting=ALIGHTING_SEG)
      
      APC1 <- APC_DATA %>% filter(FINAL_ROUTE_DIRECTION == route[i]
      ) %>% select(3, starts_with(period[i])) %>%
        rename_at(vars(matches("ON")), ~sub("[0-9]_ON", "Boarding", .)) %>%
        rename_at(vars(matches("OFF")), ~sub("[0-9]_OFF", "Alighting", .)) %>% 
        summarize(B=sum(Boarding),A=sum(Alighting)) %>% mutate(AB=A+B)
      
      
      if (nrow(OD1) == 0 && nrow(O2O1) == 0 && APC1$AB != 0) {
        # Create a tibble with FINAL_ROUTE_DIRECTION and TIME_PERIOD
        FINAL_ROUTE_DIRECTION <- route[i]
        TIME_PERIOD <- time[i]
        my_tibble <- tibble(FINAL_ROUTE_DIRECTION, TIME_PERIOD)
        # Append the tibble to the "missings" data frame
        missings <- rbind(missings, my_tibble)
      } else {
        # Stop the code with an error message
        stop("OD1 or O2O1 is not empty")
      }
      
      print(table[i])
      
    }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
    
  }
  
  missings2 <- data.frame()
  
  for(i in 1:length(table)) { 
    
    tryCatch({
      
      O2O1 <- O2O %>% filter(FINAL_ROUTE_DIRECTION == route[i] & TIME_PERIOD == time[i])
      
      OD1<-OD%>% filter(FINAL_ROUTE_DIRECTION == route[i]	& TIME_PERIOD ==time[i]) %>% select(5,6)%>% 
        rename(Boarding =BOARDING_SEG, Alighting=ALIGHTING_SEG)
      
      APC1 <- APC_DATA %>% filter(FINAL_ROUTE_DIRECTION == route[i]
      ) %>% select(3, starts_with(period[i])) %>%
        rename_at(vars(matches("ON")), ~sub("[0-9]_ON", "Boarding", .)) %>%
        rename_at(vars(matches("OFF")), ~sub("[0-9]_OFF", "Alighting", .)) %>% 
        summarize(B=sum(Boarding),A=sum(Alighting)) %>% mutate(AB=A+B)
      
      
      
      if (nrow(OD1) == 0 && nrow(O2O1) == 0 && APC1$AB == 0) {
        FINAL_ROUTE_DIRECTION <- route[i]
        TIME_PERIOD <- time[i]
        my_tibble <- tibble(FINAL_ROUTE_DIRECTION, TIME_PERIOD)
        missings2 <- rbind(missings2, my_tibble)
      } else {
        stop("OD1 or O2O1 is not empty, or APF is not zero")
      }
      
      print(table[i])
      
    }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
    
  }
  
  missings3 <- data.frame()
  
  for(i in 1:length(table)) { 
    
    tryCatch({
      
      O2O1 <- O2O %>% filter(FINAL_ROUTE_DIRECTION == route[i] & TIME_PERIOD == time[i])
      
      OD1<-OD%>% filter(FINAL_ROUTE_DIRECTION == route[i]	& TIME_PERIOD ==time[i]) %>% select(5,6)%>% 
        rename(Boarding =BOARDING_SEG, Alighting=ALIGHTING_SEG)
      
      APC1 <- APC_DATA %>% filter(FINAL_ROUTE_DIRECTION == route[i]
      ) %>% select(3, starts_with(period[i])) %>%
        rename_at(vars(matches("ON")), ~sub("[0-9]_ON", "Boarding", .)) %>%
        rename_at(vars(matches("OFF")), ~sub("[0-9]_OFF", "Alighting", .)) %>% 
        summarize(B=sum(Boarding),A=sum(Alighting)) %>% mutate(AB=A+B)
      
      
      if (nrow(OD1) != 0 && nrow(O2O1) == 0 && APC1$AB == 0) {
        FINAL_ROUTE_DIRECTION <- route[i]
        TIME_PERIOD <- time[i]
        my_tibble <- tibble(FINAL_ROUTE_DIRECTION, TIME_PERIOD)
        missings3 <- rbind(missings3, my_tibble)
      } else {
        stop("OD1 is empty or APC1 is not  zero")
      }
      
      print(table[i])
      
    }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
    
  }
  
  if (exists("missings") && nrow(missings) > 0) {
    y <- APC_DATA %>%
      full_join(missings) %>%
     mutate(TIME_PERIOD = ifelse(is.na(TIME_PERIOD), 0, TIME_PERIOD))
  }
  
  shift_values <- function(x_values, x_ON_values, x_OFF_values, x_names, on_names, off_names) {
    n <- length(x_values)
    
    for (i in seq_len(n)) {
      if (is.na(x_values[i])) {
        shifted <- FALSE
        
        # Try to shift to the next non-NA x_j where j > i
        if (i < n) {
          for (j in (i + 1):n) {
            if (!is.na(x_values[j])) {
              x_ON_values[j] <- x_ON_values[j] + x_ON_values[i]
              x_OFF_values[j] <- x_OFF_values[j] + x_OFF_values[i]
              shifted <- TRUE
              break
            }
          }
        }
        
        # If not shifted, try to shift to a previous non-NA x_j where j < i
        if (!shifted && i > 1) {
          for (j in (i - 1):1) {
            if (!is.na(x_values[j])) {
              x_ON_values[j] <- x_ON_values[j] + x_ON_values[i]
              x_OFF_values[j] <- x_OFF_values[j] + x_OFF_values[i]
              shifted <- TRUE
              break
            }
          }
        }
        
        # Set the ON and OFF counts of the current x_i to zero after shifting
        x_ON_values[i] <- 0
        x_OFF_values[i] <- 0
      }
    }
    
    # Assign names to the vectors
    names(x_values) <- x_names
    names(x_ON_values) <- on_names
    names(x_OFF_values) <- off_names
    
    # Create data frame
    result <- data.frame(
      as.list(x_values),
      as.list(x_ON_values),
      as.list(x_OFF_values)
    )
    
    return(result)
  }
  
 if (exists("y")) {
    # 'y' exists; run the code to create 'yyyy'
    message("Object 'y' exists. Running the code to create 'yyyy'.")
    
    yyyy <- OD %>%
     count(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
      pivot_wider(names_from = TIME_PERIOD, values_from = n) %>%
    full_join(y, by = "FINAL_ROUTE_DIRECTION") %>% 
      select(-any_of("TIME_PERIOD")) %>% 
      distinct() %>% 
     filter(!is.na(FINAL_ROUTE_DIRECTION))
    
  } else {
    # 'y' does not exist; skip creating 'yyyy'
    message("Object 'y' does not exist. Skipping the creation of 'yyyy'.")
    
    # Optionally, you can assign 'yyyy' as NULL or an empty data frame
     yyyy <- data.frame()
  }
  
  
  if (exists("yyyy")) {
    # 'yyyy' exists; run the code
    message("Object 'yyyy' exists. Running the code.")
    
    # Step 1: Identify the 'x', 'ON', and 'OFF' columns dynamically
    x_columns <- yyyy %>%
      select(matches("^\\d+$")) %>%  # Select columns where names are numbers
      names()
    
    on_columns <- yyyy %>%
      select(ends_with("_ON")) %>%
      names()
    
    off_columns <- yyyy %>%
      select(ends_with("_OFF")) %>%
      names()
    
    # Ensure the columns are sorted in order
    x_columns <- sort(x_columns)
    on_columns <- sort(on_columns)
    off_columns <- sort(off_columns)
    
    # Step 2: Apply the function to your data
    xxxx <- yyyy %>%
      rowwise() %>%
      mutate(
        shifted_values = list(
          shift_values(
            x_values = as.numeric(unlist(across(all_of(x_columns)))),
            x_ON_values = as.numeric(unlist(across(all_of(on_columns)))),
            x_OFF_values = as.numeric(unlist(across(all_of(off_columns)))),
            x_names = x_columns,
            on_names = on_columns,
            off_names = off_columns
          )
        )
      ) %>%
      unnest(shifted_values) %>%
      ungroup() %>%
      select(-all_of(c(x_columns, on_columns, off_columns)))
    
  } else {
    # 'yyyy' does not exist; skip running the code
    message("Object 'yyyy' does not exist. Skipping the code.")
    
    # Optionally, assign 'xxxx' as NULL or an empty data frame
    # to prevent errors in subsequent code
    xxxx <- data.frame()
  }
  
  M<-missings3 %>% mutate(RWR =1)
  
  
  M2 <- APC_DATA%>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarize(
      across(
        ends_with("_ON"),
        sum,
        .names = "{str_remove(.col, '_ON')}"
      )
    ) %>%
    pivot_longer(
      cols = -FINAL_ROUTE_DIRECTION,
      names_to = "TIME_PERIOD",
      values_to = "ON_COUNT"
    ) %>%
    mutate(TIME_PERIOD = as.numeric(TIME_PERIOD))
  
  
  if (nrow(M) > 0) {
    # M is not empty
    OD_intermediate <- OD %>%
      full_join(M) %>%
      full_join(M2)
  } else {
    # M is empty
    OD_intermediate <- OD %>%
      full_join(M2) %>%
      mutate(RWR = NA)
  }
  
  OD_processed <- OD_intermediate %>%
    mutate(case = ifelse(ON_COUNT == 0, 1, 0)) %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    summarise(
      case_count = sum(case, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = TIME_PERIOD,
      values_from = case_count,
      names_prefix = "case"
    ) %>%
    mutate(across(starts_with("case"), ~ replace_na(., 0)))
  
  update_time_period <- function(data) {
    # Identify all 'case' columns dynamically
    case_columns <- names(data)[str_detect(names(data), "^case\\d+$")]
    
    # Extract the numeric part of the 'case' columns to get time periods
    time_periods <- as.integer(str_extract(case_columns, "\\d+"))
    
    # Sort the time periods
    time_periods <- sort(time_periods)
    
    # Exclude 'case1' if necessary
    case_columns_excl1 <- case_columns[case_columns != "case1"]
    time_periods_excl1 <- time_periods[time_periods != 1]
    
    data <- data %>%
      rowwise() %>%
      mutate(
        sum_cases_gt_zero = sum(c_across(all_of(case_columns_excl1)) > 0),
        TIME_PERIOD = ifelse(
          RWR == 1 & sum_cases_gt_zero == 1,
          {
            # Find the 'case' column where case > 0
            matching_case <- case_columns_excl1[which(c_across(all_of(case_columns_excl1)) > 0)]
            # Extract the time period number from the matching 'case' column
            as.integer(str_extract(matching_case, "\\d+"))
          },
          ifelse(
            RWR == 1,
            {
              # Adjust TIME_PERIOD to the next available period with case > 0
              future_periods <- time_periods[time_periods > TIME_PERIOD]
              next_period <- future_periods[which(c_across(all_of(paste0("case", future_periods))) > 0)][1]
              if (!is.na(next_period)) {
                next_period
              } else {
                # If no future period, check previous periods
                previous_periods <- time_periods[time_periods < TIME_PERIOD]
                prev_period <- previous_periods[which(c_across(all_of(paste0("case", previous_periods))) > 0)][1]
                if (!is.na(prev_period)) prev_period else TIME_PERIOD
              }
            },
            TIME_PERIOD  # Else, keep TIME_PERIOD as is
          )
        )
      ) %>%
      ungroup()
    
    return(data)
  }
  
  # Check if 'ROUTE_SURVEY' exists
  if ("ROUTE_SURVEY" %in% colnames(APC_DATA)) {
    # 'ROUTE_SURVEY' exists; do nothing
    message("Column 'ROUTE_SURVEY' already exists. No action taken.")
  } else if ("ROUTE_SURVEYED" %in% colnames(APC_DATA)) {
    # 'ROUTE_SURVEYED' exists; rename it to 'ROUTE_SURVEY'
    APC_DATA <- APC_DATA %>%
      rename(ROUTE_SURVEY = ROUTE_SURVEYED)
    message("Column 'ROUTE_SURVEYED' has been renamed to 'ROUTE_SURVEY'.")
  } else {
    # Neither 'ROUTE_SURVEY' nor 'ROUTE_SURVEYED' exists; handle accordingly
    message("Neither 'ROUTE_SURVEY' nor 'ROUTE_SURVEYED' columns exist in APC_DATA.")
  }
  
  APC_DATA2_selected <- APC_DATA %>% 
    select(
      ROUTE_SURVEY,
      FINAL_ROUTE_DIRECTION,
      Segment,
      ends_with("_ON"),
      ends_with("_OFF")
    )
  
  # Arrange '_ON' columns in ascending numerical order
  on_columns <- names(APC_DATA2_selected)[str_detect(names(APC_DATA2_selected), "_ON$")]
  on_numbers <- as.numeric(str_extract(on_columns, "\\d+"))
  sorted_on_columns <- on_columns[order(on_numbers)]
  
  # Arrange '_OFF' columns in ascending numerical order
  off_columns <- names(APC_DATA2_selected)[str_detect(names(APC_DATA2_selected), "_OFF$")]
  off_numbers <- as.numeric(str_extract(off_columns, "\\d+"))
  sorted_off_columns <- off_columns[order(off_numbers)]
  
  # Reorder the data frame columns
  APC_DATA2 <- APC_DATA2_selected %>% 
    select(
      ROUTE_SURVEY,
      FINAL_ROUTE_DIRECTION,
      Segment,
      all_of(sorted_on_columns),
      all_of(sorted_off_columns)
    )
  
#  APC_DATA2 <- xxxx %>%
 # select(ROUTE_SURVEY,FINAL_ROUTE_DIRECTION, Segment,
  #       matches("^X\\d+_ON$"), matches("^X\\d+_OFF$")) %>%
  #  rename_with(~ sub("^X", "", .x)) %>%  # X1_ON -> 1_ON, X4_OFF -> 4_OFF
   # arrange(FINAL_ROUTE_DIRECTION, ROUTE_SURVEY, Segment)
  
  # View the result
  print(APC_DATA2)
  

  OD<-OD %>% filter(!is.na(BOARDING_SEG)) %>% 
    filter(!is.na(ALIGHTING_SEG))#%>% 
    #distinct() #%>% 
  
  IPF <- data.frame()
  
  # Check if O2O is not empty
  if (nrow(O2O) > 0) {
    # O2O is not empty
    # Loop over each route and time period
    for(i in 1:length(table)) { 
      tryCatch({
        ################
        # Filter O2O1 for the current route and time period
        O2O1 <- O2O %>%
          filter(FINAL_ROUTE_DIRECTION == route[i], TIME_PERIOD == time[i]) %>%
          select(BOARDING_SEG, ALIGHTING_SEG) %>%
          rename(Boarding = BOARDING_SEG, Alighting = ALIGHTING_SEG)
        
        # Dynamically select '_ON' and '_OFF' columns from APC_DATA2
        APC1 <- APC_DATA2 %>%
          filter(FINAL_ROUTE_DIRECTION == route[i]) %>%
          select(Segment, ends_with("_ON"), ends_with("_OFF"))
        
        # Arrange '_ON' and '_OFF' columns in ascending order
        # Identify '_ON' and '_OFF' columns
        on_columns <- names(APC1)[str_detect(names(APC1), "_ON$")]
        off_columns <- names(APC1)[str_detect(names(APC1), "_OFF$")]
        
        # Extract period numbers and sort columns
        on_periods <- as.numeric(str_extract(on_columns, "\\d+"))
        off_periods <- as.numeric(str_extract(off_columns, "\\d+"))
        
        sorted_on_columns <- on_columns[order(on_periods)]
        sorted_off_columns <- off_columns[order(off_periods)]
        
        # Reorder APC1 columns
        APC1 <- APC1 %>%
          select(Segment, all_of(sorted_on_columns), all_of(sorted_off_columns))
        
        # Select the appropriate period's data
        period_index <- which(on_periods == as.numeric(time[i]))
        if (length(period_index) == 0) {
          stop("Time period not found in '_ON' columns for route ", route[i])
        }
        
        # Rename the selected '_ON' and '_OFF' columns to 'Boarding' and 'Alighting'
        Boarding <- APC1 %>%
          select(Segment, sorted_on_columns[period_index]) %>%
          rename(Boarding = sorted_on_columns[period_index])
        
        Alighting <- APC1 %>%
          select(Segment, sorted_off_columns[period_index]) %>%
          rename(Alighting = sorted_off_columns[period_index])
        
        # Pivot to wide format
        A1 <- Boarding %>%
          pivot_wider(names_from = Segment, values_from = Boarding)
        
        A2 <- Alighting %>%
          pivot_wider(names_from = Segment, values_from = Alighting)
        
        # Create targets list for IPU
        targets <- list()
        targets$Boarding <- A1
        targets$Alighting <- A2
        
        if (nrow(O2O1) == 0) {
          stop("O2O1 is empty")
        }
        
        # Initialize error handling variables
        error <- c()
        result <- NULL
        counter <- 0  
        
        # Run the IPU algorithm with error handling
        while (TRUE) {
          if (counter >= 100) {
            stop("Maximum number of iterations reached.")
          }
          
          result <- tryCatch({
            ipu(O2O1, targets)
          }, error = function(e) {
            error <<- e$message
            NULL
          })
          
          if (!is.null(result)) {
            result1 <- result$weight_tbl
            break
          } else {
            if (grepl("Alighting", error)) {
              category_number <- str_extract(error, "Alighting category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Alighting <- targets$Alighting %>%
                select(-contains(category_number))
            } else if (grepl("Boarding", error)) {
              category_number <- str_extract(error, "Boarding category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Boarding <- targets$Boarding %>%
                select(-contains(category_number))
            } else {
              stop("Unknown error occurred: ", error)
            }
          }
          
          counter <- counter + 1  
          error <- c()  
        }
        
        if (is.null(result)) {
          stop("Unable to generate a valid result. Please check the input data.")
        }
        
        ##############################################
        
        # Create weighted table from the IPU result
        my_wtd_table <- wtd.table(x = result1$Boarding, y = result1$Alighting, weights = result1$weight)
        long2 <- as.data.frame.table(my_wtd_table)
        tabla6 <- long2 %>%
          rename(Boarding = Var1, Alighting = Var2, Ridership = Freq)
        
        # Ensure all combinations are represented
        categoriesC <- unique(APC1$Segment)
        # Convert categories to integers
        categoriesC <- as.integer(categoriesC)
        categoriesB <- as.integer(as.character(unique(tabla6$Boarding)))
        categoriesA <- as.integer(as.character(unique(tabla6$Alighting)))
        
        tabla6 <- tabla6 %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting)))
        
        # Create all possible combinations
        all_combinations <- expand.grid(Boarding = categoriesC, Alighting = categoriesC)
        
        
        # Merge to include missing combinations
        tabla6 <- all_combinations %>%
          left_join(tabla6, by = c("Boarding", "Alighting")) %>%
          arrange(Boarding, Alighting)
        
        ##########################################
        
        # Process OD1 and create tabla7.1
        OD1 <- OD %>%
          filter(FINAL_ROUTE_DIRECTION == route[i], TIME_PERIOD == time[i]) %>%
          select(BOARDING_SEG, ALIGHTING_SEG) %>%
          rename(Boarding = BOARDING_SEG, Alighting = ALIGHTING_SEG)
        
        tabla7 <- table(OD1$Boarding, OD1$Alighting)
        long <- as.data.frame.table(tabla7)
        tabla7.1 <- long %>%
          rename(Boarding = Var1, Alighting = Var2, Count = Freq) %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )
        
        ####################################
        
        # Perform the join and compute weights
        tabla6 <- tabla6 %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )
        
        # Modify 'tabla7.1' creation to prevent factors
        tabla7.1 <- as.data.frame.table(tabla7, stringsAsFactors = FALSE) %>%
          rename(Boarding = Var1, Alighting = Var2, Count = Freq) %>%
          mutate(
            Boarding = as.integer(Boarding),
            Alighting = as.integer(Alighting)
          )
        
        # Verify data types before join
        cat("Data types before join (Iteration ", i, "):\n")
        cat("tabla6$Boarding:", class(tabla6$Boarding), "\n")
        cat("tabla7.1$Boarding:", class(tabla7.1$Boarding), "\n")
        
        # Perform the join
        final <- tabla6 %>%
          full_join(tabla7.1, by = c("Boarding", "Alighting")) %>%
          mutate(
            WEIGHT = Ridership / Count,
            route = route[i],
            time = time[i],
            table = table[i]
          )
        
        # Append the result to IPF
        IPF <- bind_rows(IPF, final)
        
        print(table[i])
        
      }, error = function(e) {
        cat("ERROR :", conditionMessage(e), "\n")
      })
    }
    
    # Prepare MATCH data frame
    MATCH <- OD %>%
      select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION) %>%
      filter(!is.na(ROUTE_SURVEY))
    
    # Process IPF data frame
    IPF <- IPF %>%
      rename(
        FINAL_ROUTE_DIRECTION = route,
        TIME_PERIOD = time,
        BOARDING_SEG = Boarding,
        ALIGHTING_SEG = Alighting
      ) %>%
      inner_join(MATCH, by = c("FINAL_ROUTE_DIRECTION")) %>%
      select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION, TIME_PERIOD, everything()) %>%
      distinct()
    
    # Process q and q2
    q <- IPF %>%
      mutate(table = paste(FINAL_ROUTE_DIRECTION, TIME_PERIOD)) %>%
      count(table) %>%
      select(table) %>%
      pull()
    
    q2 <- table %>%
      as_tibble() %>%
      filter(!value %in% q) %>%
      pull()
    
    q2 <- tibble(value = q2) %>%
      mutate(
        FINAL_ROUTE_DIRECTION = sub(" \\d+$", "", value),
        TIME_PERIOD = sub("^.+\\s", "", value)
      ) %>%
      mutate(PERIOD = paste0(TIME_PERIOD, "_"))
    
    route2 <- q2 %>% pull(FINAL_ROUTE_DIRECTION)
    time2 <- q2 %>% pull(TIME_PERIOD)
    period2 <- q2 %>% pull(PERIOD)
    table2 <- q2 %>% pull(value)
    
    # Initialize IPF2 data frame
    IPF2 <- data.frame()
    
    # Loop over each route and time period in q2
    for(i in 1:length(table2)) { 
      tryCatch({
        # Process OD1
        OD1 <- OD %>%
          filter(FINAL_ROUTE_DIRECTION == route2[i], TIME_PERIOD == time2[i]) %>%
          select(BOARDING_SEG, ALIGHTING_SEG) %>%
          rename(Boarding = BOARDING_SEG, Alighting = ALIGHTING_SEG)
        
        # Dynamically select '_ON' and '_OFF' columns
        APC1 <- APC_DATA2 %>%
          filter(FINAL_ROUTE_DIRECTION == route2[i]) %>%
          select(Segment, ends_with("_ON"), ends_with("_OFF"))
        
        # Arrange '_ON' and '_OFF' columns in ascending order
        on_columns <- names(APC1)[str_detect(names(APC1), "_ON$")]
        off_columns <- names(APC1)[str_detect(names(APC1), "_OFF$")]
        
        on_periods <- as.numeric(str_extract(on_columns, "\\d+"))
        off_periods <- as.numeric(str_extract(off_columns, "\\d+"))
        
        sorted_on_columns <- on_columns[order(on_periods)]
        sorted_off_columns <- off_columns[order(off_periods)]
        
        APC1 <- APC1 %>%
          select(Segment, all_of(sorted_on_columns), all_of(sorted_off_columns))
        
        # Select the appropriate period's data
        period_index <- which(on_periods == as.numeric(time2[i]))
        if (length(period_index) == 0) {
          stop("Time period not found in '_ON' columns for route ", route2[i])
        }
        
        Boarding <- APC1 %>%
          select(Segment, sorted_on_columns[period_index]) %>%
          rename(Boarding = sorted_on_columns[period_index])
        
        Alighting <- APC1 %>%
          select(Segment, sorted_off_columns[period_index]) %>%
          rename(Alighting = sorted_off_columns[period_index])
        
        # Pivot to wide format
        A1 <- Boarding %>%
          pivot_wider(names_from = Segment, values_from = Boarding)
        
        A2 <- Alighting %>%
          pivot_wider(names_from = Segment, values_from = Alighting)
        
        targets <- list()
        targets$Boarding <- A1
        targets$Alighting <- A2
        
        ##########################
        if (nrow(OD1) == 0) {
          stop("OD1 is empty")
        }
        
        error <- c()
        result <- NULL
        counter <- 0  
        
        while (TRUE) {
          if (counter >= 10) {
            stop("Maximum number of iterations reached.")
          }
          
          result <- tryCatch({
            ipu(OD1, targets)
          }, error = function(e) {
            error <<- e$message
            NULL
          })
          
          if (!is.null(result)) {
            result1 <- result$weight_tbl
            break
          } else {
            if (grepl("Alighting", error)) {
              category_number <- str_extract(error, "Alighting category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Alighting <- targets$Alighting %>%
                select(-contains(category_number))
            } else if (grepl("Boarding", error)) {
              category_number <- str_extract(error, "Boarding category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Boarding <- targets$Boarding %>%
                select(-contains(category_number))
            } else {
              stop("Unknown error occurred: ", error)
            }
          }
          
          counter <- counter + 1  
          error <- c()  
        }
        
        if (is.null(result)) {
          stop("Unable to generate a valid result. Please check the input data.")
        }
        
        ##############################################
        
        my_wtd_table <- wtd.table(x = result1$Boarding, y = result1$Alighting, weights = result1$weight)
        long2 <- as.data.frame.table(my_wtd_table)
        tabla6 <- long2 %>%
          rename(Boarding = Var1, Alighting = Var2, Ridership = Freq)
        
        categoriesC <- unique(APC1$Segment)
        categoriesC <- as.integer(categoriesC)
        
        tabla6 <- tabla6 %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )
        
        all_combinations <- expand.grid(Boarding = categoriesC, Alighting = categoriesC)
        
        tabla6 <- all_combinations %>%
          left_join(tabla6, by = c("Boarding", "Alighting")) %>%
          arrange(Boarding, Alighting)
        
        ##############
        
        tabla7 <- table(OD1$Boarding, OD1$Alighting)
        long <- as.data.frame.table(tabla7)
        tabla7.1 <- long %>%
          rename(Boarding = Var1, Alighting = Var2, Count = Freq) %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )
        
        final <- tabla6 %>%
          full_join(tabla7.1, by = c("Boarding", "Alighting")) %>%
          mutate(
            WEIGHT = Ridership / Count,
            route = route2[i],
            time = time2[i],
            table = table2[i]
          )
        
        IPF2 <- bind_rows(IPF2, final)
        
        print(table2[i])
        
      }, error = function(e) {
        cat("ERROR :", conditionMessage(e), "\n")
      })
    }
    
    # Combine IPF and IPF2
    IPF_final <- bind_rows(IPF, IPF2)
    
  } else {
    # O2O is empty
    # Adjust the variables accordingly
    q2 <- q
    route2 <- route
    time2 <- time
    period2 <- period
    table2 <- table
    IPF2 <- data.frame()
    
    for(i in 1:length(table2)) { 
      tryCatch({
        OD1 <- OD %>%
          filter(FINAL_ROUTE_DIRECTION == route2[i], TIME_PERIOD == time2[i]) %>%
          select(BOARDING_SEG, ALIGHTING_SEG) %>%
          rename(Boarding = BOARDING_SEG, Alighting = ALIGHTING_SEG)
        
        APC1 <- APC_DATA2 %>%
          filter(FINAL_ROUTE_DIRECTION == route2[i]) %>%
          select(Segment, ends_with("_ON"), ends_with("_OFF"))
        
        on_columns <- names(APC1)[str_detect(names(APC1), "_ON$")]
        off_columns <- names(APC1)[str_detect(names(APC1), "_OFF$")]
        
        on_periods <- as.numeric(str_extract(on_columns, "\\d+"))
        off_periods <- as.numeric(str_extract(off_columns, "\\d+"))
        
        sorted_on_columns <- on_columns[order(on_periods)]
        sorted_off_columns <- off_columns[order(off_periods)]
        
        APC1 <- APC1 %>%
          select(Segment, all_of(sorted_on_columns), all_of(sorted_off_columns))
        
        period_index <- which(on_periods == as.numeric(time2[i]))
        if (length(period_index) == 0) {
          stop("Time period not found in '_ON' columns for route ", route2[i])
        }
        
        Boarding <- APC1 %>%
          select(Segment, sorted_on_columns[period_index]) %>%
          rename(Boarding = sorted_on_columns[period_index])
        
        Alighting <- APC1 %>%
          select(Segment, sorted_off_columns[period_index]) %>%
          rename(Alighting = sorted_off_columns[period_index])
        
        A1 <- Boarding %>%
          pivot_wider(names_from = Segment, values_from = Boarding)
        
        A2 <- Alighting %>%
          pivot_wider(names_from = Segment, values_from = Alighting)
        
        targets <- list()
        targets$Boarding <- A1
        targets$Alighting <- A2
        
        ##########################
        if (nrow(OD1) == 0) {
          stop("OD1 is empty")
        }
        
        error <- c()
        result <- NULL
        counter <- 0  
        
        while (TRUE) {
          if (counter >= 10) {
            stop("Maximum number of iterations reached.")
          }
          
          result <- tryCatch({
            ipu(OD1, targets)
          }, error = function(e) {
            error <<- e$message
            NULL
          })
          
          if (!is.null(result)) {
            result1 <- result$weight_tbl
            break
          } else {
            if (grepl("Alighting", error)) {
              category_number <- str_extract(error, "Alighting category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Alighting <- targets$Alighting %>%
                select(-contains(category_number))
            } else if (grepl("Boarding", error)) {
              category_number <- str_extract(error, "Boarding category ([0-9]+)") %>%
                str_remove_all("[^[:digit:]]") %>%
                as.character()
              
              targets$Boarding <- targets$Boarding %>%
                select(-contains(category_number))
            }
          }
          
          counter <- counter + 1  
          error <- c()  
        }
        
        if (is.null(result)) {
          stop("Unable to generate a valid result. Please check the input data.")
        }
        
        ##############################################
        
        my_wtd_table <- wtd.table(x = result1$Boarding, y = result1$Alighting, weights = result1$weight)
        long2 <- as.data.frame.table(my_wtd_table)
        tabla6 <- long2 %>%
          rename(Boarding = Var1, Alighting = Var2, Ridership = Freq)
        
        categoriesC <- unique(APC1$Segment)
        categoriesC <- as.integer(categoriesC)
        categoriesB <- as.integer(as.character(unique(tabla6$Boarding)))
        categoriesA <- as.integer(as.character(unique(tabla6$Alighting)))
        
        all_combinations <- expand.grid(Boarding = categoriesC, Alighting = categoriesC)
        
        
        tabla6 <- tabla6 %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )     
        
        tabla6 <- all_combinations %>%
          left_join(tabla6, by = c("Boarding", "Alighting")) %>%
          arrange(Boarding, Alighting)
        
        ##############
        
        tabla7 <- table(OD1$Boarding, OD1$Alighting)
        long <- as.data.frame.table(tabla7)
        tabla7.1 <- long %>%
          rename(Boarding = Var1, Alighting = Var2, Count = Freq) %>%
          mutate(
            Boarding = as.integer(as.character(Boarding)),
            Alighting = as.integer(as.character(Alighting))
          )
        
        
        
        # Modify 'tabla7.1' creation to prevent factors
        tabla7.1 <- as.data.frame.table(tabla7, stringsAsFactors = FALSE) %>%
          rename(Boarding = Var1, Alighting = Var2, Count = Freq) %>%
          mutate(
            Boarding = as.integer(Boarding),
            Alighting = as.integer(Alighting)
          )
        
        # Verify data types before join
        cat("Data types before join (Iteration ", i, "):\n")
        cat("tabla6$Boarding:", class(tabla6$Boarding), "\n")
        cat("tabla7.1$Boarding:", class(tabla7.1$Boarding), "\n")
        
        # Perform the join
        final <- tabla6 %>%
          full_join(tabla7.1, by = c("Boarding", "Alighting")) %>%
          mutate(
            WEIGHT = Ridership / Count,
            route = route2[i],
            time = time2[i],
            table = table2[i]
          )
        
        IPF2 <- bind_rows(IPF2, final)
        
        print(table2[i])
        
      }, error = function(e) {
        cat("ERROR :", conditionMessage(e), "\n")
      })
    }
    
    # IPF_final is just IPF2 in this case
    IPF_final <- IPF2
  }
  
  MATCH <- OD %>%
    select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION) %>%
    filter(!is.na(ROUTE_SURVEY)) %>%
    distinct()
  
  # If IPF exists, convert its 'FINAL_ROUTE_DIRECTION' to character
  if (exists("IPF") && nrow(IPF) > 0) {
    IPF$FINAL_ROUTE_DIRECTION <- as.character(IPF$FINAL_ROUTE_DIRECTION)
  }
  
  # If IPF exists, convert its 'FINAL_ROUTE_DIRECTION' to character
  if (exists("IPF") && nrow(IPF) > 0) {
    IPF$TIME_PERIOD <- as.character(IPF$TIME_PERIOD)
  }
  
  # Check if IPF is not empty
  # Check if IPF exists and is not empty
  if (exists("IPF") && nrow(IPF) > 0) {
    
    # Ensure IPF2 exists
    if (!exists("IPF2")) {
      stop("Error: 'IPF2' does not exist.")
    }
    
    # Check if IPF2 has zero rows
    if (nrow(IPF2) == 0) {
      # IPF2 is empty, assign merg2 <- IPF
      message("IPF2 is empty, assigning merg2 <- IPF.")
      merg2 <- IPF
    } else {
      # IPF2 is not empty, proceed with processing
      
      # Process IPF2
      IPF2 <- IPF2 %>%
        rename(
          FINAL_ROUTE_DIRECTION = route,
          TIME_PERIOD = time,
          BOARDING_SEG = Boarding,
          ALIGHTING_SEG = Alighting
        ) %>%
        mutate(FINAL_ROUTE_DIRECTION = as.character(FINAL_ROUTE_DIRECTION)) %>%
        inner_join(MATCH, by = "FINAL_ROUTE_DIRECTION") %>%
        select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION, TIME_PERIOD, everything()) %>%
        distinct()
      
      # Combine IPF and IPF2
      merg <- bind_rows(IPF, IPF2) %>%
        arrange(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
        distinct()
      
      # Assign to merg2
      merg2 <- merg
    }
    
  } else {
    # IPF is empty or doesn't exist
    
    # Ensure IPF2 exists
    if (!exists("IPF2")) {
      stop("Error: 'IPF2' does not exist.")
    }
    
    # Remove column 'X' from IPF2 if it exists
    if ("X" %in% colnames(IPF2)) {
      IPF2 <- IPF2 %>% select(-X)
    }
    
    # Process IPF2
    IPF2 <- IPF2 %>%
      rename(
        FINAL_ROUTE_DIRECTION = route,
        TIME_PERIOD = time,
        BOARDING_SEG = Boarding,
        ALIGHTING_SEG = Alighting
      ) %>%
      mutate(FINAL_ROUTE_DIRECTION = as.character(FINAL_ROUTE_DIRECTION)) %>%
      inner_join(MATCH, by = "FINAL_ROUTE_DIRECTION") %>%
      select(ROUTE_SURVEY, FINAL_ROUTE_DIRECTION, TIME_PERIOD, everything()) %>%
      distinct()
    
    # Since IPF is empty, assign merg2 <- IPF2
    merg2 <- IPF2
  }
  
  # Optional: Check if merg2 exists and has data
  if (exists("merg2") && nrow(merg2) > 0) {
    message("Successfully created 'merg2' with ", nrow(merg2), " rows.")
  } else {
    warning("'merg2' is empty.")
  }
  
  
  merg2<-merg2 %>% mutate(TIME_PERIOD=as.character(TIME_PERIOD))
  
  
  APC_COMP <- APC_DATA %>%
    mutate(APC = rowSums(select(., ends_with("_ON")), na.rm = TRUE)) %>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarize(APC = sum(APC, na.rm = TRUE))
  
  
  APC_BY_PERIOD <- APC_DATA2 %>%               # or APC_DATA2 if that's cleaner
    pivot_longer(
      cols        = ends_with("_ON"),         # boarding only; divide by 1 later
      names_to    = "TIME_PERIOD",
      names_pattern = "(\\d+)_ON",            # grabs the number before "_ON"
      values_to   = "Boarding"
    ) %>%
    mutate(TIME_PERIOD = as.character(TIME_PERIOD)) %>%   # match merg2 type
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    summarise(APC = sum(Boarding), .groups = "drop")
  
  
  diff <- merg2 %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    summarise(APC1 = sum(Ridership, na.rm = TRUE), .groups = "drop") %>%
    full_join(APC_BY_PERIOD,
              by = c("FINAL_ROUTE_DIRECTION", "TIME_PERIOD")) %>%
    mutate(diff = APC - APC1)
  
  
  merg3 <- merg2 %>%
    left_join(diff, by = c("FINAL_ROUTE_DIRECTION", "TIME_PERIOD")) %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%   #  ← key change
    mutate(
      num_rows     = sum(!is.na(Ridership) & Ridership != 0),
      diff_per_row = if_else(num_rows > 0, diff / num_rows, NA_real_),
      Ridership    = if_else(!is.na(Ridership) & Ridership != 0 &
                               !is.na(diff_per_row),
                             Ridership + diff_per_row,
                             Ridership)
    ) %>%
    ungroup()
  
  WEIGHT<-merg3 %>% select(ROUTE_SURVEY,TIME_PERIOD,BOARDING_SEG,ALIGHTING_SEG,Ridership) %>%
    mutate(TIME_PERIOD=as.character(TIME_PERIOD))
  
  OD<-OD %>% mutate(TIME_PERIOD=as.character(TIME_PERIOD),BOARDING_SEG=as.numeric(BOARDING_SEG),ALIGHTING_SEG=as.numeric(ALIGHTING_SEG))
  
  
  NEW_OD<-OD %>%
    mutate(TIME_PERIOD=as.character(TIME_PERIOD)) %>% 
    left_join(WEIGHT)
  
  APC_COMP <- APC_DATA %>%
    mutate(APC = rowSums(select(., ends_with("_ON")), na.rm = TRUE)) %>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarize(APC = sum(APC, na.rm = TRUE))
  
  diff<-NEW_OD %>% group_by(FINAL_ROUTE_DIRECTION) %>% summarize(OD_WEIGHT=sum(Ridership,na.rm = T)) %>% 
    full_join(APC_COMP) %>% 
    mutate(diff=(APC-OD_WEIGHT)) %>% mutate(big=ifelse(diff>=000.5,1,0)) %>% 
    filter(big==1) %>% 
    select(FINAL_ROUTE_DIRECTION,diff)
  
  route_gap <- NEW_OD %>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarise(OD_WEIGHT = sum(Ridership, na.rm = TRUE), .groups = "drop") %>%
    full_join(APC_COMP, by = "FINAL_ROUTE_DIRECTION") %>%
    mutate(route_diff = APC - OD_WEIGHT) %>%
    mutate(big = ifelse(route_diff >= 0.5, 1, 0)) %>%
    filter(big == 1) %>%
    select(FINAL_ROUTE_DIRECTION, route_diff) %>%
    distinct(FINAL_ROUTE_DIRECTION, .keep_all = TRUE)   # ensure 1 row per route
  
  # 2) Join and adjust ONLY non-NA, non-zero Ridership rows
  merg4 <- merg3 %>%
    left_join(route_gap, by = "FINAL_ROUTE_DIRECTION") %>%
    mutate(route_diff = coalesce(route_diff, 0)) %>%        # replace NA with 0 safely
    group_by(FINAL_ROUTE_DIRECTION) %>%
    mutate(
      diff_value   = first(route_diff),
      num_rows     = sum(!is.na(Ridership) & Ridership != 0),
      diff_per_row = if_else(num_rows > 0, diff_value / num_rows, NA_real_),
      Ridership    = if_else(!is.na(Ridership) & Ridership != 0 & !is.na(diff_per_row),
                             Ridership + diff_per_row,
                             Ridership)
    ) %>%
    ungroup() %>%
    select(-route_diff, -diff_value, -num_rows, -diff_per_row)
  
  # Step 1: Reshape APC_DATA2 to Long Format and Calculate Totals
  APC_long <- APC_DATA2 %>%
    # Pivot longer on all '_ON' and '_OFF' columns
    pivot_longer(
      cols = ends_with(c("_ON", "_OFF")),
      names_to = c("Time_Period", "Type"),
      names_pattern = "(.*)_(ON|OFF)$",
      values_to = "Count"
    ) %>%
    # Convert 'Time_Period' to numeric
    mutate(Time_Period = as.numeric(Time_Period))
  
  # Step 2: Calculate APC Totals per Route and Time Period
  balance2 <- APC_long %>%
    group_by(FINAL_ROUTE_DIRECTION, Time_Period) %>%
    summarize(APC = sum(Count) / 2, .groups = 'drop')  # Divided by 2 as per original code
  
  # Step 3: Calculate 'ALL' Total per Route
  total_all <- APC_long %>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarize(ALL = sum(Count) / 2, .groups = 'drop')
  
  # Step 4: Merge 'ALL' Totals into 'balance2'
  balance2 <- balance2 %>%
    left_join(total_all, by = "FINAL_ROUTE_DIRECTION")
  

  # Step 5: Rename and Prepare for Joining with 'merg2'
  balance2 <- balance2 %>%
    rename(TIME_PERIOD = Time_Period)
  
  # Ensure 'TIME_PERIOD' is numeric in both data frames
  balance2$TIME_PERIOD <- as.numeric(balance2$TIME_PERIOD)
  merg4$TIME_PERIOD <- as.numeric(merg4$TIME_PERIOD)
  
  merg4  <- merg4  %>% select(-APC)
  
  # Step 6: Join 'balance2' with 'merg2'
  balance2 <- balance2 %>%
    full_join(merg4, by = c("FINAL_ROUTE_DIRECTION", "TIME_PERIOD")) %>%
    mutate(
      Ridership = if_else(!is.na(Ridership) & !is.na(Count) & Ridership == 0 & Count == 0, NA_real_, Ridership),
      Count     = if_else(!is.na(Ridership) & !is.na(Count) & Ridership == 0 & Count == 0, NA_real_, Count))
  
  
  # Step 7: Compute Adjustments
  balance2 <- balance2 %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(
      APC2 = sum(Ridership, na.rm = TRUE),
      APCDIFF = APC - APC2,
      sig = ifelse(APCDIFF >= 0.05, 1, 0),
      num_NA = sum(!is.na(Ridership))
    ) %>%
    ungroup() %>%
    mutate(
      APCDIFF2 = APCDIFF / num_NA #,
     # Ridership = ifelse(sig == 1 & !is.na(Ridership), Ridership + APCDIFF2, Ridership)
    ) %>%
    select(-APCDIFF, -sig, -num_NA, -APC2)
  
  # 'balance2' now contains the adjusted ridership data
  
  
  # --- Robust handling for missings / missings2 / missings3 --------------------
  library(tibble)  # if not already loaded
  
  ensure_missing <- function(obj_name) {
    # Return an empty scaffold if object doesn't exist / isn't a df / has 0 cols
    if (!exists(obj_name, inherits = TRUE)) {
      return(tibble(FINAL_ROUTE_DIRECTION = character(), TIME_PERIOD = character()))
    }
    df <- get(obj_name, inherits = TRUE)
    if (!is.data.frame(df) || ncol(df) == 0) {
      return(tibble(FINAL_ROUTE_DIRECTION = character(), TIME_PERIOD = character()))
    }
    if (!"FINAL_ROUTE_DIRECTION" %in% names(df)) df$FINAL_ROUTE_DIRECTION <- character(nrow(df))
    if (!"TIME_PERIOD" %in% names(df))           df$TIME_PERIOD           <- character(nrow(df))
    df %>% transmute(
      FINAL_ROUTE_DIRECTION = as.character(FINAL_ROUTE_DIRECTION),
      TIME_PERIOD           = as.character(TIME_PERIOD)
    )
  }
  
  missings  <- ensure_missing("missings")
  missings2 <- ensure_missing("missings2")
  missings3 <- ensure_missing("missings3")
  
  # Build keys (character) — safe even if empty
  case1        <- missings  %>% mutate(table = paste(FINAL_ROUTE_DIRECTION, TIME_PERIOD)) %>% pull(table)
  case2        <- missings2 %>% mutate(table = paste(FINAL_ROUTE_DIRECTION, TIME_PERIOD)) %>% pull(table)
  case3        <- missings3 %>% mutate(table = paste(FINAL_ROUTE_DIRECTION, TIME_PERIOD)) %>% pull(table)
  routes_case3 <- missings3 %>% distinct(FINAL_ROUTE_DIRECTION) %>% pull(FINAL_ROUTE_DIRECTION)
  
  # Ensure WEIGHT exists so coalesce() works even if it wasn't joined
  if (!"WEIGHT" %in% names(balance2)) balance2$WEIGHT <- NA_real_
  
  # Apply filters/flags robustly
  balance2 <- balance2 %>%
    mutate(table = paste(FINAL_ROUTE_DIRECTION, as.character(TIME_PERIOD))) %>%
    { if (length(case1)) filter(., !table %in% case1) else . } %>%
    mutate(
      WEIGHT       = coalesce(WEIGHT, 0),
      WEIGHT       = if_else(table %in% case2, 0, WEIGHT),
      NO_0D_NO_APC = if_else(table %in% case2, 1L, 0L),
      RWR          = if_else(table %in% case3, 1L, 0L),
      RWR_ROUTE    = if_else(FINAL_ROUTE_DIRECTION %in% routes_case3, 1L, 0L)
    ) %>%
    select(-table)
  
  
  
  balance3 <- balance2 %>%
    mutate(
      weightfactor = if_else(is.na(Count) | Count == 0, NA_real_, Ridership / Count),
      weightfactor = if_else(is.nan(weightfactor) | is.infinite(weightfactor), NA_real_, weightfactor),
      original = weightfactor,
      samplingpercent = (100 / sampling) * 3  # or whatever your Shiny uses
    ) %>%
    mutate(
      weightfactor = if_else(!is.na(weightfactor) & weightfactor > samplingpercent, 1, weightfactor),
      weightfactor = as.numeric(format(weightfactor, scientific = FALSE, digits = 3)),
      NULL.VALUE = if_else((weightfactor == 1 | weightfactor == 0) & !is.na(Ridership) & Ridership != 0, 1, 0),
      NULL.VALUE = replace_na(NULL.VALUE, 1)
    ) %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(unstandard = sum(NULL.VALUE, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(id = row_number())
  
  
  x <- balance3 %>%
    arrange(id) %>%
    mutate(NO_0D_NO_APC = 0, RWR = 0, RWR_ROUTE = 0) %>%
    
    group_by(ALIGHTING_SEG, FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(newvalue = sum(Ridership, na.rm = TRUE) / sum(Count, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(inf = if_else(is.na(newvalue) | is.infinite(newvalue) | is.nan(newvalue), 1, 0)) %>%
    
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(suminf = sum(inf, na.rm = TRUE)) %>%
    ungroup() %>%
    
    group_by(BOARDING_SEG, FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(newvalue2 = sum(Ridership, na.rm = TRUE) / sum(Count, na.rm = TRUE)) %>%
    ungroup() %>%
    
    mutate(corrected2 = if_else(suminf > 0 & unstandard > 0, newvalue2, newvalue)) %>%
    mutate(inf2 = if_else(is.na(corrected2) | is.infinite(corrected2) | is.nan(corrected2), 1, 0)) %>%
    
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(
      newvalue3 = sum(Ridership, na.rm = TRUE) / sum(Count, na.rm = TRUE),
      suminf2   = sum(inf2, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    
    mutate(collapse = if_else(suminf2 > 0 & unstandard > 0, newvalue3, corrected2)) %>%
    
    # critical: keep undefined WEIGHT as NA when no OD denominator
    mutate(
      WEIGHT = as.numeric(WEIGHT),
      WEIGHT = if_else(is.na(Count) | Count == 0, NA_real_, WEIGHT),
      missings  = if_else(is.na(WEIGHT) | is.infinite(WEIGHT) | is.nan(WEIGHT), 1, 0)
    ) %>%
    group_by(FINAL_ROUTE_DIRECTION, TIME_PERIOD) %>%
    mutate(missings2 = sum(missings, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(collapse = if_else(missings2 == 0, WEIGHT, collapse)) %>%
    
    select(1:9, collapse, unstandard, newvalue, newvalue2, newvalue3,
           NO_0D_NO_APC, RWR, RWR_ROUTE)
  
  

  x3<-x %>%
    mutate(`needs human fixing`=ifelse(collapse==0|is.na(collapse)|collapse==Inf,1,0))
  
  x3<-x3 %>% filter(!is.na(ROUTE_SURVEY)) %>% 
    arrange(FINAL_ROUTE_DIRECTION,TIME_PERIOD) 
  
  # Define WEIGHT based on x3
  WEIGHT <- x3 %>% 
    select(ROUTE_SURVEY, TIME_PERIOD, BOARDING_SEG, ALIGHTING_SEG, collapse)
  
  OD<-OD %>% mutate(TIME_PERIOD=as.numeric(TIME_PERIOD))
  
  NEW_OD<-OD %>% 
    left_join(WEIGHT)
  
  APC_COMP <- APC_DATA %>%
    mutate(APC = rowSums(select(., ends_with("_ON")), na.rm = TRUE)) %>%
    group_by(FINAL_ROUTE_DIRECTION) %>%
    summarize(APC = sum(APC, na.rm = TRUE))
  
  # Compute DIFF2
  DIFF2 <- NEW_OD %>%
    group_by(FINAL_ROUTE_DIRECTION) %>% 
    summarize(OD_WEIGHT = sum(collapse, na.rm = TRUE)) %>%
    full_join(APC_COMP, by = "FINAL_ROUTE_DIRECTION") %>%
    mutate(diff = APC - OD_WEIGHT)
  
  
  # Return both x3 and WEIGHT as a list
  return(list(
    x3       = x3,
    WEIGHT   = WEIGHT,
    DIFF2    = DIFF2,
    xxxx     = xxxx,      # <-- Add this
    balance2 = balance2   # <-- And this
  ))
  
  }




# Define UI
ui <- fillPage(
  theme = shinytheme("darkly"),
  padding = 0,
  titlePanel("Data Processing Shiny App"),
  sidebarLayout(
    sidebarPanel(
      fileInput("fileAPC_DATA", "Upload APC_DATA File"),
      fileInput("fileOD", "Upload OD File"),
      fileInput("fileO2O", "Upload O2O File"),
      numericInput("sampling", "Enter Sampling Value:", value = 5, min = 1),
      actionButton("runButton", "Expand"),
      br(),  # Add some space
      downloadButton("downloadData", "Download Excel File")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Collapse", dataTableOutput("x3_table")),
        tabPanel("Od Weight", dataTableOutput("weight_table")),
        tabPanel("Od Weight Vs Sample Weight", dataTableOutput("diff2_table")),
        # NEW TABS BELOW
        tabPanel("APC_DATA (Uploaded)", dataTableOutput("APC_DATA_table")),
        tabPanel("APC_ADJUSTED", dataTableOutput("xxxx_table"))
        
      )
    )
  ))

# Define Server
server <- function(input, output) {
  # Reactive expressions to read uploaded files
  APC_DATA <- reactive({
    req(input$fileAPC_DATA)
    ext <- tools::file_ext(input$fileAPC_DATA$name)
    if (ext == "csv") {
      read_csv(input$fileAPC_DATA$datapath)
    } else if (ext %in% c("xls", "xlsx")) {
      read_excel(input$fileAPC_DATA$datapath)
    } else {
      showNotification("Unsupported file type for APC_DATA", type = "error")
      NULL
    }
  })
  
  OD <- reactive({
    req(input$fileOD)
    ext <- tools::file_ext(input$fileOD$name)
    if (ext == "csv") {
      read_csv(input$fileOD$datapath)
    } else if (ext %in% c("xls", "xlsx")) {
      read_excel(input$fileOD$datapath)
    } else {
      showNotification("Unsupported file type for OD", type = "error")
      NULL
    }
  })
  
  O2O <- reactive({
    req(input$fileO2O)
    ext <- tools::file_ext(input$fileO2O$name)
    if (ext == "csv") {
      read_csv(input$fileO2O$datapath)
    } else if (ext %in% c("xls", "xlsx")) {
      read_excel(input$fileO2O$datapath)
    } else {
      showNotification("Unsupported file type for O2O", type = "error")
      NULL
    }
  })
  
  # Event reactive expression to process data when the 'Expand' button is clicked
  data_results <- eventReactive(input$runButton, {
    req(APC_DATA(), OD(), O2O(), input$sampling)
    withProgress(message = 'Processing data...', value = 0, {
      process_data(APC_DATA(), OD(), O2O(), sampling = input$sampling)
    })
  })
  

  # Existing tables:
  output$x3_table <- renderDataTable({
    req(data_results())
    data_results()$x3
  })
  output$weight_table <- renderDataTable({
    req(data_results())
    data_results()$WEIGHT
  })
  output$diff2_table <- renderDataTable({
    req(data_results())
    data_results()$DIFF2
  })
  
  # NEW: Render xxxx
  output$xxxx_table <- renderDataTable({
    req(data_results())
    data_results()$xxxx
  })
  
  
  # NEW: Render the original APC_DATA that was uploaded
  output$APC_DATA_table <- renderDataTable({
    req(APC_DATA())
    APC_DATA()
  })
  
  output$downloadData <- downloadHandler(
    filename = function() {
      paste("data_results.xlsx")
    },
    content = function(file) {
      req(data_results())
      
      # Grab the data frames from data_results()
      x3_data        <- data_results()$x3
      WEIGHT_data    <- data_results()$WEIGHT
      DIFF2_data     <- data_results()$DIFF2
      
      # Must exist: otherwise do a check
      xxxx_data      <- data_results()$xxxx
      if (!is.data.frame(xxxx_data)) {
        xxxx_data <- data.frame(NOTE = "xxxx not created or not a data frame")
      }
      
      
      original_apc   <- APC_DATA()
      
      # Create the list of data frames
      data_list <- list(
        "APC_DATA"   = original_apc,
        "APC_DATA_adjusted"       = xxxx_data,
        "X3 Table"   = x3_data,
        "WEIGHT"     = WEIGHT_data,
        "DIFF2"      = DIFF2_data
      )
      
      # Must be all data frames or you'll get the same error
      writexl::write_xlsx(data_list, path = file)
    }
  )
}
# Run the app
shinyApp(ui = ui, server = server)

