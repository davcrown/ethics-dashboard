# Names and groupings used to tidy the crime log. Add new charge or location names here when the app
# reports them at startup; map coordinates are in data/location_coords.csv.

# Older log entries spell some places differently
location_aliases <- c(
  "Entrance 17" = "Entrance #17",
  "Siebel Servery" = "Seibel Servery",
  "Brian Patterson" = "Brian Patterson Complex",
  "RUMPAC" = "RUMPAC/Brockman Performing arts Center",
  "Gibbs Wellness" = "Rec Center"
)

# Broader groups for charges and locations, so plots stay readable across all semesters.
# Anything not listed (e.g. a new charge type in future data) falls into "Other".
charge_groups <- list(
  "Theft" = c("Theft", "Attempted Theft"),
  "Vehicle Crimes" = c("Unauthorized Use of a Motor Vehicle", "Burglary of a Motor Vehicle",
                       "Attempted Burglary of a Motor Vehicle", "Motor Vehicle Theft", "Theft Motor Vehicle",
                       "Theft from a Vehicle"),
  "Burglary" = c("Burglary"),
  "Fraud & Financial" = c("Fraud", "Credit Card Abuse", "Extortion", "Forgery Goverment Instrument / money",
                          "Possession of Fraudlent Identification", "Impersonating a Police Officer"),
  "Vandalism & Trespass" = c("Criminal Mischief", "Criminal Trespass", "Littering/Dumping"),
  "Traffic Offenses" = c("Failure to Stop and Give Information", "Failure to Stop and Render Aid",
                         "Driving While License is Invalid", "Failure to Maintain Financial Responsibility",
                         "Driving Without a License", "Expired Registration", "Driving Under the Influence",
                         "Driving While Intoxicated"),
  "Assault & Threats" = c("Assault", "Aggravated Assault", "Robbery", "Murder", "Terroristic Threat"),
  "Sexual Offenses" = c("Sex Offenses (Forcible)", "Sex Offenses (Non-Forcible)", "Sex Offenses (Fondling)",
                        "Sex Offenses (Rape)", "Indecent Exposure", "Prohibited Sexual Conduct", "Improper Photography"),
  "Harassment, Stalking & Hate" = c("Harassment", "Stalking", "Dating Violence", "Hate Crime", "Hate Incident", "Hazing"),
  "Alcohol & Drugs" = c("Public Intoxication", "Drug/Narcotic Violations", "Alcohol Violations"),
  "Warrants & Police Matters" = c("Warrants", "Evading Detention", "Failure to Identify", "Resisting Arrest",
                                  "Obstruct Police", "Interference With Public Duties"),
  "Other" = c("Disorderly Conduct", "Weapons Violations", "Fire")
)

location_groups <- list(
  "Residential Colleges" = c("Martel College", "Wiess College", "Baker College", "Sid Richardson College",
                             "Brown College", "Jones College", "Lovett College", "Hanszen College", "Duncan College",
                             "Will Rice College", "Chao College", "McMurtry College", "North Colleges"),
  "Other Rice Housing" = c("Rice Graduate Apartments", "Rice Village Apartments", "Shakespeare Apartments",
                           "Rice Village Townhomes", "Main Street Residence", "Unknown On Campus Residential"),
  "Parking Lots & Garages" = c("West Lot", "Greenbriar Lot", "South Colleges Lot", "North Colleges Lot", "North Lot",
                               "Central Campus Garage", "Lovett Lot", "North Annex Lot", "Lot 6", "South Stadium Lot",
                               "Moody Lot", "Campanile Lot", "Founder's Court Lot", "Greenbriar Annex Lot"),
  "Athletics & Recreation" = c("Rec Center", "Tudor Field House", "Rice Stadium", "Reckling Park",
                               "Brian Patterson Complex", "Track Stadium", "George R Brown Tennis", "Intramural Field"),
  "Academic Buildings" = c("Fondren Library", "Jesse H. Jones School", "A. P. Brown Hall", "Sewall Hall", "Duncan Hall",
                           "Keck Hall", "Brockman Engineering Building", "Abercrombie", "Anderson Hall", "Mudd Lab",
                           "Rayzor Hall", "Anderson Biology", "Space Sciences", "Dell Butcher Hall", "Humanities",
                           "Herring Hall", "Oshman Engineering", "Ryon Lab", "Kraft Hall", "Geology", "Baker Hall",
                           "George R. Brown Hall", "Herman Brown Hall", "Herzstein Hall", "Moody Center",
                           "RUMPAC/Brockman Performing arts Center", "McNair Hall", "Mech Lab", "Mechanical Engineering",
                           "Rice Media Center", "Hamman Hall", "Maxfield Hall", "Sarofim Hall",
                           "Virani Hall", "Lovett Hall", "Anderson Clarke", "Naval ROTC"),
  "Student Life & Dining" = c("Rice Memorial Center", "Willys Pub", "Brochstein Pavilion", "Valhalla", "West Servery",
                              "Seibel Servery", "South Servery", "North Servery", "Cohen House", "Student Health Services"),
  "Offices & Facilities" = c("Cambridge Building", "O'Connor Building", "Rice University Police", "Allen Center",
                             "Facilities & Engineering", "Housing and Dining", "Central Plant", "South Central Plant",
                             "Greenbriar Annex Building", "Greenbriar Building", "Post Office", "IBC Building-5615 Kirby",
                             "Morningside Building", "Huff House", "Wiess Presidents House", "Jones House",
                             "O Connor House", "Rice Child Care Center", "Rice Bikes Garage"),
  "Campus Grounds & Roads" = c("Laboratory Road", "Alumni Drive", "College Way", "Soft Sidewalk", "Academic Quad",
                               "Engineering Quad", "Founders Court Drive", "The Grove", "South Colleges Quad",
                               "Campanile Road", "Campus Perimeter", "Presidents Drive", "Turrell Skyscape",
                               "W. M. Rice Statue", "Tents"),
  # The Library Service Center is Fondren's off-site storage building at 11620 South Main
  "Off Campus" = c("Off Campus", "BRC", "Memorial Hermann Professional Building", "Library Service Center"),
  "Unknown Location" = c("Unknown On Campus Location", "Unknown Location")
)

# Dispositions. Older log copies used "Active"/"Inactive" for what is now "Open/Active"/"Suspended/Inactive",
# misspelled "Citiation", and ran the per-charge outcomes of multi-charge cases together
# (e.g. "Criminal Arrest County Citiation"). clean_dispositions() in
# data.R splits each value back into known outcomes, then:
#   - as many outcomes as the case has charges -> the nth outcome goes to the nth charge
#   - otherwise -> the most decisive outcome (earliest in this list) is kept
disposition_terms <- c(
  "Criminal Arrest" = "Criminal Arrest", "Cleared by Arrest" = "Cleared by Arrest",
  "Citation - Judicial Referral" = "Citation - Judicial Referral", "County Citiation" = "County Citation",
  "County Citation" = "County Citation", "City Citation" = "City Citation", "Judicial Referral" = "Judicial Referral",
  "Referred other jurisdiction" = "Referred other jurisdiction", "Referred by Internal Agency" = "Referred by Internal Agency",
  "Case Dismissed" = "Case Dismissed", "Unfounded" = "Unfounded", "Cleared by Referral" = "Cleared by Referral",
  "Cleared" = "Cleared", "Closed" = "Closed",
  "Suspended/Inactive" = "Suspended/Inactive", "Inactive" = "Suspended/Inactive",
  "Pending Investigation" = "Pending Investigation", "Open/Active" = "Open/Active", "Active" = "Open/Active"
)

outcome_groups <- list(
  "Arrest" = c("Criminal Arrest", "Cleared by Arrest"),
  "Citation" = c("County Citation", "City Citation", "Citation - Judicial Referral"),
  "Judicial Referral" = c("Judicial Referral"),
  "Referred to Another Agency" = c("Referred other jurisdiction"),
  "Referred by Internal Agency" = c("Referred by Internal Agency"),
  "Cleared / Closed" = c("Cleared", "Cleared by Referral", "Closed", "Case Dismissed"),
  "Unfounded" = c("Unfounded"),
  "Suspended / Inactive" = c("Suspended/Inactive"),
  "Open / Under Investigation" = c("Open/Active", "Pending Investigation"),
  "Not Listed" = character(0)
)
