# Hand-maintained name fixes for the legislature pipeline -- the ONE file to
# edit when new members arrive and a run stops with "unmatched names".
# (Moved from kentucky-political-data LEGISLATION/scraping-scripts/scraper.R
#  and LEGISLATION/analysis/leg_app_data.R; values unchanged.)
#
# How names flow:
#   1. Roll-call PDFs print surnames ("Carroll D", "Raque Adams"). The *_name_map
#      vectors turn multi-word / initialled names into single tokens so the
#      vote parser can split on capital letters.
#   2. vote_*_surname: bare surnames shared by a Representative and a Senator.
#   3. vote_name_fixes: tokens back to the roster spelling.
#   4. The roster's `name` ("K. Moser") minus the initial is matched to the
#      token; vote_id_overrides covers everyone that can't match that way.

# ---- 1. roll-call PDF tokens (regex = replacement) ----------------------------
senate_name_map <- c(
  "Carroll D"              = "Carroll_d",
  "Carroll J"              = "Carroll_j",
  "Raque Adams"            = "Raque_adams",
  "McGarvey"               = "Mcgarvey",
  "Harper Angel"           = "Harper_angel",
  "McDaniel"               = "Mcdaniel",
  "Nemes"                  = "Nemes_m",
  "Funke Frommeyer"        = "Funke_frommeyer",
  "Mays Bledsoe"           = "Mays_bledsoe",
  "Chambers\\s?Armstrong"  = "Chambers_armstrong"
)

house_name_map <- c(
  "DeCesare"               = "Decesare",
  "Lewis C"                = "Lewis_c",
  "McCool"                 = "Mccool",
  "McCoy"                  = "Mccoy",
  "Miller J"               = "Miller_j",
  "St\\. Onge"             = "St_onge",
  "Miller C"               = "Miller_c",
  "Lewis D"                = "Lewis_d",
  "Lewis S"                = "Lewis_s",
  "DuPlessis"              = "Duplessis",
  "Tackett Laferty"        = "Tacket_laferty",
  "Branham Clark"          = "Branham_clark",
  "Nemes"                  = "Nemes_j",
  "Huff R"                 = "Huff_r",
  "Huff T"                 = "Huff_t",
  "McPherson"              = "Mcpherson",
  "Kirk McCormick"         = "Kirk_mccormick",
  "Frazier Gordon"         = "Frazier",
  "Stevenson P"            = "Stevenson_p",
  "Stevenson C"            = "Stevenson_c",
  "Bratcher K\\."          = "Bratcher_k",
  "Bratcher S\\."          = "Bratcher_s",
  "Chester-Burton"         = "Chester_burton",
  "T\\.J\\."               = "Roberts"
)

# Vote-modification PDFs ("Senator Carroll D, Pass SB 1 ...")
alter_name_map <- c(
  "Carroll D"              = "Carroll_d",
  "Carroll J"              = "Carroll_j",
  "Raque Adams"            = "Raque_adams",
  "McGarvey"               = "Mcgarvey",
  "Harper Angel"           = "Harper_angel",
  "Harper"                 = "Harper_angel",
  "McDaniel"               = "Mcdaniel",
  "Brown G"                = "Brown_g",
  "Brown L"                = "Brown_l",
  "McCoy"                  = "Mccoy",
  "McCool"                 = "Mccool",
  "Miller J"               = "Miller_j",
  "St\\. Onge"             = "St_onge",
  "Miller C"               = "Miller_c",
  "DuPlessis"              = "Duplessis",
  "Tackett Laferty"        = "Tacket_laferty",
  "Branham Clark"          = "Branham_clark",
  "Lewis D"                = "Lewis_d",
  "Lewis S"                = "Lewis_s",
  "Huff R"                 = "Huff_r",
  "Huff T"                 = "Huff_t",
  "McPherson"              = "Mcpherson",
  "Kirk McCormick"         = "Kirk_mccormick",
  "Frazier Gordon"         = "Frazier",
  "Stevenson P"            = "Stevenson_p",
  "Stevenson C"            = "Stevenson_c",
  "Bratcher K\\."          = "Bratcher_k",
  "Bratcher S\\."          = "Bratcher_s",
  "Chester-Burton"         = "Chester_burton",
  "Funke Frommeyer"        = "Funke_frommeyer",
  "Mays Bledsoe"           = "Mays_bledsoe",
  "Chambers\\s?Armstrong"  = "Chambers_armstrong"
)

# ---- 2. surnames shared across chambers -> chamber-specific tokens ----------
vote_house_surname <- c(Harris = "Harris_c", Meredith = "Meredith_m", Thomas = "Thomas_w", Turner = "Turner_t",
                        Nemes = "Nemes_j", Smith = "Smith_t", Williams = "Williams_w", Wilson = "Wilson_n")
vote_senate_surname <- c(Harris = "Harris_e", Meredith = "Meredith_s", Thomas = "Thomas_r", Turner = "Turner_jo",
                         Nemes = "Nemes_m", Smith = "Smith_b", Williams = "Williams_g", Wilson = "Wilson_m")

# ---- 3. tokens back to roster spelling -------------------------------------
vote_name_fixes <- c(Raque_adams = "Adams", Mcgarvey = "McGarvey", Harper_angel = "Harper Angel",
                     Mcdaniel = "McDaniel", Mccoy = "McCoy", Mccool = "McCool", Duplessis = "DuPlessis",
                     Tacket_laferty = "Tackett Laferty", Branham_clark = "Branham Clark",
                     Mcpherson = "McPherson", Kirk_mccormick = "Kirk-McCormick")

# ---- 4. tokens -> legislator_id where the surname match can't work ----------
vote_id_overrides <- c(
  Carroll_d = 18, Carroll_j = 19, Brown_g = 10, Miller_j = 77, Miller_c = 76, Lewis_d = 158, Lewis_s = 159,
  Huff_r = 154, Huff_t = 155, Stewart = 168, Stivers = 118, Embry = 29, Harris_c = 43, Meredith_m = 72,
  Thomas_w = 122, Turner_t = 125, Harris_e = 43, Meredith_s = 73, Thomas_r = 121, Turner_j = 124,
  Nemes_j = 85, Nemes_m = 181, Johnson = 55, Stevenson_p = 200, Stevenson_c = 167, Smith_t = 199,
  Smith_b = 115, Gordon = 148, Turner_jo = 207, Bratcher_k = 9, Bratcher_s = 226, Chester_burton = 227,
  Mays_bledsoe = 214, Funke_frommeyer = 241, Williams_g = 235, Wilson_m = 135, Williams_w = 230,
  Wilson_n = 236, Chambers_armstrong = 244, Frazier = 148, Gooch = 37, Brown = 10, Lewis_c = 260
)

# ---- sponsors: LRC sponsor text -> roster `name` ---------------------------
sponsor_fixes <- c(`W. Reed` = "B. Reed", `J. Sims Jr` = "J. Sims", `G. Brown Jr` = "G. Brown",
                   `R. Benvenuti III` = "R. Benvenuti", `S. Wells` = "W. Wells", `DJ Johnson` = "DJ. Johnson",
                   `J. Turner` = "Jo. Turner", `R. Stivers II` = "R. Stivers", `D. Gordon` = "D. Frazier Gordon")
