# Get rid of incorrect IDs, these are just not meant to be in this database
# So these are manual removals that should be made
incorrect_ids <- c( # Plants but not anything related to breeding (n = 6)
                   "10932426", # Bouquet of cut flowers
                   "10767267", # Anticorrosion material produced from date palm tree waste
                   "11030509", # Biodegradable payment card with embedded plant seeds
                   "11443159", # '' same
                   "11187698", # infrared sensor using plant nanobiotics
                   "10987390", # Plant stem cell treatments for cancer?
                   # Not plants at all (n = 34)
                   "11642578", # Golf clubs
                   "11954718", # Personalization system
                   "9228796", # Firearm foregrips
                   "9257613", # Semiconductor light emitting device
                   "11423459", # 'Extraction system' like machine learning?
                   # Super weird environmental manager/ceiling device
                   "9441634", "9939143", "9989241", "10677446", 
                   "10729087", "10941783", "11172625", "11172626",
                   "11172627", "11690336", "11730100", "11744200",
                   "11944053",
                   # Vertebral implants
                   "8105382", "8568481", "10390963", "10398566", 
                   "10583015", "11273050", "11432942", "11497618", 
                   "11642229", "11660206", "11712345",
                   "7283274", # Scanner/printing 
                   "9888574", "10165683", "10383298", "8363450" # Circuit board
)
