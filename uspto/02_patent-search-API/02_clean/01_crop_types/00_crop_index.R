# From ChatGPT

# Ornamentals to add next:
# Bermudagrass
# Bluegrass
# Buffalograss
# Crabapple
# Daylily
# Fern
# Haworthia
# Hebe
# Helenium
# Helichrysum
# Heliopsis
# Heuchera
# Heucherella
# Hypericum
# Kniphofia
# Leucanthemum
# Mandevilla
# Mangave
# Nemesia
# Neoregelia
# Pentas
# Peperomia
# Phalaenopsis
# Portulaca
# Ranunculus
# Rhododendron (hybrid)
# Scabiosa
# Scaevola (aemula)
# Sedum (spurium, relfexum, telephium, hybrid)
# Senecio (cruentus
# Spathiphyllum
# Sutera (cordata, grandiflora, diffusa
# Tiarella
# Torenia
# Vanda
# Veronica
                 



# Crop index ----
# Create expanded data frame with genus, species, and common name
crop_data <- tibble::tibble(
  genus = c("Zea", "Oryza", "Triticum", "Hordeum", "Sorghum", "Avena",
            "Glycine", "Phaseolus", "Vigna", "Cicer", "Lens", "Pisum",
            "Solanum", "Ipomoea", "Manihot", "Daucus", "Cucumis", "Cucurbita",
            "Brassica", "Lactuca", "Capsicum", "Allium", "Beta", "Coffea",
            "Theobroma", "Citrus", "Pyrus", "Prunus", "Malus", "Fragaria",
            "Rubus", "Musa", "Vitis", "Carya", "Juglans", "Arachis",
             "Olea", "Phoenix", "Ananas", "Artocarpus",
            "Cocos", "Persea", "Carica", "Actinidia", "Ficus", "Diospyros",
            "Punica", "Morus", "Asparagus", "Cynara", "Secale", "Eragrostis",
            "Eleusine", "Setaria", "Digitaria", "Amaranthus", "Chenopodium",
            "Lupinus", "Lathyrus", "Vicia", "Medicago", "Trigonella",
            "Spinacia", "Apium", "Petroselinum", "Coriandrum", "Ocimum",
            "Rosmarinus", "Thymus", "Origanum", "Satureja", "Mentha",
            "Anethum", "Foeniculum", "Piper", "Vanilla", "Zingiber",
            "Curcuma", "Cinnamomum", "Elettaria", "Syzygium", "Myrciaria",
            "Passiflora", "Annona", "Eugenia", "Psidium", "Mammea",
            "Chrysophyllum", "Dillenia", "Nephelium", "Litchi", "Dimocarpus",
            "Bactris", "Euterpe", "Carya", "Castanea",
            "Ceratonia", "Bertholletia", "Cucurbita", "Lagenaria", "Sechium",
            "Benincasa", "Trichosanthes", "Momordica", "Cyclanthera",
            "Cannabis", "Cannabis", "Ericaceae", "Vitis", "Momordica", "Linum",
            "Zea", "Hylocereus", "Citrus", 
            "Hypsizygus", "Grifola", "Lentinus", "Sparassis", "Pleurotus", "Pleurotus",
            "Musa", "Cydonia", "Myrica", "Rheum", "Saccharum", "Rubus"),
  
  species = c("mays", "sativa", "aestivum", "vulgare", "bicolor", "sativa",
              "max", "vulgaris", "unguiculata", "arietinum", "culinaris", "sativum",
              "tuberosum", "batatas", "esculenta", "carota", "melo", "pepo",
              "oleracea", "sativa", "annuum", "cepa", "vulgaris", "arabica",
              "cacao", "sinensis", "communis", "domestica", "pumila", "ananassa",
              "idaeus", "paradisiaca", "vinifera", "illinoinensis", "regia", "hypogaea",
               "europaea", "dactylifera", "comosus", "altilis",
              "nucifera", "americana", "papaya", "deliciosa", "carica", "kaki",
              "granatum", "nigra", "officinalis", "cardunculus", "cereale", "tef",
              "coracana", "italica", "exilis", "caudatus", "quinoa",
              "albus", "odoratus", "faba", "sativa", "foenum-graecum",
              "oleracea", "graveolens", "crispum", "sativum", "basilicum",
              "officinalis", "vulgaris", "majorana", "hortensis", "spicata",
              "graveolens", "vulgare", "nigrum", "planifolia", "officinale",
              "longa", "verum", "cardamomum", "aromaticum", "glabra",
              "edulis", "cherimola", "uniflora", "guajava", "americana",
              "cainito", "indica", "lappaceum", "chinensis", "longan",
              "gasipaes", "oleracea",  "cordiformis",  "sativa",
              "siliqua", "excelsa", "moschata", "siceraria", "edule",
              "hispida", "cucumerina", "charantia", "pedata", "sativa", "indica", "vaccinium", "rotundifolia", "charantia", "usitatissimum",
              "diploperennis", "undatus", "australasica", 
              "marmoreus", "frondosa", "edodes", "crispa", "eryngii", "ostreatus",
              "× paradisiaca", "oblonga", "rubra", "rhabarbarum", "sp.", "hybrid"),

  common_name = c("Maize", "Rice", "Wheat", "Barley", "Sorghum", "Oat",
                  "Soybean", "Common Bean", "Cowpea", "Chickpea", "Lentil", "Pea",
                  "Potato", "Sweet Potato", "Cassava", "Carrot", "Melon", "Pumpkin",
                  "Cabbage", "Lettuce", "Pepper", "Onion", "Sugar Beet", "Coffee",
                  "Cocoa", "Orange", "Pear", "Plum", "Apple", "Strawberry",
                  "Raspberry", "Banana", "Grape", "Pecan", "Walnut", "Peanut",
                  "Olive", "Date Palm", "Pineapple", "Breadfruit",
                  "Coconut", "Avocado", "Papaya", "Kiwi", "Fig", "Persimmon",
                  "Pomegranate", "Mulberry", "Asparagus", "Artichoke", "Rye", "Teff",
                  "Finger Millet", "Foxtail Millet", "Fonio", "Amaranth", "Quinoa",
                  "Lupin", "Sweet Pea", "Fava Bean", "Alfalfa", "Fenugreek",
                  "Spinach", "Celery", "Parsley", "Coriander", "Basil",
                  "Rosemary", "Thyme", "Oregano", "Savory", "Mint",
                  "Dill", "Fennel", "Black Pepper", "Vanilla", "Ginger",
                  "Turmeric", "Cinnamon", "Cardamom", "Clove", "Brazil Cherry",
                  "Passionfruit", "Cherimoya", "Surinam Cherry", "Guava", "Mammee Apple",
                  "Star Apple", "Elephant Apple", "Rambutan", "Lychee", "Longan",
                  "Peach Palm", "Acai Palm", "Hickory Nut", "Chestnut",
                  "Carob", "Brazil Nut", "Butternut Squash", "Bottle Gourd", "Chayote",
                  "Winter Melon", "Snake Gourd", "Bitter Melon", "Stuffing Cucumber", "Marijuana sativa", "Marijuana indica", "Cranberry", "Muscadine grape", "Bitter melon", "Linseed",
                  "Corn (perennial)", "Dragon fruit", "Finger lime", 
                  "Bunashimeji mushroom", "Maitake mushroom", "Shiitake mushroom",
                  "Cauliflower mushroom", "King oyster mushroom", "Oyster mushroom",
                  "Plantain", "Quince", "Red bayberry", "Rhubarb",
                  "Sugar cane", "Tayberry or Tummelberry")
)

crop_data2 <- data.frame(
  genus = c(
    "Citrus", "Citrus", "Citrus", "Citrus", "Citrus", "Citrus", "Citrus",
    "Prunus", "Prunus", "Prunus", "Prunus", "Prunus", "Prunus",  "Prunus",
    "Rubus", "Vaccinium", "Ribes", "Ribes", "Macadamia", "Pistacia", "Allium", "Humulus", 
    "Mangifera", "Acer", "Asimina", "Stevia", "Colocasia", "Solanum", "Solanum"
  ),
  species = c(
    "limon", "reticulata", "aurantifolia", "paradisi", "maxima", "tangerina", "nobilis",
    "persica", "armeniaca", "salicina", "dulcis", "avium", "cerasus",  "plumcot",
    "fruticosus", "corymbosum", "nigrum", "rubrum", "integrifolia", "vera", "sativum", "lupulus", 
    "indica", "saccharum", "triloba", "rebaudiana", "esculenta", "lycopersicum", "melongena"
  ),
  common_name = c(
    "Lemon", "Tangerine", "Key Lime", "Grapefruit", "Pomelo", "Tangerine", "Mandarin",
    "Peach", "Apricot", "Pluot", "Almond", "Sweet Cherry", "Sour Cherry",  "Plumcot",
    "Blackberry", "Blueberry", "Black Currant", "Red Currant", "Macadamia Nut", "Pistachio", "Garlic", "Hops", 
    "Mango", "Sugar maple (for syrup)", "Paw Paw", "Stevia", "Taro", "Tomato", "Eggplant"
  ),
  stringsAsFactors = FALSE
)


crop_data <- unique(rbind(crop_data, crop_data2))

crop_data$latin_name <- paste(crop_data$genus, crop_data$species)

# Ornamental index ----
# Create data frame for ornamental flowers & shrubs
ornamental_flowers_shrubs <- tibble::tibble(
  genus = c(
    # Classic garden flowers
    "Chrysanthemum", "Rosa", "Rosa",
    "Petunia", "Begonia", "Dahlia", "Lilium", "Tulipa", "Viola",
    "Camellia", "Narcissus", "Hyacinthus", "Geranium", "Lavandula", "Fuchsia", "Hibiscus",
    "Azalea", "Bougainvillea", "Zinnia", "Helianthus", "Echinacea", "Coreopsis",
    "Rudbeckia", "Cosmos", "Impatiens", "Aster", "Lantana", "Salvia", "Gaillardia",
    "Gazania", "Delphinium", "Aquilegia", "Phlox", "Verbena", "Alstroemeria", "Papaver",
    "Pelargonium", "Kalanchoe", "Hosta", "Hosta",
    
    # Flowering ornamentals  
    "Astilbe", "Buddleja", "Calibrachoa", "Campanula", "Clematis", "Dianthus",
    "Eustoma", "Helleborus", "Lobelia", "Monarda", "Osteospermum", "Penstemon",
    "Euphorbia",
    
    # Ornamental shrubs  
    "Magnolia", "Forsythia", "Weigela", "Spiraea", "Viburnum", "Cotinus", "Berberis",
    "Hydrangea", "Cornus", "Buddleja", "Abelia", "Philadelphus", "Chaenomeles",
    "Hamamelis", "Ceanothus", "Callicarpa", "Euonymus", "Ligustrum", "Pyracantha",
    "Ilex"
  ),
  
  species = c(
    # Classic garden flowers
    "morifolium", "gallica", "hybrida", "hybrida", "tuberhybrida", "pinnata", "orientalis",
    "gesneriana", "tricolor", "japonica", "pseudonarcissus", "orientalis",
    "macrorrhizum", "angustifolia", "magellanica", "rosa-sinensis", "indica",
    "glabra", "elegans", "annuus", "purpurea", "tinctoria", "hirta", "bipinnatus",
    "walleriana", "novae-angliae", "camara", "officinalis", "aristata", "rigens",
    "elatum", "vulgaris", "paniculata", "hybrida", "aurea", "somniferum",
    "peltatum", # there are many more geraniums
    "blossfeldiana", "fortunei", "plantaginea",
    
    
    # Flowering ornamentals  
    "chinensis", "davidii", "hybrida", "persicifolia", "montana", "caryophyllus",
    "grandiflorum", "niger", "erinus", "fistulosa", "ecklonis", "digitalis",
    "pulcherrima",
    
    # Ornamental shrubs  
    "grandiflora", "suspensa", "florida", "japonica", "lantana", "coggygria",
    "thunbergii", "macrophylla", "sericea", "alternifolia", "chinensis",
    "coronarius", "speciosa", "virginiana", "americanus", "bodinieri", "japonicus",
    "ovalifolium", "coccinea", "aquifolium"
  ),
  
  common_name = c(
    # Classic garden flowers
    "Chrysanthemum", "French Rose", "Rose", "Petunia", "Begonia", "Dahlia", "Lily",
    "Tulip", "Pansy", "Camellia", "Daffodil", "Hyacinth", "Hardy Geranium",
    "Lavender", "Fuchsia", "Hibiscus", "Azalea", "Bougainvillea", "Zinnia",
    "Sunflower", "Purple Coneflower", "Tickseed", "Black-eyed Susan", "Cosmos",
    "Impatiens", "New England Aster", "Lantana", "Sage", "Blanket Flower",
    "Treasure Flower", "Delphinium", "Columbine", "Phlox", "Verbena", "Peruvian Lily",
    "Poppy", "Geranium", "Kalanchoe", "Plantain Lily", "August Lily",
    
    # Flowering ornamentals  
    "False Spirea", "Butterfly Bush", "Million Bells", "Bellflower", "Clematis",
    "Carnation", "Lisianthus", "Hellebore", "Lobelia", "Bee Balm", "African Daisy",
    "Foxglove",
    "Poinsettia",
    
    # Ornamental shrubs  
    "Magnolia", "Forsythia", "Weigela", "Spirea", "Viburnum", "Smoke Bush",
    "Barberry", "Hydrangea", "Dogwood", "Butterfly Bush", "Glossy Abelia",
    "Mock Orange", "Flowering Quince", "Witch Hazel", "New Jersey Tea",
    "Beautyberry", "Spindle Tree", "Privet", "Firethorn", "Oregon Grape"
  )
)

# Create data frame for ornamental trees, conifers, foliage, grasses & ground covers
ornamental_trees_conifers_foliage_grasses <- tibble::tibble(
  genus = c(
    # Ornamental trees
    "Acer", "Betula", "Cercis", "Cornus", "Crataegus", "Ginkgo", "Koelreuteria",
    "Laburnum", "Malus", "Pyrus", "Prunus", "Quercus", "Robinia", 
    
    # Ornamental conifers
    "Abies", "Cedrus", "Chamaecyparis", "Cupressus", "Juniperus", "Larix", 
    "Picea", "Pinus", "Taxus", "Thuja", "Tsuga", "Sequoia", "Cryptomeria", 
    
    # Foliage & indoor plants
    "Dracaena", "Philodendron", "Anthurium", "Maranta", "Sansevieria",
    "Ficus", "Aloe", "Caladium", "Dieffenbachia", "Croton",
    
    # Ornamental grasses & ground covers
    "Zoysia",  "Miscanthus", "Festuca", "Bouteloua", 
    "Calamagrostis", "Carex", "Schizachyrium", "Eragrostis",
    "Muhlenbergia", "Stipa", "Panicum", "Aristida", "Hierochloe"
  ),
  
  species = c(
    # Ornamental trees
    "palmatum", "pendula", "canadensis", "florida", "laevigata", "biloba",
    "paniculata", "anagyroides", "domestica", "calleryana", "serrulata",
    "robur", "pseudoacacia", 
    
    # Ornamental conifers
    "nordmanniana", "atlantica", "obtusa", "sempervirens", "scopulorum", 
    "decidua", "abies", "sylvestris", "baccata", "plicata", "canadensis", 
    "sempervirens", "japonica",
    
    # Foliage & indoor plants
    "fragrans", "erubescens", "andraeanum", "leuconeura", "trifasciata",
    "elastica", "vera", "bicolor", "seguine", "variegatum",
    
    # Ornamental grasses & ground covers
    "japonica", "sinensis", "glauca", "curtipendula",
    "acutiflora", "grayi", "scoparium", "spectabilis",
    "capillaris", "tenuissima", "virgatum", "oligostachya", "odorata"
  ),
)


# Create a data frame with genus, species, and common name for ornamental plants
ornamental_data1 <- data.frame(
  genus = c(
    "Abutilon", "Abutilon", "Abutilon", "Achillea", "Achillea", "Achillea", "Aechmea", "Aechmea", "Aechmea",
    "Saintpaulia", "Saintpaulia", "Saintpaulia", "Agapanthus", "Agapanthus", "Agapanthus", "Agastache", "Agastache", "Agastache",
    "Aglaonema", "Aglaonema", "Aglaonema", "Ajuga", "Ajuga", "Ajuga", "Alocasia", "Alocasia", "Alocasia",
    "Alternanthera", "Alternanthera", "Alternanthera", "Anemone", "Anemone", "Anemone", "Angelonia", "Angelonia", "Angelonia",
    "Anigozanthos", "Anigozanthos", "Anigozanthos", "Antirrhinum", "Antirrhinum", "Antirrhinum", "Arctotis", "Arctotis", "Arctotis",
    "Argyranthemum", "Argyranthemum", "Argyranthemum", "Astrantia", "Astrantia", "Astrantia", "Aubrieta", "Aubrieta", "Aubrieta", "Carpinus"   
  ),
  species = c(
    "megapotamicum", "pictum", "hybridum", "millefolium", "filipendulina", "ptarmica", "fasciata", "chantinii", "blumenavii",
    "ionantha", "confusa", "hybrida", "africanus", "campanulatus", "praecox", "foeniculum", "rugosa", "mexicana",
    "commutatum", "modestum", "pictum", "reptans", "genevensis", "tenuifolia", "macrorrhizos", "amazonica", "odora",
    "bettzickiana", "denticulate", "ficoidea", "coronaria", "hupehensis", "x hybrida", "angustifolia", "biflora", "salicariifolia",
    "flavidus", "manglesii", "rufus", "majus", "latifolium", "braun-blanquetii", "grandis", "fastuosa", "stoechadifolia",
    "frutescens", "montanum", "muelleri", "major", "maxima", "bucklandii", "deltoidea", "gracilis", "thessala","betulus"
  ),
  common_name = c(
    "Trailing Abutilon", "Painted Abutilon", "Hybrid Abutilon", "Common Yarrow", "Fernleaf Yarrow", "Sneezewort",
    "Urn Plant", "Bromeliad", "Blue Rain Bromeliad", "African Violet", "Trailing African Violet", "Hybrid African Violet",
    "African Lily", "Bell Agapanthus", "Lily of the Nile", "Giant Hyssop", "Rugosa Hyssop", "Mexican Hyssop",
    "Chinese Evergreen", "Modest Chinese Evergreen", "Silver Queen", "Bugleweed", "Carpet Bugleweed", "Narrowleaf Bugleweed",
    "Giant Taro", "Amazonian Elephant's Ear", "Fragrant Alocasia", "Calico Plant", "Lilac Alternanthera", "Joseph's Coat",
    "Poppy Anemone", "Japanese Anemone", "Hybrid Anemone", "Summer Snapdragon", "Bicolor Angelonia", "Willow-leaf Angelonia",
    "Kangaroo Paw", "Red Kangaroo Paw", "Mangles Kangaroo Paw", "Snapdragon", "Broad-leaved Snapdragon", "Blanquet Snapdragon",
    "African Daisy", "Arctotis Daisy", "Purple African Daisy", "Marguerite Daisy", "Montana Daisy", "Paris Daisy",
    "Great Masterwort", "Large Astrantia", "Buckland Masterwort", "Rock Cress", "Graceful Aubrieta", "Thessalian Aubrieta","Hornbeam"
  ),
  stringsAsFactors = FALSE
)

# Create a data frame with genus, species, and common name for ornamental plants
ornamental_data2 <- data.frame(
  genus = c(
    "Bacopa", "Bacopa", "Bacopa", "Baptisia", "Baptisia", "Baptisia", "Bidens", "Bidens", "Bidens",
    "Bouvardia", "Bouvardia", "Bouvardia", "Buxus", "Buxus", "Buxus", "Brachyscome", "Brachyscome", "Brachyscome",
    "Bracteantha", "Bracteantha", "Bracteantha", "Guzmania", "Tillandsia", "Vriesea", "Brunnera", "Brunnera", "Brunnera",
    "Buddleia", "Buddleia", "Buddleia", "Cactaceae", "Cactaceae", "Cactaceae", "Calathea", "Calathea", "Calathea",
    "Calendula", "Calendula", "Calendula", "Callistemon", "Callistemon", "Callistemon", "Canna", "Canna", "Canna",
    "Caryopteris", "Caryopteris", "Caryopteris", "Catharanthus", "Catharanthus", "Catharanthus", "Celosia", "Celosia", "Celosia",
    "Chamelaucium", "Chamelaucium", "Chamelaucium", "Cleome", "Cleome", "Cleome", "Solenostemon", "Solenostemon", "Solenostemon",
    "Plectranthus", "Plectranthus", "Plectranthus", "Coprosma", "Coprosma", "Coprosma", "Cordyline", "Cordyline", "Cordyline",
    "Corylus", "Corylus", "Corylus", "Lagerstroemia", "Lagerstroemia", "Lagerstroemia", "Crassula", "Crassula", "Crassula",
    "Cuphea", "Cuphea", "Cuphea", "Cytisus", "Cytisus", "Cytisus", "Cynodon", "Cynodon", "Cynodon"
  ),
  species = c(
    "monnieri", "caroliniana", "myriophylloides", "australis", "bracteata", "alba", "ferulifolia", "laevis", "pilosa",
    "ternifolia", "longiflora", "leiantha", "sempervirens", "balearica", "microphylla", "multifida", "iberidifolia", "spathulata",
    "bracteata", "palustris", "viscosa", "lingulata", "xerographica", "agostiniana", "macrophylla", "sibirica", "variegata",
    "davidii", "alternifolia", "globosa", "echinocactus", "opuntia", "cereus", "orbifolia", "zebrina", "musaica",
    "officinalis", "arvensis", "eckerleinii", "citrinus", "linearis", "viminalis", "indica", "flaccida", "warszewiczii",
    "incana", "clandonensis", "mongolica", "roseus", "longifolius", "tricolor", "argentea", "spicata", "cristata",
    "uncinatum", "axillare", "megalopetalum", "hassleriana", "lutea", "spinosa", "scutellarioides", "blumei", "forsteri",
    "madagascariensis", "amboinicus", "oertendahlii", "repens", "grandifolia", "kirkii", "australis", "fruticosa", "stricta",
    "avellana", "cornuta", "maxima", "indica", "fauriei", "speciosa", "ovata", "perforata", "socialis",
    "hyssopifolia", "micropetala", "viscida", "scoparius", "x praecox", "striatum", "dactylon", "plectostachyus", "transvaalensis"
  ),
  common_name = c(
    "Water Hyssop", "Blue Water Hyssop", "Red Bacopa", "False Indigo", "Yellow Wild Indigo", "White Wild Indigo", "Tickseed", "Swamp Marigold", "Beggarticks",
    "Firecracker Bush", "Hummingbird Flower", "Bouvardia", "Boxwood", "Balearic Boxwood", "Littleleaf Boxwood", "Swan River Daisy", "Rock Daisy", "Cutleaf Daisy",
    "Strawflower", "Everlasting Daisy", "Golden Everlasting", "Guzmania", "Air Plant", "Flaming Sword", "Siberian Bugloss", "Largeleaf Brunnera", "Variegated Bugloss",
    "Butterfly Bush", "Weeping Butterfly Bush", "Globe Buddleia", "Golden Barrel Cactus", "Prickly Pear", "Cereus Cactus", "Round Leaf Prayer Plant", "Zebra Plant", "Mosaic Plant",
    "Pot Marigold", "Field Marigold", "Calendula", "Crimson Bottlebrush", "Narrow-leaved Bottlebrush", "Weeping Bottlebrush", "Indian Shot", "Golden Canna", "Canna Lily",
    "Bluebeard", "Blue Mist Shrub", "Mongolian Bluebeard", "Madagascar Periwinkle", "Long-leaved Periwinkle", "Tricolor Periwinkle", "Cockscomb", "Wheat Celosia", "Crested Celosia",
    "Waxflower", "Geraldton Waxflower", "Large Waxflower", "Spider Flower", "Yellow Cleome", "Spiny Spider Flower", "Coleus", "Blume's Coleus", "Forster's Coleus",
    "Variegated Plectranthus", "Cuban Oregano", "Swedish Ivy", "Mirror Plant", "Shiny Coprosma", "Kirk's Coprosma", "Cabbage Tree", "Good Luck Plant", "Stricta Cordyline",
    "Common Hazel", "Beaked Hazel", "Filbert", "Crape Myrtle", "Japanese Crape Myrtle", "Queen Crape Myrtle", "Jade Plant", "String of Buttons", "Tiger Jade",
    "Mexican Heather", "Large-flowered Cuphea", "Sticky Cuphea", "Scotch Broom", "Early Broom", "Painted Broom", "Bermuda Grass", "African Star Grass", "Turf Grass"
  ),
  stringsAsFactors = FALSE
)

# Create a data frame with genus, species, and common name
ornamental_plants3 <- data.frame(
  genus = c(
    "Daphne", "Daphne", "Daphne", "Daphne", "Daphne",
    "Dasiphora", "Dasiphora", "Dasiphora",
    "Hemerocallis", "Hemerocallis", "Hemerocallis", "Hemerocallis", "Hemerocallis",
    "Delosperma", "Delosperma", "Delosperma",
    "Dendranthema", "Dendranthema", "Dendranthema", "Dendranthema",
    "Dendrobium", "Dendrobium", "Dendrobium", "Dendrobium", "Dendrobium",
    "Dianella", "Dianella", "Dianella",
    "Diascia", "Diascia", "Diascia",
    "Dicentra", "Dicentra", "Dicentra", "Dicentra", "Dicentra",
    "Digitalis", "Digitalis", "Digitalis", "Digitalis", "Digitalis",
    "Streptocarpus", "Streptocarpus", "Streptocarpus",
    "Distylium",
    "Doritaenopsis",
    "Echeveria", "Echeveria", "Echeveria", "Echeveria", "Echeveria",
    "Echinopsis", "Echinopsis", "Echinopsis", "Echinopsis", "Echinopsis",
    "Ulmus", "Ulmus", "Ulmus", "Ulmus", "Ulmus",
    "Epimedium", "Epimedium", "Epimedium", "Epimedium", "Epimedium",
    "Epipremnum", "Epipremnum",
    "Eryngium", "Eryngium", "Eryngium", "Eryngium", "Eryngium",
    "Erysimum", "Erysimum", "Erysimum", "Erysimum", "Erysimum",
    "Eucalyptus", "Eucalyptus", "Eucalyptus", "Eucalyptus", "Eucalyptus",
    "Eucomis", "Eucomis", "Eucomis",
    "Eupatorium", "Eupatorium", "Eupatorium", "Eupatorium", "Eupatorium",
    "Salix", "Salix", "Salix", "Salix", "Salix",
    "Fittonia", "Fittonia",
    "Gardenia", "Gardenia", "Gardenia",
    "Gasteraloe",
    "Gasteria", "Gasteria", "Gasteria",
    "Gaultheria", "Gaultheria",
    "Gaura", "Gaura",
    "Gentiana", "Gentiana", "Gentiana",
    "Gerbera", "Gerbera", "Gerbera",
    "Geum", "Geum", "Geum",
    "Gladiolus", "Gladiolus", "Gladiolus", "Gladiolus", "Gladiolus",
    "Gomphrena", "Gomphrena", "Gomphrena",
    "Pennisetum", "Pennisetum", "Pennisetum", "Pennisetum",
    "Grevillea", "Grevillea", "Grevillea",
    "Gypsophila", "Gypsophila"
  ),
  species = c(
    "odora", "mezereum", "cneorum", "bholua", "pharensis",
    "fruticosa", "floribunda", "pentaphylla",
    "fulva", "citrina", "lilioasphodelus", "middendorffii", "thunbergii",
    "cooperi", "echinatum", "floribundum",
    "grandiflorum", "morifolium", "indicum", "x hortorum",
    "nobile", "kingianum", "bigibbum", "anosmum", "speciosum",
    "tasmanica", "revoluta", "caerulea",
    "rigescens", "barberae", "hybrida",
    "spectabilis", "formosa", "cucullaria", "eximia", "macrocapnos",
    "purpurea", "grandiflora", "ferruginea", "lanata", "mertonensis",
    "rexii", "saxorum", "dunnii",
    "racemosum",
    "hybridum",
    "elegans", "setosa", "runyonii", "pulvinata", "agavoides",
    "oxygona", "subdenudata", "chamaecereus", "candicans", "tubiflora",
    "americana", "glabra", "parvifolia", "rubra", "thomasii",
    "alpinum", "grandiflorum", "perralderianum", "warleyense", "x rubrum",
    "aureum", "pinnatum",
    "planum", "bromelifolium", "maritimum", "giganteum", "yuccifolium",
    "cheiri", "linifolium", "rupestre", "scapigerum", "tenuifolium",
    "globulus", "camaldulensis", "citriodora", "gunnii", "polyanthemos",
    "comosa", "bicolor", "autumnalis",
    "maculatum", "perfoliatum", "rugosum", "fistulosum", "altissimum",
    "babylonica", "caprea", "fragilis", "purpurea", "matsudana",
    "albivenis", "verschaffeltii",
    "jasminoides", "thunbergia", "brighamii",
    "beguinii",
    "brevifolia", "carinata", "nitida",
    "procumbens", "shallon",
    "lindheimeri", "biennis",
    "acaulis", "andrewsii", "verna",
    "jamesonii", "viridifolia", "hybrida",
    "coccineum", "rivale", "triflorum",
    "hortulanus", "palustris", "callianthus", "italicus", "primulinus",
    "globosa", "haageana", "pulchella",
    "alopecuroides", "orientale", "setaceum", "glaucum",
    "juniperina", "rosmarinifolia", "robusta",
    "elegans", "paniculata"
  ),
  common_name = c(
    "Winter Daphne", "February Daphne", "Garland Daphne", "Nepalese Paper Plant", "Pharense Daphne",
    "Shrubby Cinquefoil", "Pink Cinquefoil", "Five-leaved Cinquefoil",
    "Tawny Daylily", "Lemon Daylily", "Orange Daylily", "Middendorf Daylily", "Thunberg's Daylily",
    "Hardy Ice Plant", "Pink Carpet", "Trailing Ice Plant",
    "Florist's Chrysanthemum", "Garden Mum", "Indian Chrysanthemum", "Hardy Chrysanthemum",
    "Noble Dendrobium", "Pink Rock Orchid", "Cooktown Orchid", "Fragrant Dendrobium", "Showy Dendrobium",
    "Tasman Flax Lily", "Blue Flax Lily", "Paroo Lily",
    "Twinspur", "Barberton Twinspur", "Hybrid Twinspur",
    "Bleeding Heart", "Western Bleeding Heart", "Dutchman's Breeches", "Fringed Bleeding Heart", "Climbing Bleeding Heart",
    "Common Foxglove", "Giant Foxglove", "Rusty Foxglove", "Woolly Foxglove", "Strawberry Foxglove",
    "Cape Primrose", "Saxorum Streptocarpus", "Dunni's Streptocarpus",
    "Distylium",
    "Hybrid Moth Orchid",
    "Mexican Snowball", "Setosa Echeveria", "Topsy Turvy", "Plush Plant", "Lipstick Echeveria",
    "Easter Lily Cactus", "Domino Cactus", "Peanut Cactus", "Torch Cactus", "Echinopsis Tubiflora",
    "American Elm", "Smoothleaf Elm", "Cherry Bark Elm", "Red Elm", "Thomas Elm",
    "Barrenwort", "Large Flowered Epimedium", "Perralder's Epimedium", "Warley Epimedium", "Red Epimedium",
    "Golden Pothos", "Centipede Tongavine",
    "Sea Holly", "Bromeliad Sea Holly", "Mediterranean Eryngium", "Giant Sea Holly", "Rattlesnake Master",
    "Wallflower", "Flax-leaved Wallflower", "Rockery Wallflower", "Cape Wallflower", "Narrow-leaved Wallflower",
    "Blue Gum", "Red River Gum", "Lemon Scented Gum", "Cider Gum", "Silver Dollar Gum",
    "Pineapple Lily", "Bicolor Pineapple Lily", "Autumn Pineapple Lily",
    "Spotted Joe-Pye Weed", "Boneset", "Rough Boneset", "Hollow Joe-Pye Weed", "Tall Joe-Pye Weed",
    "Weeping Willow", "Goat Willow", "Crack Willow", "Purple Willow", "Corkscrew Willow",
    "Nerve Plant", "Red-veined Nerve Plant",
    "Cape Jasmine", "Star Gardenia", "Hawaiian Gardenia",
    "Beguinii Gasteraloe",
    "Short-leaved Gasteria", "Keeled Gasteria", "Bathurst Gasteria",
    "Wintergreen", "Salal",
    "White Gaura", "Biennial Gaura",
    "Stemless Gentian", "Closed Gentian", "Spring Gentian",
    "Barberton Daisy", "Green-leaved Gerbera", "Hybrid Gerbera",
    "Scarlet Avens", "Water Avens", "Prairie Smoke",
    "Garden Gladiolus", "Marsh Gladiolus", "Abyssinian Sword Lily", "Italian Gladiolus", "Primulinus Gladiolus",
    "Globe Amaranth", "Strawberry Fields Globe Amaranth", "Purple Globe Amaranth",
    "Fountain Grass", "Oriental Fountain Grass", "Purple Fountain Grass", "Pearl Millet",
    "Juniper-leaved Grevillea", "Rosemary Grevillea", "Silky Oak",
    "Annual Baby's Breath", "Perennial Baby's Breath")
  
)

ornamental_trees_conifers_foliage_grasses$common_name = ornamental_trees_conifers_foliage_grasses$genus

ornamental_data <- rbind(ornamental_flowers_shrubs,
                           ornamental_trees_conifers_foliage_grasses,
                         ornamental_data1, ornamental_data2, ornamental_plants3)
ornamental_data$latin_name <- paste(ornamental_data$genus, ornamental_data$species)


# Combine the first plant index ----
crop_data$ornamental = F
ornamental_data$ornamental = T
plant_index <- rbind(crop_data, ornamental_data)


duplicates <- which(duplicated(plant_index$latin_name))
plant_index$latin_name[duplicates]

## Order so that it catches longest first
plant_index$nchar_crop <- nchar(plant_index$common_name)
plant_index <- plant_index[order(plant_index$nchar_crop, decreasing = T), ]
plant_index$id <- 1:nrow(plant_index)

# Dealing with the remainder ----
## Remainder:
extra_plants1 <- data.frame(
  genus = c("Acacia", "Acacia", "Acacia", "Acacia", "Acacia",
            "Acalypha", "Acalypha", "Acalypha",
            "Acanthus", "Acanthus",
            "Acca", "Acer", "Acer", "Acer", "Acer", "Acer",
    "Acmena", "Acmena", "Acmena", "Acmena", "Acmena",
    "Aconitum", "Aconitum", "Aconitum", "Aconitum", "Aconitum",
    "Acorus", "Acorus", "Acorus",
    "Actinidia", "Actinidia", "Actinidia", "Actinidia", "Actinidia",
    "Adenanthos", "Adenanthos", "Adenanthos", "Adenanthos",
    "Adenium", "Adenium",
    "Aechmea", "Aechmea", "Aechmea", "Aechmea", "Aechmea",
    "Aeonium", "Aeonium", "Aeonium", "Aeonium", "Aeonium",
    "Aeschynanthus", "Aeschynanthus", "Aeschynanthus",
    "Aesculus", "Aesculus", "Aesculus", "Aesculus", "Aesculus",
    "Agaricus", "Agaricus",
    "Agave", "Agave", "Agave", "Agave", "Agave",
    "Ageratum", "Ageratum",
    "Agonis", "Agonis", "Agonis",
    "Agrostis", "Agrostis", "Agrostis",
    "Albizia", "Albizia", "Albizia",
    "Albuca", "Albuca",
    "Allamanda", "Allamanda", "Allamanda",
    "Alnus", "Alnus", "Alnus",
    "Alonsoa", "Alonsoa",
    "Alpinia", "Alpinia", "Alpinia",
    "Alyogyne", "Alyogyne",
    "Alyssum", "Alyssum",
    "Amsonia", "Amsonia",
    "Anagallis", "Anagallis",
    "Andromeda", "Andromeda",
    "Andropogon", "Andropogon",
    "Anisodontea", "Anisodontea"
  ),
  species = c("dealbata", "baileyana", "melanoxylon", "pycnantha", "koa",
              "hispida", "wilkesiana", "reptans",
              "mollis", "spinosus",
              "sellowiana", "saccharum", "palmatum", "rubrum", "platanoides", "campesrte",
    "smithii", "ingens", "hemilampra", "polystachya", "suborbicularis",
    "napellus", "carmichaelii", "lycoctonum", "unicinatum", "ferox",
    "calamus", "gramineus", "americanus",
    "deliciosa", "arguta", "kolomikta", "chinensis", "polygama",
    "cuneatus", "sericeus", "cygnorum", "obovatus",
    "obesum", "arabicum",
    "fasciata", "chantinii", "blanchetiana", "recurvata", "gameri",
    "arboreum", "haworthii", "undulatum", "castello-paivae", "ciliatum",
    "radicans", "longicaulis", "marmoratus",
    "hippocastanum", "californica", "pavia", "glabra", "flava",
    "bisporus", "campestris",
    "americana", "tequilana", "parryi", "deserti", "victoriae-reginae",
    "houstonianum", "conyzoides",
    "flexuosa", "juniperina", "fragrans",
    "stolonifera", "gigantea", "scabra",
    "julibrissin", "lebbeck", "procera",
    "nelsonii", "spiralis",
    "cathartica", "blanchetii", "schottii",
    "glutinosa", "incana", "rubra",
    "warscewiczii", "caudata",
    "zerumbet", "purpurata", "galanga",
    "huegelii", "hakeifolia",
    "montanum", "saxatile",
    "tabernaemontana", "hubrichtii",
    "arvensis", "monelli",
    "polifolia", "glaucophylla",
    "gerardii", "scoparius",
    "capensis", "malvastroides"
  ),
  common_name = c("Silver Wattle", "Cootamundra Wattle", "Blackwood", "Golder Wattle", "Koa Tree",
                  "Chenille Plant", "Copperlead", "Dwarf Chenille Plant",
                  "Bear's Breeches", "Spiny Bear's Breeches",
                  "Feijoa", "Sugar maple", "Red maple", "Japanese maple", "Norway maple", "Field maple",
    "Lilly Pilly", "Giant Lilly Pilly", "Broad-leaved Lilly Pilly", "Dwarf Lilly Pilly", "Coastal Lilly Pilly",
    "Monkshood", "Carmichael's Monkshood", "Northern Wolfsbane", "Blue Monkshood", "Himalayan Monkshood",
    "Sweet Flag", "Japanese Sweet Flag", "American Sweet Flag",
    "Kiwi", "Hardy Kiwi", "Arctic Kiwi", "Chinese Gooseberry", "Silver Vine",
    "Woolly Bush", "Coastal Woolly Bush", "Red Woolly Bush", "Oval Woolly Bush",
    "Desert Rose", "Sabi Star",
    "Urn Plant", "Queen Aechmea", "Orange Aechmea", "Curved Aechmea", "Silver Vase Bromeliad",
    "Tree Houseleek", "Haworth's Aeonium", "Wavy Aeonium", "Paivae Aeonium", "Fringed Aeonium",
    "Lipstick Plant", "Trailing Lipstick Plant", "Marbled Lipstick Plant",
    "Horse Chestnut", "California Buckeye", "Red Buckeye", "Ohio Buckeye", "Yellow Buckeye",
    "White Button Mushroom", "Field Mushroom",
    "Century Plant", "Blue Agave", "Parry's Agave", "Desert Agave", "Queen Victoria Agave",
    "Floss Flower", "Tropical Whiteweed",
    "Willow Myrtle", "Juniper Myrtle", "Fragrant Myrtle",
    "Creeping Bentgrass", "Giant Bentgrass", "Rough Bentgrass",
    "Persian Silk Tree", "Lebbeck Tree", "Forest Siris",
    "Nelson’s Albuca", "Corkscrew Albuca",
    "Golden Trumpet", "Yellow Bell", "Dwarf Allamanda",
    "Sticky Alder", "Hoary Alder", "Red Alder",
    "Mask Flower", "Mountain Mask Flower",
    "Shell Ginger", "Red Ginger", "Galangal",
    "Lilac Hibiscus", "Blue Hibiscus",
    "Mountain Alyssum", "Rock Alyssum",
    "Blue Star", "Ozark Bluestar",
    "Scarlet Pimpernel", "Blue Pimpernel",
    "Bog Rosemary", "Glaucous Bog Rosemary",
    "Big Bluestem", "Little Bluestem",
    "Cape Mallow", "Indian Mallow"
  )
)

# Create a data frame with genus, species, and common name
extra_plants2 <- data.frame(
  genus = c(
    "Anthericum", "Anthericum", "Anthericum",
    "Aphelandra", "Aphelandra", "Aphelandra",
    "Arbutus", "Arbutus", "Arbutus",
    "Ardisia", "Ardisia", "Ardisia",
    "Arenaria", "Arenaria", "Arenaria",
    "Aristotelia", "Aristotelia",
    "Armeria", "Armeria", "Armeria",
    "Armoracia",
    "Aronia", "Aronia", "Aronia",
    "Artemisia", "Artemisia", "Artemisia", "Artemisia", "Artemisia",
    "Aruncus",
    "Arundo",
    "Asarina",
    "Asarum", "Asarum", "Asarum",
    "Asclepias", "Asclepias", "Asclepias", "Asclepias", "Asclepias",
    "Asparagopsis",
    "Aspidistra", "Aspidistra",
    "Asplenium", "Asplenium", "Asplenium", "Asplenium",
    "Astelia", "Astelia",
    "Asteriscus",
    "Astroloba", "Astroloba",
    "Athyrium", "Athyrium", "Athyrium",
    "Beallara",
    "Begonia", "Begonia", "Begonia", "Begonia", "Begonia",
    "Bergenia", "Bergenia", "Bergenia",
    "Beschorneria", "Beschorneria",
    "Betonica",
    "Betula", "Betula", "Betula", "Betula", "Betula",
    "Bletilla", "Bletilla",
    "Boltonia", "Boltonia",
    "Botryococcus",
    "Brachteantha",
    "Brachycome", "Brachycome", "Brachycome",
    "Broussonetia",
    "Browallia",
    "Brugmansia", "Brugmansia", "Brugmansia",
    "Buchloe",
    "Caesalpinia", "Caesalpinia", "Caesalpinia",
    "Calceolaria", "Calceolaria", "Calceolaria",
    "Caleceolaria"
  ),
  species = c(
    "liliago", "ramosum", "sulphureum",
    "squarrosa", "aurantiaca", "sinclairiana",
    "unedo", "andrachne", "menziesii",
    "japonica", "crenata", "escallonioides",
    "montana", "serpyllifolia", "tetraquetra",
    "chilensis", "fruticosa",
    "maritima", "alliacea", "plantaginea",
    "rusticana",
    "melanocarpa", "prunifolia", "arborea",
    "absinthium", "annua", "dracunculus", "ludoviciana", "vulgaris",
    "dioicus",
    "donax",
    "barclaiana",
    "canadense", "europaeum", "hirtum",
    "syriaca", "curassavica", "incarnata", "speciosa", "tuberosa",
    "taxiformis",
    "elatior", "lurida",
    "nidus", "bulbiferum", "scolopendrium", "trichomanes",
    "chathamica", "nervosa",
    "maritimus",
    "spiralis", "congesta",
    "filix-femina", "niponicum", "thelypterioides",
    "Tahoma Glacier",
    "maculata", "semperflorens", "rex", "coccinea", "grandis",
    "cordifolia", "purpurascens", "ciliata",
    "yuccoides", "septentrionalis",
    "officinalis",
    "nigra", "pendula", "utilis", "lenta", "papyrifera",
    "striata", "ochracea",
    "asteroides", "decurrens",
    "braunii",
    "bracteata",
    "iberidifolia", "multiceps", "rigida",
    "papyrifera",
    "americana",
    "arborea", "sanguinea", "versicolor",
    "dactylon", 
    "pulcherrima", "gilliesii", "ferrea",
    "biflora", "integrifolia", "rugosa",
    "herbeohybrida"
  ),
  common_name = c(
    "St. Bernard's Lily", "Branched Anthericum", "Yellow Anthericum",
    "Zebra Plant", "Orange Aphelandra", "Sinclair's Aphelandra",
    "Strawberry Tree", "Greek Strawberry Tree", "Pacific Madrone",
    "Marlberry", "Coralberry", "Ardisia Escallonioides",
    "Mountain Sandwort", "Thyme-leaved Sandwort", "Four-cleft Sandwort",
    "Chilean Wineberry", "New Zealand Aristotelia",
    "Sea Thrift", "Alpine Thrift", "Common Thrift",
    "Horseradish",
    "Black Chokeberry", "Purple Chokeberry", "Red Chokeberry",
    "Wormwood", "Sweet Annie", "Tarragon", "White Sage", "Mugwort",
    "Goat’s Beard",
    "Giant Reed",
    "Climbing Snapdragon",
    "Canadian Wild Ginger", "European Wild Ginger", "Heartleaf Ginger",
    "Common Milkweed", "Tropical Milkweed", "Swamp Milkweed", "Showy Milkweed", "Butterfly Weed",
    "Sea Redweed",
    "Cast Iron Plant", "Taiwan Cast Iron Plant",
    "Bird’s Nest Fern", "Mother Fern", "Hart’s-tongue Fern", "Maidenhair Spleenwort",
    "Chatham Island Lily", "Silver Spear",
    "Golden Aster",
    "Corkscrew Astroloba", "Clustered Astroloba",
    "Lady Fern", "Japanese Painted Fern", "Silvery Glade Fern",
    "Beallara Orchid",
    "Polka Dot Begonia", "Wax Begonia", "King Begonia", "Scarlet Begonia", "Giant Begonia",
    "Heartleaf Bergenia", "Purple Bergenia", "Fringed Bergenia",
    "False Red Agave", "Mexican Lily",
    "Wood Betony",
    "European White Birch", "Weeping Birch", "Himalayan Birch", "Sweet Birch", "Paper Birch",
    "Chinese Ground Orchid", "Yellow Ground Orchid",
    "False Aster", "White Boltonia",
    "Green Algae",
    "Strawflower",
    "Swan River Daisy", "Clustered Brachycome", "Rigid Brachycome",
    "Paper Mulberry",
    "American Browallia",
    "Angel’s Trumpet", "Blood-red Angel’s Trumpet", "Variegated Angel’s Trumpet",
    "Buffalo Grass",
    "Pride of Barbados", "Yellow Bird of Paradise", "Ironwood",
    "Slipperwort", "Common Calceolaria", "Wrinkled Calceolaria",
    "Hybrid Slipperwort"
  )
)

extra_plants3 <- data.frame(
  genus = c(
    "Calliandra", "Calliandra", "Calliandra", "Calliandra", "Calliandra",
    "Callisia", "Callisia", "Callisia", "Callisia",
    "Callistemon", "Callistemon", "Callistemon", "Callistemon",
    "Calluna",
    "Calycanthus", "Calycanthus", "Calycanthus",
    "Calylophus",
    "Campsis", "Campsis", "Campsis",
    #"Cannabis", "Cannabis", "Cannabis",
    "Cedrus", "Cedrus", "Cedrus", "Cedrus",
    "Celastrus", "Celastrus",
    "Centaurea", "Centaurea",
    "Cephalanthus",
    "Ceratostigma", "Ceratostigma",
    "Cercidiphyllum",
    "Cercis", "Cercis", "Cercis",
    "Cereus", "Cereus", "Cereus",
    "Cestrum", "Cestrum", "Cestrum",
    "Chlorophytum", "Chlorophytum", "Chlorophytum",
    "Chrysanthemum", "Chrysanthemum", "Chrysanthemum",
    "Cistus", "Cistus", "Cistus",
    "Citrus", "Citrus", "Citrus"
  ),
  species = c(
    "haematocephala", "tweediei", "calothyrsus", "surinamensis", "erganthera",
    "fragrans", "repens", "navicularis", "elegans",
    "citrinus", "viminalis", "pallidus", "subulatus",
    "vulgaris",
    "floridus", "occidentalis", "chinensis",
    "berlandieri",
    "radicans", "grandiflora", "tagliabuana",
    #"sativa", "indica", "ruderalis",
    "deodara", "atlantica", "libani", "brevifolia",
    "scandens", "orbiculatus",
    "montana", "cyanus",
    "occidentalis",
    "plumbaginoides", "japonica",
    "japonicum",
    "canadensis", "chinensis", "siliquastrum",
    "peruvianus", "jamacaru", "hexagonus",
    "nocturnum", "parqui", "elegans",
    "comosum", "amaniense", "blepharophyllum",
    "morifolium", "indicum", "coccineum",
    "creticus", "albidus", "monspeliensis",
    "sinensis", "limon", "aurantium"
  ),
  common_name = c(
    "Powderpuff Tree", "Uruguayan Calliandra", "Calothyrsus", "Surinam Powderpuff", "Pink Powderpuff",
    "Inch Plant", "Turtle Vine", "Boat Lily", "Elegant Callisia",
    "Crimson Bottlebrush", "Weeping Bottlebrush", "Lemon Bottlebrush", "Dwarf Bottlebrush",
    "Scotch Heather",
    "Carolina Allspice", "Western Sweetshrub", "Chinese Sweetshrub",
    "Texas Primrose",
    "Trumpet Creeper", "Chinese Trumpet Vine", "Madame Galen",
    #"Hemp", "Indian Hemp", "Ruderalis",
    "Deodar Cedar", "Atlas Cedar", "Cedar of Lebanon", "California Incense Cedar",
    "Climbing Bittersweet", "Oriental Bittersweet",
    "Mountain Bluet", "Cornflower",
    "Buttonbush",
    "Leadwort", "Japanese Iris",
    "Katsura Tree",
    "Eastern Redbud", "Chinese Redbud", "Judas Tree",
    "Queen of the Night", "Jamacaru Cactus", "Triangle Cactus",
    "Night-blooming Jasmine", "Green Cestrum", "Elegant Cestrum",
    "Spider Plant", "Fire Flash", "Blepharophyllum",
    "Florist's Daisy", "Indian Chrysanthemum", "Painted Daisy",
    "Rockrose", "White Rockrose", "Montpellier Cistus",
    "Sweet Orange", "Lemon", "Bitter Orange"
  )
)

# UNEVEN
#extra_plants4 <- data.frame(
#  genus = c(
#    rep("Cladrastis", 2),
#    rep("Clematis", 5),
#    rep("Clerodendrum", 5),
#    rep("Clethra", 3),
#    rep("Cliftonia", 1),
#    rep("Clusia", 2),
#    rep("Codiaeum", 3),
#    rep("Comptonia", 1),
#    rep("Convolvulus", 4),
#    rep("Corokia", 2),
#    rep("Cortaderia", 2),
#    rep("Corydalis", 4),
#    rep("Cotoneaster", 5),
#    rep("Cotyledon", 2),
#    rep("Craspedia", 1),
#    rep("Crocosmia", 3),
#    rep("Crossandra", 2),
#    rep("Ctenanthe", 2),
#    rep("Cupressocyparis", 1),
#    rep("Curio", 2),
#    rep("Cyclamen", 3),
#    rep("Cydonia", 1),
#    rep("Cymbalaria", 1),
#    rep("Cymbopogon", 3),
#    rep("Cynodon", 2),
#    rep("Cyphomandra", 1),
#    rep("Davidia", 1),
#    rep("Deutzia", 3),
#    rep("Didelta", 1),
#    rep("Diervilla", 3),
#    rep("Dietes", 3),
#    rep("Dischidia", 2),
#    rep("Disporum", 2),
#    rep("Dodonaea", 2),
#    rep("Dryopteris", 3)
#  ),
#  species = c(
#    "kentukea", "lutea",
#    "montana", "vitalba", "texensis", "jackmanii", "flammula",
#    "trichotomum", "bungei", "ugandense", "quadriloculare", "paniculatum",
#    "alnifolia", "tomentosa", "barbinervis",
#    "monophylla",
#    "rosea", "major",
#    "variegatum", "pictum", "golden sun",
#    "peregrina",
#    "arvensis", "sabulosus", "scammonia", "tricolor",
#    "cotoneaster", "macrocarpa",
#    "selloana", "jubata",
#    "solida", "cheilanthifolia", "cava", "scouleri",
#    "horizontalis", "franchetii", "microphyllus", "integrifolius", "lacteus",
#    "orbiculata", "undulata",
#    "globosa",
#    "aurea", "lucifer", "paniculata",
#    "infundibuliformis", "undulifolia",
#    "operculata", "lubbersiana",
#    "leylandii",
#    "rowleyanus", "radicans",
#    "persicum", "hederifolium", "coum",
#    "oblonga",
#    "muralis",
#    "citratus", "flexuosus", "nardus",
#    "dactylon", "transvaalensis",
#    "betacea",
#    "involucrata",
#    "gracilis", "scabra", "crenata",
#    "carnosa",
#    "floribundum",
#    "australis", "viscosa",
#    "filix-mas", "erythrosora", "crassirhizoma"
#  ),
#  common_name = c(
#    "Yellowwood", "Golden Chain Tree",
#    "Anemone Clematis", "Old Man's Beard", "Scarlet Clematis", "Jackman's Clematis", "Sweet Autumn #Clematis",
#    "Harlequin Glorybower", "Cashmere Bouquet", "Blue Butterfly Bush", "Starburst Bush", "Pagoda #Flower",
#    "Sweet Pepperbush", "Woolly Summersweet", "Japanese Clethra",
#    "Buckwheat Tree",
#    "Rose Clusia", "Pitch Apple",
#    "Croton", "Garden Croton", "Golden Sun Croton",
#    "Sweet Fern",
#    "Field Bindweed", "Coastal Bindweed", "Black Bindweed", "Tricolor Bindweed",
#    "Wire Netting Bush", "Corokia",
#    "Pampas Grass", "Purple Pampas Grass",
#    "Solid Corydalis", "Fern-leaved Corydalis", "Hollow Corydalis", "Scouler's Corydalis",
#    "Rockspray Cotoneaster", "Franchet's Cotoneaster", "Small-leaved Cotoneaster", "Entire-leaved #Cotoneaster", "Milkflower Cotoneaster",
#    "Pig's Ear", "Wavy-leaved Cotyledon",
#    "Billy Buttons",
#    "Golden Crocosmia", "Lucifer Crocosmia", "Panicle Montbretia",
#    "Firecracker Flower", "Wavy-leaved Firecracker Flower",
#    "Never Never Plant", "Golden Never Never Plant",
#    "Leyland Cypress",
#    "String of Pearls", "String of Bananas",
#    "Persian Cyclamen", "Ivy-leaved Cyclamen", "Eastern Cyclamen",
#    "Quince",
#    "Kenilworth Ivy",
#    "Lemongrass", "East Indian Lemongrass", "Citronella Grass",
#    "Bermudagrass", "African Bermuda Grass",
#    "Tree Tomato",
#    "Dove Tree",
#    "Slender Deutzia", "Fuzzy Deutzia", "Japanese Deutzia",
#    "Cape Daisy",
#    "Bush Honeysuckle", "Northern Bush Honeysuckle", "Mountain Bush Honeysuckle",
#    "Wild Iris", "Yellow Wild Iris", "Fortnight Lily",
#    "Ant Plant", "Wax Flower",
#    "Fairy Bells", "Evergreen Fairy Bells",
#    "Hop Bush", "Sticky Hop Bush",
#    "Male Fern", "Autumn Fern", "Thick-rooted Wood Fern"
#  )
#)

# Create data frame with genus, species, and common name
extra_plants5 <- data.frame(
  genus = c(
    rep("Echeveria", 5),
    rep("Eichhornia", 2),
    rep("Elaeagnus", 3),
    rep("Elaeocarpus", 2),
    rep("Ensete", 2),
    rep("Epidendrum", 3),
    rep("Epilobium", 3),
    rep("Epiphyllum", 2),
    rep("Eremochloa", 1),
    rep("Eremophila", 3),
    rep("Ericameria", 2),
    rep("Erodium", 3),
    rep("Eryngium", 3),
    rep("Escallonia", 3),
    rep("Euonymus", 4),
    rep("Euphorbia", 5),
    rep("Euryops", 2),
    rep("Eutrochium", 2),
    rep("Evolvulus", 2),
    rep("Exochorda", 2),
    rep("Fallopia", 2),
    rep("Farfugium", 1),
    rep("Fargesia", 2),
    rep("Felicia", 2),
    rep("Filipendula", 2),
    rep("Forsythia", 3),
    rep("Fothergilla", 2),
    rep("Fraxinus", 4),
    rep("Freesia", 2),
   rep("Heuchera", 2),
    rep("Phalaenopsis", 2),
   rep("Yucca", 6)
  ),
  species = c(
    "agavoides", "elegans", "gibbiflora", "lilacina", "pulvinata",
    "crassipes", "paniculata",
    "angustifolia", "commutata", "umbellata",
    "grandis", "reticulatus",
    "ventricosum", "glaucum",
    "radicans", "ibaguense", "secundum",
    "hirsutum", "angustifolium", "parviflorum",
    "oxypetalum", "hookeri",
    "ophiuroides",
    "maculata", "glabra", "nivea",
    "nauseosa", "linearifolia",
    "cicutarium", "manescavii", "reichardii",
    "yuccifolium", "giganteum", "planum",
    "rubra", "laevis", "illustrious",
    "japonicus", "fortunei", "europaeus", "alatus",
    "milii", "tirucalli", "obesa", "lathyris", "pulcherrima",
    "pectinatus", "viridis",
    "purpureum", "dubium",
    "glomeratus", "nummularius",
    "racemosa", "giraldii",
    "japonica", "gigantea",
    "amoena",
    "murielae", "robusta",
    "felicia", "heterophylla",
    "ulmaria", "rubra",
    "suspensa", "viridissima", "x intermedia",
    "gardenii", "major",
    "americana", "excelsior", "ornus", "pennsylvanica",
    "alba", "refracta",
    "hybrid", "hybrida",
    "hybrid", "hybrida",
    "filamentosa", "gloriosa", "brevifolia", "elephantipes", "aloifolia", "recurvifolia"
  ),
  common_name = c(
    "Lipstick Echeveria", "Mexican Snowball", "Giant Hens and Chicks", "Ghost Echeveria", "Chenille Plant",
    "Water Hyacinth", "Anchored Water Hyacinth",
    "Russian Olive", "Silverberry", "Goumi",
    "Blue Quandong", "Japanese Blueberry Tree",
    "Abyssinian Banana", "Snow Banana",
    "Reed Orchid", "Crucifix Orchid", "Scalet Epidendrum",
    "Willowherb", "Fireweed", "Small-Flowered Willowherb",
    "Dutchman’s Pipe Cactus", "Hooker's Orchid Cactus",
    "Centipede Grass",
    "Spotted Emu Bush", "Glabrous Emu Bush", "Snow Emu Bush",
    "Rubber Rabbitbrush", "Narrowleaf Goldenbush",
    "Common Storksbill", "Alpine Storksbill", "Corsican Storksbill",
    "Rattlesnake Master", "Tall Blue Eryngo", "Sea Holly",
    "Red Escallonia", "Pink Escallonia", "White Escallonia",
    "Japanese Euonymus", "Fortune's Spindle", "European Spindle", "Winged Spindle",
    "Crown of Thorns", "Pencil Cactus", "Baseball Plant", "Caper Spurge", "Poinsettia",
    "Golden Daisy Bush", "Green-leaved Daisy Bush",
    "Joe Pye Weed", "Three-nerved Joe Pye Weed",
    "Blue Daze", "Slender Bindweed",
    "Pearlbush", "Girald’s Pearlbush",
    "Japanese Knotweed", "Giant Knotweed",
    "Leopard Plant",
    "Fountain Bamboo", "Robust Bamboo",
    "Blue Marguerite", "Wild Aster",
    "Meadowsweet", "Queen of the Prairie",
    "Weeping Forsythia", "Green-stem Forsythia", "Border Forsythia",
    "Dwarf Fothergilla", "Large Fothergilla",
    "White Ash", "European Ash", "Flowering Ash", "Green Ash",
    "Freesia", "Yellow Freesia",
    "Coral Bells", "Coral Bells",
    "Phalaenopsis orchid", "Phalaenopsis orchid",
    "Adam's needle yucca", "Spanish dagger yucca", "Joshua tree", "Spineless yucca", "Spanish bayonet yucca", "Weeping yucca"
  )
)

# UNEVEN
#extra_plants6 <- data.frame(
#  genus = c(
#    rep("Gentiana", 3),
#    rep("Geogenanthus", 1),
#    rep("Glechoma", 1),
#    rep("Gleditsia", 2),
#    rep("Globularia", 1),
#    rep("Gloriosa", 2),
#    rep("Goodenia", 2),
#    rep("Graptosedum", 1),
#    rep("Graptoveria", 1),
#    rep("Grifola", 1),
#    rep("Griselinia", 1),
#    rep("Gymnocladus", 1),
#    rep("Haematococcus", 1),
#    rep("Hakonechloa", 1),
#    rep("Hamelia", 2),
#    rep("Hansara", 1),
#    rep("Hardenbergia", 2),
#    rep("Haworthia", 2),
#    rep("Hebe", 2),
#    rep("Hedera", 2),
#    rep("Hedychium", 2),
#    rep("Helenium", 2),
#    rep("Helianthemum", 2),
#    rep("Helichrysum", 2),
#    rep("Heliconia", 2),
#    rep("Heliopsis", 2),
#    rep("Heliotropium", 2),
#    rep("Hemerocallis", 2),
#    rep("Hemigraphis", 1),
#    rep("Heptacodium", 1),
#    rep("Herniaria", 1),
#    rep("Hesperaloe", 1),
#    rep("Heuchera", 2),
#    rep("Heucherella", 1),
#    rep("Hibiscus", 3),
#    rep("Hippeastrum", 2),
#    rep("Hosta", 2),
#    rep("Hylocereus", 2),
#    rep("Hylotelephium", 1),
#    rep("Hypericum", 2),
#    rep("Hypoestes", 2),
#    rep("Hypsizygus", 2)
#  ),
#  species = c(
#    "scabra", "verna", "andrewsii",
#    "poeppigii",
#    "hederacea",
#    "triacanthos", "sinensis",
#    "cordifolia",
#    "superba", "rothschildiana",
#    "ovata", "albiflora",
#    "francesco-baldi",
#    "opalina",
#    "frondosa",
#    "lucida",
#    "macra",
#    "patens", "chamaecistus",
#    "dioicus",
#    "placentophora",
#    "zebra", "attenuata",
#    "shrubby", "box-leaved",
#    "helix", "canariensis",
#    "coronarium", "flavescens",
#    "autumnale", "amarum",
#    "nummularium", "apenninum",
#    "italicum", "petiolare",
#    "caribaea", "psittacorum",
#    "scabra", "helianthoides",
#    "arborescens", "indicum",
#    "fulva", "lilioasphodelus",
#    "exotica",
#    "miconioides",
#    "glabra",
#    "parviflora", "americana",
#    "villosa", "sanguinea",
#    "rosa-sinensis", "syriacus", "trionum",
#    "striatum", "papilio",
#    "fortunei", "plantaginea",
#    "costaricensis", "undatus",
#    "spectabile",
#    "perforatum", "calycinum",
#    "phyllostachya", "aristata",
#    "ulmarius", "tessellatus"
#  ),
#  common_name = c(
#    "Rough Gentian", "Spring Gentian", "Bottle Gentian",
#    "Geogenanthus",
#    "Ground Ivy",
#    "Honey Locust", "Chinese Honey Locust",
#    "Globe Daisy",
#    "Gloriosa Lily", "Rothschild's Glory Lily",
#    "Goodenia", "White Goodenia",
#    "Graptosedum Francesco Baldi",
#    "Graptoveria",
#    "Maitake",
#    "Broadleaf",
#    "Hakone Grass",
#    "Firebush", "Dwarf Firebush",
#    "Purple Coral Pea", "False Sarsaparilla",
#    "Zebra Haworthia", "Pearl Plant",
#    "Shrubby Veronica", "Box-Leaved Hebe",
#    "English Ivy", "Canary Ivy",
#    "White Ginger", "Yellow Ginger",
#    "Sneezeweed", "Bitterweed",
#    "Rock Rose", "Alpine Rock Rose",
#    "Curry Plant", "Licorice Plant",
#    "Lobster Claw", "Parrot's Beak Heliconia",
#    "Oxeye", "False Sunflower",
#    "Tree Heliotrope", "Garden Heliotrope",
#    "Orange Daylily", "Lemon Lily",
#    "Purple Waffle Plant",
#    "Seven Sons Tree",
#    "Rupturewort",
#    "Red Yucca",
#    "Coral Bells", "Alumroot",
#    "Tropical Hibiscus", "Rose of Sharon", "Flower-of-an-Hour",
#    "Barbados Lily", "Butterfly Lily",
#    "Plantain Lily", "August Lily",
#    "Dragon Fruit", "White-Fleshed Pitahaya",
#    "Showy Stonecrop",
#    "St. John's Wort", "Aaron's Beard",
#    "Polka Dot Plant", "Ribbon Bush",
#    "Elm Oyster Mushroom", "Brown Beech Mushroom"
#  )
#)




# UNEVEN
#extra_plants7 <- data.frame(
#  genus = c(
#    rep("Iberis", 3),
#    rep("Ilex", 3),
#    rep("Illicium", 2),
#    rep("Interspecific", 1),
#    rep("Ionocidium", 1),
#    rep("Iresine", 2),
#    rep("Iris", 3),
#    rep("Isotoma", 1),
#    rep("Itea", 2),
#    rep("Ixora", 2),
#    rep("Jacaranda", 1),
#    rep("Jamesbrittenia", 1),
#    rep("Jasminum", 3),
#    rep("Juniperus", 3),
#    rep("Justicia", 2),
#    rep("Kerria", 1),
#    rep("Knautia", 1),
#    rep("Kniphofia", 2),
#    rep("Koeleria", 1),
#    rep("Kolkwitzia", 1),
#    rep("Kunzea", 1),
#    rep("Lachenalia", 2),
#    rep("Lagerstroemia", 3),
#    rep("Lamium", 2),
#    rep("Lamprocapnos", 1),
#    rep("Laurus", 1),
#    rep("Lavatera", 2),
#    rep("Lavandula", 2),
#    rep("Lemna", 1),
#    rep("Lentinula", 1),
#    rep("Lentinus", 1),
#    rep("Leontopodium", 1),
#    rep("Lepidosperma", 1),
#    rep("Leptospermum", 2),
#    rep("Leucadendron", 2),
#    rep("Leucanthemum", 2),
#    rep("Leucocoryne", 1),
#    rep("Leucophyllum", 2),
#    rep("Leucothoe", 2),
#    rep("Lewisia", 2),
#    rep("Liatris", 2),
#    rep("Libertia", 1),
#    rep("Ligularia", 2),
#    rep("Limonium", 2),
#    rep("Lippia", 1),
#    rep("Liriodendron", 1),
#    rep("Liriope", 2),
#    rep("Lithodora", 1),
#    rep("Lobularia", 1),
#    rep("Lomandra", 1),
#    rep("Lonicera", 3),
#    rep("Lophomyrtus", 1),
#    rep("Loropetalum", 1),
#    rep("Lotus", 2),
#    rep("Lupinus", 3),
#    rep("Lychnis", 2),
#    rep("Lycium", 1),
#    rep("Lysimachia", 2)
#  ),
#  species = c(
#    "sempervirens", "umbellata", "gibraltarica",
#    "aquifolium", "opaca", "vomitoria",
#    "floridanum", "parviflorum",
#    "hybrid",
#    "popcorn",
#    "herbstii", "lindenii",
#    "germanica", "sibirica", "pseudacorus",
#    "axillaris",
#    "virginica", "ilicifolia",
#    "coccinea", "chinensis",
#    "mimosifolia",
#    "grandiflora",
#    "officinale", "nudiflorum", "sambac",
#    "scopulorum", "communis", "virginiana",
#    "brandegeeana", "carnea",
#    "japonica",
#    "arvensis",
#    "uvaria", "caulescens",
#    "glauca",
#    "amabilis",
#    "capitata", "aloides",
#    "indica", "fauriei", "speciosa",
#    "maculatum", "album",
#    "spectabilis",
#    "nobilis",
#    "trimestris", "olbia",
#    "angustifolia", "stoechas",
#    "minor",
#    "edodes",
#    "sajor-caju",
#    "alpinum",
#    "laterale",
#    "scoparium", "polygalifolium",
#    "argenteum", "discolor",
#    "vulgare", "superbum",
#    "purpurea",
#    "frutescens", "laevigatum",
#    "fontanesiana", "axillaris",
#    "cotyledon", "columbiana",
#    "spicata", "pycnostachya",
#    "grandiflora",
#    "dentata", "fischeri",
#    "sinense", "bellidifolium",
#    "camara",
#    "tulipifera",
#    "muscari", "spicata",
#    "diffusa",
#    "maritima",
#    "longifolia",
#    "caprifolium", "periclymenum", "japonica",
#    "bullata",
#    "chinense",
#    "corniculatus", "berthelotii",
#    "polyphyllus", "nanus", "perennis",
#    "flos-cuculi", "chalcedonica",
#    "barbarum",
#    "nummularia", "clethroides"
#  ),
#  common_name = c(
#    "Evergreen Candytuft", "Globe Candytuft", "Gibraltar Candytuft",
#    "Oregon Grape", "American Holly", "Yaupon Holly",
#    "Florida Anise", "Small-Flowered Anise",
#    "Interspecific Hybrid",
#    "Dancing Lady Orchid",
#    "Bloodleaf", "Chicken Gizzard Plant",
#    "Bearded Iris", "Siberian Iris", "Yellow Flag Iris",
#    "Blue Star Creeper",
#    "Virginia Sweetspire", "Holly-Leaved Sweetspire",
#    "Flame of the Woods", "Chinese Ixora",
#    "Jacaranda",
#    "Jamesbrittenia",
#    "Common Jasmine", "Winter Jasmine", "Arabian Jasmine",
#    "Rocky Mountain Juniper", "Common Juniper", "Eastern Red Cedar",
#    "Shrimp Plant", "Brazilian Plume Flower",
#    "Japanese Kerria",
#    "Field Scabious",
#    "Red Hot Poker", "Giant Poker",
#    "Blue Hair Grass",
#    "Beauty Bush",
#    "Kunzea",
#    "Cape Cowslip", "Violet Squill",
#    "Crape Myrtle", "Japanese Crape Myrtle", "Queen's Crape Myrtle",
#    "Spotted Dead-Nettle", "White Dead-Nettle",
#    "Bleeding Heart",
#    "Sweet Bay",
#    "Tree Mallow", "Royal Mallow",
#    "English Lavender", "French Lavender",
#    "Duckweed",
#    "Shiitake Mushroom",
#    "Oyster Mushroom",
#    "Edelweiss",
#    "Swordsedge",
#    "Tea Tree", "Mountain Tea Tree",
#    "Silver Tree", "Cone Bush",
#    "Oxeye Daisy", "Shasta Daisy",
#    "Glory of the Sun",
#    "Texas Sage", "Rio Grande Sage",
#    "Doghobble", "Coast Leucothoe",
#    "Bitterroot", "Columbian Lewisia",
#    "Blazing Star", "Prairie Blazing Star",
#    "New Zealand Satin Flower",
#    "Ragwort", "Statice",
#    "Lantana",
#    "Tulip Tree",
#    "Lily Turf", "Blue Lily Turf",
#    "Lithodora",
#    "Sweet Alyssum",
#    "Mat Rush",
#    "Woodbine", "European Honeysuckle", "Japanese Honeysuckle",
#    "Cranberry Myrtus",
#    "Chinese Fringe Flower",
#    "Bird's-Foot Trefoil", "Parrot's Beak",
#    "Bigleaf Lupine", "Dwarf Lupine", "Perennial Lupine",
#    "Ragged Robin", "Maltese Cross",
#    "Goji Berry",
#    "Creeping Jenny", "Gooseneck Loosestrife"
#  )
#)

extra_plants <- rbind(extra_plants1, extra_plants2, extra_plants3,
                      extra_plants5)
extra_plants$latin_name <- paste(extra_plants$genus, extra_plants$species)

extra_crops <- c("quince", "mushroom", "tamarillo", "dragon fruit") 
extra_plants$ornamental <- ifelse(stringr::str_detect(tolower(extra_plants$common_name),
                                             paste(extra_crops, collapse = "|")),
                                  F, T)


duplicates <- which(duplicated(extra_plants$latin_name))
extra_plants$latin_name[duplicates]

rm_duplicates <- which(tolower(extra_plants$latin_name) %in% tolower(plant_index$latin_name))
extra_plants <- extra_plants[-rm_duplicates,]

## Order so that it catches longest first
extra_plants$nchar_crop <- nchar(extra_plants$common_name)
extra_plants <- extra_plants[order(extra_plants$nchar_crop, decreasing = T), ]
extra_plants$id <- (nrow(plant_index)+1):(nrow(plant_index) + nrow(extra_plants))
