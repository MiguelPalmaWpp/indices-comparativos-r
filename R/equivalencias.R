# Compatibilidad entre los nombres técnicos de Update16 y los libros recientes.
# Solo hay que ampliar estas tablas si aparecen nombres nuevos en otros libros.

equivalencias <- data.frame(
  variable = c("Paid Social", "Paid Social", "Paid Search", "Paid Search",
               "Connected TV", "Online Video", "Online Video",
               rep("Display Banner And Native", 4)),
  original = c("Performance", "Css", "Bing", "Google",
               "Performance", "Performance", "Youtube",
               "Performance", "Css", "Lead Generation 2025", "Yahoo Dsp"),
  mostrar = c("Always On", "CSS", "Bing Ads", "Google AdWords",
              "Always On", "Always On", "YouTube",
              "Always On", "CSS", "Lead Gen", "Yahoo DSP"),
  stringsAsFactors = FALSE
)

alias_variables <- data.frame(
  patron = c("^TOTAL SOCIAL--DIRECT.*____$", "^TOTAL SOCIAL--DIRECT.*____-DISPLAY$",
             "^TOTAL SOCIAL--DIRECT.*____-VIDEO$", "^TOTAL INFLUENCER--DIRECT.*____$",
             "^CONNECTED TV--DIRECT.*____$", "^SEARCH CLICKS--DIRECT.*____$",
             "^BANNER-NATIVE--DIRECT.*____$", "^ONLINE VIDEO--DIRECT.*____$",
             "^P-MAX UNIVERSAL IMPRESSIONS--DIRECT.*____$",
             "^TOTAL PARTNERSHIPS--DIRECT.*____$"),
  canonico = c("Paid Social", "Paid Social-Display", "Paid Social-Video",
               "Total Influencer", "Connected TV", "Paid Search",
               "Display Banner And Native", "Online Video", "Pmax Universal",
               "Partnerships"),
  stringsAsFactors = FALSE
)
