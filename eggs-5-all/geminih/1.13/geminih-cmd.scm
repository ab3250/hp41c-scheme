(import
  (chicken base)
  scheme
  geminih
  html-parser
  (chicken io))

(print (sxml->html (geminih)))
