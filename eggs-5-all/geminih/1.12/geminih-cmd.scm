(import
  (chicken base)
  scheme
  geminih
  html-parser
  (chicken io))

(write-string (sxml->html (geminih (read-string))))
