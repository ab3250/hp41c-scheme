(
 (comment " Borrowed metadata.rdf from the pwdb egg for testing purposes ")
 (processing-instruction "foo" "testing PI handler ")
 (start "rdf:RDF"
        (("xmlns:admin" . "http://webns.net/mvcb/")
         ("xmlns:foaf" . "http://xmlns.com/foaf/0.1/")
         ("xmlns" . "http://usefulinc.com/ns/doap#")
         ("xmlns:rdfs" . "http://www.w3.org/2000/01/rdf-schema#")
         ("xmlns:rdf" . "http://www.w3.org/1999/02/22-rdf-syntax-ns#")))
 "\n"
 (start "Project"
        (("rdf:about" . "http://www.kitten-technologies.co.uk/project/pwdb")))
 "\n"
 " "
 (start "name" ())
 "pwdb"
 (end "name")
 "\n"
 " "
 (start "description" ())
 "Command-line-based password manager, designed to store passwords in version control."
 (end "description")
 "\n"
 " "
 (start "homepage"
        (("rdf:resource"
          .
          "http://www.kitten-technologies.co.uk/project/pwdb")))
 (end "homepage")
 "\n"
 " "
 (start "download-page"
        (("rdf:resource"
          .
          "http://www.kitten-technologies.co.uk/project/pwdb/doc/trunk/DOWNLOAD.wiki")))
 (end "download-page")
 "\n"
 " "
 (start "bug-database"
        (("rdf:resource"
          .
          "http://www.kitten-technologies.co.uk/project/pwdb/reportlist")))
 (end "bug-database")
 "\n"
 " "
 (start "programming-language" ())
 "Scheme"
 (end "programming-language")
 "\n"
 " "
 (start "license"
        (("rdf:resource" . "http://usefulinc.com/doap/licenses/bsd")))
 (end "license")
 "\n"
 " "
 (start "maintainer" ())
 "\n"
 "  "
 (start "foaf:Person" ())
 "\n"
 "     "
 (start "foaf:name" ())
 "Alaric Snell-Pym"
 (end "foaf:name")
 "\n"
 "     "
 (start "foaf:homepage"
        (("rdf:resource" . "http://www.snell-pym.org.uk/alaric/")))
 (end "foaf:homepage")
 "\n"
 "     "
 (start "foaf:mbox_sha1sum" ())
 "8b3ce83384145fe1187db8ef60c007efd7fae461"
 (end "foaf:mbox_sha1sum")
 "\n"
 "  "
 (end "foaf:Person")
 "\n"
 " "
 (end "maintainer")
 "\n"
 " "
 (start "repository" ())
 "\n"
 "   "
 (start "Repository" ())
 "\n"
 "     "
 (start "browse"
        (("rdf:resource"
          .
          "http://www.kitten-technologies.co.uk/project/pwdb/dir?ci=tip")))
 (end "browse")
 "\n"
 "     "
 (start "location"
        (("rdf:resource"
          .
          "http://www.kitten-technologies.co.uk/project/pwdb")))
 (end "location")
 "\n"
 "   "
 (end "Repository")
 "\n"
 " "
 (end "repository")
 "\n"
 (end "Project")
 "\n"
 (end "rdf:RDF"))
