(lang dune 3.24)

(name cooking_mamas)

(generate_opam_files true)

(source
 (github milkshake4life/CS3110_Cooking_Mamas))

(authors
 "Ethan G.R. Lee"
 "Colin Park"
 "Cassidy Ng"
 "Jeffrey Sun")

(maintainers
 "Ethan G.R. Lee"
 "Colin Park"
 "Cassidy Ng"
 "Jeffrey Sun")

(package
 (name cooking_mamas)
 (synopsis "A 15-day restaurant management game for the terminal")
 (description
  "Run a restaurant for 15 days: buy recipes, staff, rooms, and perks, set prices, handle random events, and keep your reputation up to finish with the best score. Writes SVG pictures of each day and of your profits.")
 (depends
  (ocaml
   (>= 5.3.0))
  (dune
   (>= 3.24))
  (ounit2 :with-test))
 (tags
  (game restaurant simulation)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
