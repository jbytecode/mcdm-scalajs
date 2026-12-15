# Easy Online MCDM 

Multiple-criteria decision making tools in Scalajs

# Try Online!

[https://jbytecode.github.io/mcdm/](https://jbytecode.github.io/mcdm/)

# Features

- Single page application: the decision matrix and the ranking are on one sheet, and every edit is computed at once
- Paste a range from a spreadsheet, type into the cells, or enter the matrix as text
- The overall (Copeland) order of the selected methods, with the methods that disagree
- Copy the ranks or the scores as a Word/Excel table, LaTeX, Markdown or CSV
- Light and dark themes
- More than 30 MCDM and weighting methods 
- Automatic weighting tools as well as custom weighting
- After loading the page no need for internet connection
- Works well in mobile devices

# Implementation Details 

- Written in Scala 
- Compiled to Javascript using Scala.js
- No external dependencies

# Methods implemented

- Aras
- Aroman
- Cocoso
- Codas
- Copras
- Cradis
- Edas
- Ervd
- Fuca
- Lmaw
- Mabac
- Mairca
- Marcos
- Moosra
- Ocra
- Piv
- Psi
- Ram
- Rim
- Rov
- Saw
- Spotis
- Topsis
- Waspas
- Wpm
- Nds
- Copeland

# Weighting methods 

- Equal weights
- Entropy
- Critic
- Sd
- Merec
- Cilos
- Idocriw
- Lopcow
- Gini
- Custom Weights


# Output

- Scores
- Rankings

# Build and deploy

`sbt fastLinkJS` builds the script that `index.html` loads during development; open the page
through a local web server. `sbt fullLinkJS` writes the optimized script to
`target/out/sjs1/scala-3.10.1/mcdm/mcdm-opt/main.js`.

To publish, copy `index.html`, `style.css`, `favicon.svg`, the `fonts` directory and the
optimized `main.js` to the same directory, and change the script address in `index.html` to
`main.js`.

To add a method to the page, add one line to `src/main/scala/gui/methods.scala`.

The fonts (Hanken Grotesk and Barlow Condensed) are distributed under the SIL Open Font
License; see `fonts/OFL.txt`.
