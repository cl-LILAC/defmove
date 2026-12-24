(asdf:defsystem "defmove"
  :description "A fighting game that is also a dungeon crawler"
  :depends-on ("defmove/core"))

(asdf:defsystem "defmove/core"
  :description "Moves, gear and the rules of a fight"
  :serial t
  :components ((:file "src/moves")))
