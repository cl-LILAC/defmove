(asdf:defsystem "defmove"
  :description "A fighting game that is also a dungeon crawler"
  :depends-on ("defmove/core"))

(asdf:defsystem "defmove/core"
  :description "Moves, gear and the rules of a fight"
  :serial t
  :components ((:file "src/moves") (:file "src/duel") (:file "src/brain") (:file "src/roster") (:file "src/loot") (:file "src/road") (:file "src/run")))

(asdf:defsystem "defmove/sketch"
  :description "A fight drawn as flat boxes, until the 3D arrives"
  :depends-on ("defmove/core")
  :components ((:file "src/sketch")))

(asdf:defsystem "defmove/generix"
  :description "The desktop client"
  :depends-on ("defmove/core" "defmove/sketch" "generix/base")
  :serial t
  :components ((:file "client/pad") (:file "client/window")))
