emacs-lisp-mode

(defkey "(define-key map (kbd \"" p "\") '" q ")")

go-mode

(errf "fmt.Errorf(\"" r> ": %w\", err)")
(iferr "if err != nil {" n> "return err" n> "}" >)
(iferrf "if err != nil {" n> "return fmt.Errorf(\"" r> ": %w\", err)" n "}" >)

lilypond-mode

(tup "\\tuplet 3/2 { " r " }")

js-mode

(byid "document.getElementById(\"" r "\");")

c-mode

(pilenew
 "static void pile_new_" (s card) "_crd(Pile_t *self, Card_t *card) {" n>
   "crd_new(card);" n>
   "pile_card_associate(self, card);" n>
   "card->type = " p ";" n>
   "//TODO" n
 "}" n n
 "void pile_new_" card "(Pile_t *pile) {" n>
   "pile->count = 10;" n>
   "pile->cost = " p ";" n>
   "strcpy(pile->name, \"" p "\");" n>
   "strcpy(pile->description, \"" p "\");" n>
   "strcpy(pile->art_filename, \"" q "\");" n>
   "pile->draw = pile_new_" card "_crd;" n
 "}"
 :when (string-match-p "chef-de-cuisine-3ds" (project-name (project-current))))
