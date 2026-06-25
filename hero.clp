;;python wumpus.py -m map.json -a hero.clp
;;Agente Esperto, Ogni Sua Mossa Calcolata
(defmodule MAIN (export ?ALL))

;; Template Azioni Base
(deftemplate percept
  (slot x) (slot y)
  (slot steps)      
  (slot breeze)
  (slot stench)
  (slot glitter)
  (slot energy)
)

(deftemplate counter
  (slot step)
)

(deftemplate action
  (slot move)
)

;; Template Luoghi Visitati
(deftemplate visited (slot x) (slot y))
(deftemplate safe (slot x) (slot y))
(deftemplate wall (slot x) (slot y))

;; Template Deduzione Pericoli
(deftemplate cell-percept (slot x) (slot y) (slot breeze) (slot stench))
(deftemplate not-wumpus (slot x) (slot y))
(deftemplate not-pit (slot x) (slot y))
(deftemplate wumpus-at (slot x) (slot y))
(deftemplate pit-at (slot x) (slot y))

;; Gestione Della Navigazione E Backtracking
(deftemplate intended-move
  (slot step)
  (slot x) (slot y)
  (slot from-x) (slot from-y)
)
;; Breadcrumb Per Poter Poi Tornare Indietro
(deftemplate breadcrumb
  (slot x) (slot y)
  (slot came-from-x) (slot came-from-y)
)
(deftemplate guessed-pit (slot x) (slot y))

(deffacts initial
  (counter (step 0))
)

;; Eliminando Percept Passati, Per Evitare Conflitti Tra Dati
(defrule cleanup-old-percepts
  (declare (salience 1000))
  (counter (step ?step))
  ?old-p <- (percept (steps ?s&:(< ?s ?step)))
  =>
  (retract ?old-p)
)

;;Sceglie In Che Direzione Muoversi
(defrule deliberate
  (counter (step ?step))
  (percept (steps ?step)) 
  =>
  (focus INTELLIGENCE)
)

;; MODULO DI GERARCHIA AZIONI

(defmodule INTELLIGENCE (import MAIN ?ALL))

(deffacts directions
  (move-dir right 1 0)
  (move-dir left -1 0)
  (move-dir down 0 1)
  (move-dir up 0 -1)
)
(deffacts pit-actions
  (pit-action up "pit-north")
  (pit-action down "pit-south")
  (pit-action right "pit-east")
  (pit-action left "pit-west")
)

;; Memorizza La Cella Corrente E Salva La Percezione Locale
(defrule memorize-current-cell-and-percept
  (declare (salience 95))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y) (breeze ?b) (stench ?s))
  (not (visited (x ?x) (y ?y)))
  =>
  (assert (visited (x ?x) (y ?y)))
  (assert (safe (x ?x) (y ?y)))
  (assert (cell-percept (x ?x) (y ?y) (breeze ?b) (stench ?s)))
  (assert (not-wumpus (x ?x) (y ?y)))
  (assert (not-pit (x ?x) (y ?y)))
)

;; Se Non Puzza, In Nessuna Cella Adiacente Wumpus
(defrule deduce-no-wumpus
  (declare (salience 90))
  (cell-percept (x ?x) (y ?y) (stench FALSE))
  (move-dir ?dir ?dx ?dy)
  (not (not-wumpus (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  =>
  (assert (not-wumpus (x (+ ?x ?dx)) (y (+ ?y ?dy))))
)

;; Se Non Brezza, Nessuna Cella Adiacente Pozzo
(defrule deduce-no-pit
  (declare (salience 90))
  (cell-percept (x ?x) (y ?y) (breeze FALSE))
  (move-dir ?dir ?dx ?dy)
  (not (not-pit (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  =>
  (assert (not-pit (x (+ ?x ?dx)) (y (+ ?y ?dy))))
)

;; Se Una Cella Non Ha Wumpus E Non Pozzo -> Sicura
(defrule infer-safe-by-elimination
  (declare (salience 88))
  (not-wumpus (x ?x) (y ?y))
  (not-pit (x ?x) (y ?y))
  (not (safe (x ?x) (y ?y)))
  =>
  (assert (safe (x ?x) (y ?y)))
)

;; Se Puzza E 3 Direzioni Su 4 Sono Escluse, La 4 Wumpus
(defrule deduce-exact-wumpus
  (declare (salience 85))
  (cell-percept (x ?x) (y ?y) (stench TRUE))
  (move-dir ?d1 ?dx1 ?dy1)
  (not (not-wumpus (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  (not (wall (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  (not (wumpus-at (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  
  ;; Controllo Di Unicità: Non Deve Esistere Nessun'Altra Direzione Candidata
  (not (and (move-dir ?d2&~?d1 ?dx2 ?dy2)
            (not (not-wumpus (x =(+ ?x ?dx2)) (y =(+ ?y ?dy2))))
            (not (wall (x =(+ ?x ?dx2)) (y =(+ ?y ?dy2))))))
  =>
  (bind ?wx (+ ?x ?dx1))
  (bind ?wy (+ ?y ?dy1))
  (assert (wumpus-at (x ?wx) (y ?wy)))
  (printout t ">>> Il Wumpus e' in (" ?wx "," ?wy ")!" crlf)
)

;; Se Il Wumpus è Stato Trovato, Le Altre Puzze Innocue
(defrule wumpus-is-unique
  (declare (salience 86))
  (wumpus-at (x ?wx) (y ?wy))
  (cell-percept (x ?px) (y ?py) (stench TRUE))
  (move-dir ?dir ?dx ?dy)
  
  ;; Verifichiamo Se La Cella Adiacente Non è Wumpus
  (test (or (neq (+ ?px ?dx) ?wx) (neq (+ ?py ?dy) ?wy)))
  
  ;; Se Non Lo è, Allora Priva Di Wumpus
  (not (not-wumpus (x =(+ ?px ?dx)) (y =(+ ?py ?dy))))
  =>
  (assert (not-wumpus (x (+ ?px ?dx)) (y (+ ?py ?dy))))
  (printout t ">>> So dov'e' il Wumpus, quindi la cella (" (+ ?px ?dx) "," (+ ?py ?dy) ") e' sicura" crlf)
)

;; TRIANGOLAZIONE DEI POZZI
(defrule deduce-exact-pit
  (declare (salience 85))
  (cell-percept (x ?x) (y ?y) (breeze TRUE))
  (move-dir ?d1 ?dx1 ?dy1)
  
  ;; Evita Di Dedurre Pozzi Oltre Il Confine Inesistente 
  (test (>= (+ ?x ?dx1) 0)) 
  (test (>= (+ ?y ?dy1) 0))
  
  (not (not-pit (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  (not (wall (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  (not (pit-at (x =(+ ?x ?dx1)) (y =(+ ?y ?dy1))))
  
  (not (and (move-dir ?d2&~?d1 ?dx2 ?dy2)
            (test (>= (+ ?x ?dx2) 0))
            (test (>= (+ ?y ?dy2) 0))
            (not (not-pit (x =(+ ?x ?dx2)) (y =(+ ?y ?dy2))))
            (not (wall (x =(+ ?x ?dx2)) (y =(+ ?y ?dy2))))))
  =>
  (bind ?px (+ ?x ?dx1))
  (bind ?py (+ ?y ?dy1))
  (assert (pit-at (x ?px) (y ?py)))
)

;; RILEVAMENTO DEGLI SPOSTAMENTI

(defrule detect-wall-bump
  (declare (salience 100))
  (counter (step ?current-step))
  (percept (steps ?current-step) (x ?x) (y ?y))
  ?intention <- (intended-move (step ?past-step&:(< ?past-step ?current-step)) 
                               (x ?nx) (y ?ny) 
                               (from-x ?x) (from-y ?y))
  =>
  (retract ?intention)
  (assert (wall (x ?nx) (y ?ny)))
)

(defrule clear-successful-move-new-cell
  (declare (salience 100))
  (counter (step ?current-step))
  (percept (steps ?current-step) (x ?x) (y ?y))
  ?intention <- (intended-move (step ?past-step&:(< ?past-step ?current-step)) 
                               (from-x ?fx) (from-y ?fy))
  (test (or (neq ?x ?fx) (neq ?y ?fy)))
  (not (visited (x ?x) (y ?y)))
  =>
  (retract ?intention)
  (assert (breadcrumb (x ?x) (y ?y) (came-from-x ?fx) (came-from-y ?fy)))
)

(defrule clear-successful-move-old-cell
  (declare (salience 100))
  (counter (step ?current-step))
  (percept (steps ?current-step) (x ?x) (y ?y))
  ?intention <- (intended-move (step ?past-step&:(< ?past-step ?current-step)) 
                               (from-x ?fx) (from-y ?fy))
  (test (or (neq ?x ?fx) (neq ?y ?fy)))
  (visited (x ?x) (y ?y))
  =>
  (retract ?intention)
)

;; GERARCHIA DELLE AZIONI

;; RACCOLTA DELL'ORO
(defrule grab-gold
  (declare (salience 100))
  (counter (step ?step))
  (percept (steps ?step) (glitter TRUE))
  (not (has-gold)) ;; Controllo per non raccogliere all'infinito
  (not (action))
  =>
  (assert (action (move grab)))
  (assert (has-gold)) ;; L'agente memorizza di avere l'oro
  (printout t "STEP " ?step ": action: grab (Broski, ho trovato l'oro!)" crlf)
)

;; RITORNO ALLA BASE CON L'ORO
(defrule return-with-gold
  (declare (salience 90))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))
  (has-gold)
  
  ;; Condizione: Si Attiva SOLO Se NON Siamo In 0,0
  (test (or (neq ?x 0) (neq ?y 0)))
  
  ;; Trova La Cella Precedente
  (breadcrumb (x ?x) (y ?y) (came-from-x ?px) (came-from-y ?py))
  
  ;; Calcola In Quale Direzione Muoversi Per Tornare Indietro
  (move-dir ?dir ?dx ?dy)
  (test (= ?px (+ ?x ?dx)))
  (test (= ?py (+ ?y ?dy)))
  (not (action))
  =>
  (assert (action (move ?dir)))
  (assert (intended-move (step ?step) (x ?px) (y ?py) (from-x ?x) (from-y ?y)))
)

;; GUESS PIT
(defrule execute-guess-pit
  (declare (salience 80))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))

  ;; Controlla se sappiamo l'esatta posizione di un pozzo
  (pit-at (x ?px) (y ?py))

  ;; Assicurati di NON aver già preso i punti per questo pozzo
  (not (guessed-pit (x ?px) (y ?py)))

  ;; Verifica che il pozzo sia esattamente in una cella adiacente
  (move-dir ?dir ?dx ?dy)
  (test (= ?px (+ ?x ?dx)))
  (test (= ?py (+ ?y ?dy)))

  ;; Recupera la stringa corretta per Python in base alla direzione
  (pit-action ?dir ?p-action)
  (not (action))
  =>
  ;; Manda l'azione a Python e blocca i tentativi futuri per questo specifico pozzo
  (assert (action (move ?p-action)))
  (assert (guessed-pit (x ?px) (y ?py)))
)

;; ESPLORA ZONA SICURA E SCONOSCIUTA
(defrule explore-safe-unvisited
  (declare (salience 60))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))
  (move-dir ?dir ?dx ?dy)
  
  (safe (x ?nx) (y ?ny))
  (test (= ?nx (+ ?x ?dx)))
  (test (= ?ny (+ ?y ?dy)))
  (not (visited (x ?nx) (y ?ny)))
  (not (wall (x ?nx) (y ?ny))) 
  (not (action)) 
  =>
  (assert (action (move ?dir)))
  (assert (intended-move (step ?step) (x ?nx) (y ?ny) (from-x ?x) (from-y ?y)))
  (printout t "STEP " ?step ": Avanzo sicuro verso " ?dir " in (" ?nx "," ?ny ")." crlf)
)

;; BACKTRACK STRATEGICO 
;; Quando ha finito le celle safe da esporare Ma Una Via Sicura Lasciata Indietro
(defrule strategic-backtrack
  (declare (salience 50))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))
  
  ;; Esiste Una Via Sicura Inesplorata?
  (safe (x ?sx) (y ?sy))
  (not (visited (x ?sx) (y ?sy)))
  (not (wall (x ?sx) (y ?sy)))
  
  ;; Se Sì, Torno Indietro
  (breadcrumb (x ?x) (y ?y) (came-from-x ?px) (came-from-y ?py))
  (move-dir ?dir ?dx ?dy)
  (test (= ?px (+ ?x ?dx)))
  (test (= ?py (+ ?y ?dy)))
  (not (action))
  =>
  (assert (action (move ?dir)))
  (assert (intended-move (step ?step) (x ?px) (y ?py) (from-x ?x) (from-y ?y)))
  (printout t "STEP " ?step ": Rilevato pericolo localizzato. Torno indietro verso " ?dir " per cambiare strada." crlf)
)

;; ESPLORAZIONE CALCOLATA
;; Se Nessuna Via Sicura, Avanza Nelle Celle Ignote
(defrule explore-risky-unvisited
  (declare (salience 40))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))
  (move-dir ?dir ?dx ?dy)
  
  (not (visited (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  (not (wall (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  (not (wumpus-at (x =(+ ?x ?dx)) (y =(+ ?y ?dy)))) ;; Non Camminare Wumpus
  (not (pit-at (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))    ;; Evita Pozzi Confermati
  (not (action))
  =>
  (bind ?nx (+ ?x ?dx))
  (bind ?ny (+ ?y ?dy))
  (assert (action (move ?dir)))
  (assert (intended-move (step ?step) (x ?nx) (y ?ny) (from-x ?x) (from-y ?y)))
  (printout t "STEP " ?step ": Nessuna alternativa sicura rimasta! Tento la sorte verso " ?dir " in (" ?nx "," ?ny ")." crlf)
)

;; BACKTRACK DISPERATO
;; (Vicolo Cieco Fisico, Deve Retrocedere)
(defrule desperate-backtrack
  (declare (salience 30))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y))
  
  (breadcrumb (x ?x) (y ?y) (came-from-x ?px) (came-from-y ?py))
  (move-dir ?dir ?dx ?dy)
  (test (= ?px (+ ?x ?dx)))
  (test (= ?py (+ ?y ?dy)))
  (not (action))
  =>
  (assert (action (move ?dir)))
  (assert (intended-move (step ?step) (x ?px) (y ?py) (from-x ?x) (from-y ?y)))
  (printout t "STEP " ?step ": Vicolo cieco totale! Indietreggio verso " ?dir "." crlf)
)

;; RESA (Evita Il Loop Infinito Se Bloccato)
(defrule give-up-if-stuck
  (declare (salience 10))
  (counter (step ?step))
  (not (action))                  ;;Verifica che non sia già stata presa un'azione in questo step
  =>
  (assert (action (move quit)))
)

;; USCITA DAL DUNGEON
(defrule climb-out
  (declare (salience 95))
  (counter (step ?step))
  (percept (steps ?step) (x 0) (y 0))
  (has-gold)
  (not (action))
  =>
  (assert (action (move quit)))
  (printout t "STEP " ?step ": action: climb (Tornato a 0,0 sano e salvo con il bottino! VITTORIA!)" crlf)
)