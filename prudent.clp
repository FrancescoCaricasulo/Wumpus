;; Agente Prudente, Si Muove Con Cautela E Se Alle Strette Scappa
(defmodule MAIN (export ?ALL))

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

;; Memoria Per Ricordare Dove Abbiamo Già Provato A Indovinare I Pozzi
(deftemplate guessed-pit 
  (slot x) 
  (slot y)
)

;; Gestione Della Navigazione E Del Backtracking
(deftemplate intended-move
  (slot step)
  (slot x) (slot y)
  (slot from-x) (slot from-y)
)

(deftemplate breadcrumb
  (slot x) (slot y)
  (slot came-from-x) (slot came-from-y)
)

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

(deffacts pit-mappings
  (pit-map right pit-east)
  (pit-map left pit-west)
  (pit-map down pit-south)
  (pit-map up pit-north)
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
  (printout t "STEP " ?current-step ": OUCH! (" ?nx "," ?ny ") e' un muro o fuori mappa!" crlf)
)

;;Si muove in una cella nuova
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

;;Si muove in una cella vecchia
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

;; Esce Dal Dungeon
(defrule climb-out
  (declare (salience 95))
  (counter (step ?step))
  ;; Condizione: Si Attiva SOLO Se NON Siamo In 0,0
  (percept (steps ?step) (x 0) (y 0))
  (has-gold)
  (not (action))
  =>
  (assert (action (move quit))) 
  (printout t "STEP " ?step ": action: quit (Tornato a 0,0 sano e salvo con il bottino! VITTORIA!)" crlf)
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
  (printout t "STEP " ?step ": Ho l'oro! Seguo le briciole e torno verso " ?dir " in (" ?px "," ?py ")." crlf)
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

;; Tenta La Sorte Sui Pozzi
(defrule guess-pit-random
  (declare (salience 85))
  (counter (step ?step))
  (percept (steps ?step) (x ?x) (y ?y) (breeze TRUE))
  
  ;; Prendi Una Direzione Possibile
  (move-dir ?dir ?dx ?dy)
  (pit-map ?dir ?pit-action)
  
  (test (>= (+ ?x ?dx) 0))
  (test (>= (+ ?y ?dy) 0))
  
  (not (visited (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  (not (wall (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  
  (not (guessed-pit (x =(+ ?x ?dx)) (y =(+ ?y ?dy))))
  (not (action))
  =>
  (bind ?nx (+ ?x ?dx))
  (bind ?ny (+ ?y ?dy))
  (assert (guessed-pit (x ?nx) (y ?ny)))
  (assert (action (move ?pit-action)))
)

;; BACKTRACK STRATEGICO 
;; Pericolo Ma Una Via Sicura Lasciata Indietro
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
  (not (action))
  =>
  (assert (action (move quit)))
  (printout t "STEP " ?step ": Nessuna mossa logica possibile. Mi arrendo per evitare loop termico!" crlf)
)