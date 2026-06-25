;;Agente Che Rischia La Vita, SI Muove Tentando La Sorte
(defmodule MAIN (export ?ALL))

  (deftemplate percept
    (slot x) (slot y)
    (slot steps)      
    (slot breeze)
    (slot stench)
    (slot glitter)
    (slot energy)
  )

  (deftemplate cell
    (slot x)
    (slot y)
    (slot status (default unknown)) ;; Stati: unknown, safe, visited, suspect-pit, suspect-wumpus, pit, wumpus
    (slot breeze (default unknown))
    (slot stench (default unknown))
  )

  (deftemplate counter
    (slot step)
  )

  (deftemplate action
    (slot move)
  )

  (deffacts initial
    (counter (step 0))
  )

  (deffacts grid-offsets
    (offset right 1 0)
    (offset left -1 0)
    (offset up 0 1)
    (offset down 0 -1)
  )

  (defrule deliberate
    (counter (step ?step))
    ;; È buona norma assicurarsi che il percept sia presente 
    ;; prima di passare il controllo all'agente
    (percept) 
    =>
    (focus INTELLIGENCE)
  )


(defmodule INTELLIGENCE (import MAIN ?ALL))

  (deffacts available-moves
    (actions right up left down)
  )

  (defrule grab-gold
    (declare (salience 100))
    (counter (step ?step))
    (percept (glitter yes)) 
    =>
    (assert (action (move grab)))
    (printout t "STEP " ?step ": action: grab (Broski, ho trovato l'oro!)" crlf)
  )

  ;; Memorizza Cella Corrente
  (defrule update-memory
    (declare (salience 90))
    (percept (x ?x) (y ?y) (breeze ?b) (stench ?s))
    ;; Controlla di non averla già marcata come visitata per evitare loop
    ?old-cell <- (cell (x ?x) (y ?y) (status ~visited)) 
    =>
    (retract ?old-cell)
    (assert (cell (x ?x) (y ?y) (status visited) (breeze ?b) (stench ?s)))
  )

  ;; Niente Puzza, Niente Brezza = Celle Adiacenti Non Wumpus Né Pozzo.
  (defrule safe-explore
    (declare (salience 50))
    (counter (step ?step))
    (percept (breeze no) (stench no))
    (actions $?acts)
    =>
    (bind ?r (random 1 (length$ $?acts)))
    (assert (action (move (nth$ ?r $?acts))))
  )

  ;; Questa Regola Scatta Solo Se Puzza o Brezza, L'Agente Non Ha Memoria Quindi Sceglie a Caso
  (defrule danger-zone
    (declare (salience 10))
    (counter (step ?step))
    (percept (breeze ?b) (stench ?s))
    (actions $?acts)
    =>
    (bind ?r (random 1 (length$ $?acts)))
    (assert (action (move (nth$ ?r $?acts))))
  )

  ;; Se La Cella Visitata Sicura, I Vicini Sono Sicuri
  (defrule deduce-safe-neighbors
    (declare (salience 85))
    (cell (x ?x) (y ?y) (status visited) (breeze no) (stench no))
    =>
    (assert (cell (x =(+ ?x 1)) (y ?y) (status safe)))
    (assert (cell (x =(- ?x 1)) (y ?y) (status safe)))
    (assert (cell (x ?x ) (y =(+ ?y 1)) (status safe)))
    (assert (cell (x ?x ) (y =(- ?y 1)) (status safe)))
  )

  ;; Se C'è Brezza, Vicini Sconosciuti Sono Sospetti Pozzi
  (defrule suspect-pit
    (declare (salience 80))
    (percept (x ?x) (y ?y) (breeze yes))
    (offset ?dir ?dx ?dy) ;;Ottiene tutte le direzioni e i loro spostamenti
    ;; Verifica Che La Cella Adiacente Non Sia Già Visitata O Sicura
    (not (cell (x =(+ ?x ?dx)) (y =(+ ?y ?dy)) (status visited|safe)))
    =>
    (assert (cell (x (+ ?x ?dx)) (y (+ ?y ?dy)) (status suspect-pit)))
  )

  ;; Se C'è Puzza, Vicini Sconosciuti Sono Sospetti Wumpus
  (defrule suspect-wumpus
    (declare (salience 80))
    (percept (x ?x) (y ?y) (stench yes))
    (offset ?dir ?dx ?dy)
    ;; Verifica che la cella adiacente non sia già visitata o sicura
    (not (cell (x =(+ ?x ?dx)) (y =(+ ?y ?dy)) (status visited|safe)))
    =>
    (assert (cell (x (+ ?x ?dx)) (y (+ ?y ?dy)) (status suspect-wumpus)))
  )

  ;; Muoviti In Una Cella Adiacente Sicura
  (defrule move-to-safe-unvisited
    (declare (salience 50))
    (counter (step ?step))
    (percept (x ?x) (y ?y))
    (offset ?dir ?dx ?dy)
    ;; Cerca Una Cella Adiacente Sicura
    (cell (x =(+ ?x ?dx)) (y =(+ ?y ?dy)) (status safe))
    ;; Assicuriamoci Di Non Aver Già Deciso Una Mossa In Questo Step
    (not (action (move ?))) 
    =>
    (assert (action (move ?dir)))
  )

  ;; Se Non Ci Sono Celle Sicure Nuove, Torna Indietro Su Una Visitata
  ;; Questa regola scatterà solo se la precedente fallisce (salience più bassa)
  (defrule backtrack-to-visited
    (declare (salience 40))
    (counter (step ?step))
    (percept (x ?x) (y ?y))
    (offset ?dir ?dx ?dy)
    (cell (x =(+ ?x ?dx)) (y =(+ ?y ?dy)) (status visited))
    (not (action (move ?)))
    =>
    (assert (action (move ?dir)))
  )

  ;; Rischia Su Un Sospetto Wumpus, Scatterà Solo Se L'Agente è Bloccato In Un Angolo
  (defrule desperate-move
    (declare (salience 30))
    (counter (step ?step))
    (percept (x ?x) (y ?y))
    (offset ?dir ?dx ?dy)
    (cell (x =(+ ?x ?dx)) (y =(+ ?y ?dy)) (status suspect-wumpus|suspect-pit))
    (not (action (move ?)))
    =>
    (assert (action (move ?dir)))
  )
