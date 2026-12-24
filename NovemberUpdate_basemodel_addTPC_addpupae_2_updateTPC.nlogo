;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;
;            Butterfly-Climate model
;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

extensions [sr matrix gis csv profiler]
;__includes [ "output_handling.nls" "plotting.nls"]
__includes["distribution-utils.nls"]
; https://github.com/DOSull/netlogo-utils/blob/main/distributions-utils.md for information about the negative binomial used to egg size.
;
globals [

  ?
  data

  ; tracks day and year
  day
  month
  year
  date
  leap_year_tracker

  ; adds timestamp to outputhandling
  timestamp

  grid-cell-size ; size of a patch, default = 100 m


  ; Butterfly reporduction
  lifeStageDuration
  meanEggSize
  sdEggSize
  reprosuccssProb ; reproductive success probability

  ; Pupae to Adult stage
   pupaetoadultProb
  pupaetoadultProb_sd


  ; Egg to Larvae stage
  eggtolarvaeProb

  ; Larvae to Pupae stage
  larvaetopupaeProb
  larvaetopupaeProb_w
  meantemp
  val

  ; ok habitat parameters
  eggtolarvaeProb_ok
  pupaetoadultProb_ok
  pupaetoadultProb_ok_sd
  larvaetopupaeProb_ok
  probmove_ok
  survive
  ; patch
  id ; unique patch id

  ; probability of movement
  probmove

  outfile-name
  outfile-name1
  outfile-name2
  outfile-name3
  outfile-name4
  outfile-name5
  outfile-name6
  outfile-name7
  outfile-name8

  ;lists




]


breed [ butterflies butterfly ]
breed [ plants plant ]


plants-own [
  quality ; quality of the plant rated from 0-3 (0 = highest and 3 is lowest quality)
  maxButterfly ; the maximum number of butterflies per patch
  countButterflyMax ; counting how many butterflies on on the plant during movement sub-process

]


patches-own [
  patch-id ; each patch has an individual patch ID number
  plant-density ; density of plants/per patch
  cc_tracker ; keep track of cc
  cc_tracker1 ; keep track of cc
  habitat ; good or bad
  plants-here? ; ture of false
  layer
]

butterflies-own [

  stage ; eggs, larvae, pupae, adult
  patchBorn ; location of patch where eggs were laid
  currentpatch; current patch
  patchdied;
  sex ; male or female
  ageAtStage; age at life stage
  age; age
  reproduction? ; true of false depending on if butterfly is in habitat = good with plants
  numberOfDispersalAttempts ; number of attempts during movement for adults
  adultDistance ; butterfly movement distance
  reproduced? ; true or false if successful reproduction
  lifestageDurationEgg ; set life stage duration for eggs- 139 days (in this model which is Sept 15th to May 1st following year
  lifestageDurationPupae ; set life stage duration for pupae-3 days
  lifestageDurationLarvae ; set life stage duration for larvae-14 days
  dayHatch; keep track of when they become larvae
  lifestageDurationAdults ; set life stage duration for pupae-14 days
  needtomove ; =1 if butterfly is in a bad patch


]

;to fix-file-names
 ; set behaviorspace-run-number (behaviorspace-run-number + 28)
  ;print behaviorspace-run-number  ;; This will help you debug
;end




to setup
  clear-all ; clear-all
  file-close-all
  sr:setup
  (sr:run "data<-read.csv('tmaxdeg_version2.csv',header=FALSE)")
  (sr:run "survival<-read.csv('survival_tpc1_0.2.csv',header=FALSE)")
  reset-ticks

  ;set-current-directory "~/Dropbox/UNR_Research/Simulation_Model/netlogo_katemod/version2/"
  ;file-open "tmeandeg.csv"
  ;let headers file-read-line
  ;let headlist csv:from-row headers
  ;let colcount length headlist
  ;print (word "Found this many columns: " colcount)

  ;let i 0

  ;repeat colcount [
    ;  let determ item i headlist
     ; print (word "column " i " is " determ)
      ;set i ( i + 1 )
   ; ]
 ; print "================================"


  getMaps ; load the rasters
 ; write "Start time: " print date-and-time
  set grid-cell-size 1 ; grid-cell

  (foreach (sort patches) (range count patches) [[p n] ->
    ask p [ set patch-id n ]
  ])
  ;ask patches [ set patch-id id ]

   ;patchID
   ;setup-patches
   setup-plants
   getVariables
  initializePopulation
  setSex
  my-update-plots
  if output-file? [
    open-output-file
  ]
  open-output-file1
  open-output-file2
  open-output-file3
  open-output-file4
  open-output-file5
  open-output-file6
  open-output-file7
  open-output-file8
  sr:set "patchID" [patch-id] of patches with [habitat = "good" or habitat = "ok"]
  sr:run "fixpatchID<-unlist(patchID)"
  sr:run "orderpatchID<-sort(fixpatchID)"
  ;sr:run "print(orderpatchID)"

  ;show range count patches
  ;show sort patches
  ;show n-values count patches [?]
   set day 1
   set year 0
   set leap_year_tracker 0



end


to set-label

  ask patches [
    ifelse count butterflies-here > 0
    [set plabel count butterflies-here]
    [set plabel ""]
  ]

end

to getMaps
;    let yearToLoad start_year ;load start year
  let map_name gis:load-dataset "good_bad_habitat_version2.asc"
  resize-world 0 (gis:width-of map_name - 1) 0 (gis:height-of map_name - 1)
  gis:set-world-envelope-ds gis:envelope-of map_name
  ;set-patch-size 4
  gis:apply-raster map_name layer
  ask patches [if layer >= 1
  [set habitat "good" set pcolor green]
  if layer > 0 and layer < 1
  [set habitat "ok" set pcolor orange ]
  if layer = 0
  [ set habitat "bad" set pcolor yellow ]
  ]
;
;
;
end


to initializePopulation
  Ask patches with[pcolor = green ][
    sprout-butterflies num_butterflies  [
    set color black
    set shape "butterfly"
    set stage "egg"
    set heading 0
    set sex "undefined"
    if habitat = "good" or habitat = "ok" [set reproduction? true]
    set lifestageDurationEgg 200
    ;set numberOfDispersalAttempts 0
    set needtomove false
    set reproduced? false
    ] ; randomly place butterflies on landscape
  ]

  Ask patches with[pcolor = orange ][
    sprout-butterflies num_butterflies / 10  [
    set color black
    set shape "butterfly"
    set stage "egg"
    set heading 0
    set sex "undefined"
    if habitat = "good" or habitat = "ok" [set reproduction? true]
    set lifestageDurationEgg 200
    set numberOfDispersalAttempts 0
    set needtomove false
    set reproduced? false
    ] ; randomly place butterflies on landscape
  ]


end

;to setup-patches


    ;ask n-of (p-green * count patches) patches [
    ;ask patches with [pxcor < 1][
    ;set pcolor green
    ;set habitat "good"
   ; ]

    ;ask patches with [pycor > 20][
    ;set pcolor green
    ;set habitat "good"
    ;]

    ;ask patches with [pxcor < 1][
    ;set pcolor green
    ;set habitat "good"
    ;]
  ; ask patches with [ pcolor != green ]
  ;[
    ;set habitat "bad"
   ; set pcolor yellow
 ; ]

;end

to patchID

  (foreach (sort patches)[
  set patch-id id
  set id id + 1
  ])

  ;ask patches [
  ; set patch-id id
  ; set id id + 1
  ;]

end

to setup-plants

  ask n-of (p-density * count patches with [ habitat = "good" ]) patches with [ habitat = "good" ]
  [sprout-plants  random-normal mean-plants sd-plants
  set plants-here? true]
  ask plants [
    set quality random 4
    set color red
    set shape "plant"
    set size 0.25
    set maxButterfly 10 ; number of butterflies per plant
  ]

    ask n-of (p-density * count patches with [ habitat = "ok" ]) patches with [ habitat = "ok" ]
  [sprout-plants  random-normal mean-plants sd-plants
  set plants-here? true]
  ask plants [
    set quality random 4
    set color red
    set shape "plant"
    set size 0.25
    set maxButterfly 10 ; number of butterflies per plant
  ]

end


to getVariables
  set reprosuccssProb 0.9
  set  meanEggSize 150
  set  sdEggSize   10

  ; Setting stage probabilities
  set eggtolarvaeProb 0.8
  set pupaetoadultProb 0.8
  set larvaetopupaeProb 0.8

  ; Setting stage probabilities
  set eggtolarvaeProb_ok 0.7
  set pupaetoadultProb_ok 0.7
  set larvaetopupaeProb_ok 0.7

  set  probmove 0.1
  set  probmove_ok 0.1



   ; Setting timestamp to output handling
  let currentTime date-and-time
  set timestamp (word substring currentTime 23 27 "_" substring currentTime 19 22 "_" substring currentTime 16 18 "_" substring currentTime 0 2 "_" substring currentTime 3 5 "_" substring currentTime 6 8 "_" substring currentTime 9 12 "_" substring currentTime 13 15)

 ; Plants



  ; create lists for storage later

  ;set larvaedens []  ;larval density per time step
  ;set pop [] ; number of individuals per life stage

end

to setSex
  ask n-of num_males butterflies [
    set sex "m"
    set color black
  ]

  ask butterflies with [ sex = "undefined"]
  [ set sex "f"
    set color white
  ]

end



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;    GO     ;;;;;;;;;;

to go
  ;if file-at-end? [ stop ]

 ; set data csv:from-row file-read-line
  eggtolarvae
  larvaetopupae
  regulate-population-size
  pupaetoadult
  reproduce
  growadults
  moveAdults
  set-label
  ask patches [set cc_tracker 0]
  ask patches [set cc_tracker1 0]
  my-update-plots
  if output-file? [
    update-file

  ]

    if year > Years_to_simulate [file-close stop] ; only run for the set number of years;
    if not any? butterflies [file-close write "End Time:" print date-and-time stop ]

  ;print data

   tick
   set day day  + 1
   if leap_year_tracker < 4
   [if day > 365 [reset]]
   if leap_year_tracker = 4
   [if day > 366 [reset]]
  show leap_year_tracker



end



to reset
  set day 1
  set year year + 1
  ifelse leap_year_tracker = 4
  [set leap_year_tracker 1]
  [set leap_year_tracker leap_year_tracker + 1]
end


to growadults

  ask butterflies with [ stage = "adult" ]
  [
    set age age + 1
    set ageAtStage ageAtStage + 1
    file-open outfile-name6
    file-write ticks
    file-write day
    file-write year
    ask patch-here [file-write patch-id]
    file-write who
    file-print ""
    file-close
    if reproduced? = true ; butterflies die if they have reproduced - this was removed at some point, do we want it back?
    [file-open outfile-name5
    ask patch-here [file-write patch-id]
    file-write who
    file-write numberOfDispersalAttempts
    file-print ""
    file-close
    ]

    if ageAtStage > lifestageDurationAdults
    [file-open outfile-name4
    file-write ticks
    ask patch-here [file-write patch-id]
    file-write who
    file-write numberOfDispersalAttempts
    file-print ""
    file-close
    die]
  ]

end

to Eggtolarvae

  ask butterflies with [ stage = "egg" ]
 [
    set age age + 1
    set ageAtStage ageAtStage + 1

    if [habitat] of patch-here = "good"[
    if ageAtStage > lifestageDurationEgg [
        set survive random-float 1
    ifelse survive < eggtolarvaeProb and day > 100 and day < 250
        [set stage "larvae"
          set ageAtStage 0
          set lifestageDurationLarvae round random-normal 35 8
          set dayHatch ticks
        ]
        [die]
  ]
    ]
    if [habitat] of patch-here = "ok"[
    if ageAtStage > lifestageDurationEgg [
        set survive random-float 1
    ifelse survive < eggtolarvaeProb_ok and day > 100 and day < 250
        [set stage "larvae"
          set ageAtStage 0
          set lifestageDurationLarvae round random-normal 35 8
          set dayHatch ticks
        ]
        [die]
  ]
    ]

  ]

end



to LarvaetoPupae

  ask butterflies with [ stage = "larvae"]

  [set age age + 1
   set ageAtStage ageAtStage + 1

    if [habitat] of patch-here = "good"[

      if ageAtStage > lifestageDurationLarvae [

        ifelse year > 10 [
        sr:set "start" (dayHatch - 4070)
        sr:set "finish" (dayHatch - 4070) + lifeStageDurationLarvae
        sr:set "patch" patch-id
        ;sr:set "Intercept" Intercept
        ;sr:set "Beta" Beta
        ;sr:run "print(start)"
        ;sr:run "print(finish)"
        ;sr:run "keep <- data[c(start:(finish-1)),1]"
        sr:run "col<-which(orderpatchID==patch)"
        sr:run "keep<-data[c(start:(finish-1)),col]"
        sr:run "meantemp<-round(mean(keep),2)"
        sr:run "val<-survival[survival[,1]==meantemp,2]"
        ;sr:run "prob1<- val / (max(survival[,2]))"
        ;sr:run "if (Beta > 0) {Intercept<--(Intercept)}"
        ;sr:run "prob<-exp(Intercept+(Beta*meantemp))/(1+exp(Intercept+(Beta*meantemp)))"
        ;sr:run "prob1 <- (prob * 1)"
        ;sr:run "print(meantemp)"
        set  meantemp sr:runresult "meantemp"
        ;set  larvaetopupaeProb_w sr:runresult "prob1"
        set  larvaetopupaeProb_w sr:runresult "val"
        set val sr:runresult "val"
        file-open outfile-name3
        file-write ticks
        file-write meantemp
        file-write val
        file-write larvaetopupaeProb_w
        ask patch-here [file-write patch-id]
        file-write who
        file-print ""
        file-close

        ;let larvae-count count butterflies-here with [stage = "larvae"]
        ;ifelse larvae-count < (carrying-capacity * 0.05)[
        ;file-open outfile-name2
        ;file-write ticks
        ;file-write "negative dd"
        ;file-write larvae-count
        ;file-write patch-id
        ;file-write (larvaetopupaeProb_w + 0.3)
        ;file-write who
        ;file-print ""
        ;file-close

          ifelse random-float 1 < larvaetopupaeProb_w [
          set stage "pupae"
          set ageAtStage 0
          set lifestageDurationPupae round random-normal 15 3]
          [die]
        ]

        ;[ifelse random-float 1 < larvaetopupaeProb_w [
        ;set stage "pupae"
        ;set ageAtStage 0
        ;set lifestageDurationPupae round random-normal 15 3
        ;][die]]

        ;] ;ifelse year > 10

        ;[let larvae-count count butterflies-here with [stage = "larvae"] ;if year <10
        ;ifelse larvae-count < (carrying-capacity * 0.05)[
        ;  file-open outfile-name2
        ;file-write ticks
        ;file-write "negative dd no weather"
        ;file-write larvae-count
        ;file-write patch-id
        ;file-write (larvaetopupaeProb + 0.3)
        ;file-write who
        ;file-print ""
        ;file-close
         [ifelse random-float 1 < larvaetopupaeProb[
          set stage "pupae"
          set ageAtStage 0
          set lifestageDurationPupae round random-normal 15 3]
          [die]
        ]
        ;[ ifelse random-float 1 < larvaetopupaeProb
        ;  [
         ;   set stage "pupae"
          ;  set ageAtStage 0
           ; set lifestageDurationPupae round random-normal 15 3
          ;]

          ;[die]
        ]
    ]


    if [habitat] of patch-here = "ok"[

      if ageAtStage > lifestageDurationLarvae [

        ifelse year > 10 [
        sr:set "start" (dayHatch - 4070)
        sr:set "finish" (dayHatch - 4070) + lifeStageDurationLarvae
        sr:set "patch" patch-id
        sr:set "Intercept" Intercept
        sr:set "Beta" Beta
        ;sr:run "print(start)"
        ;sr:run "print(finish)"
        ;sr:run "keep <- data[c(start:(finish-1)),1]"
        sr:run "col<-which(orderpatchID==patch)"
        sr:run "keep<-data[c(start:(finish-1)),col]"
        sr:run "meantemp<-round(mean(keep),2)"
        sr:run "val<-survival[survival[,1]==meantemp,2]"
        ;sr:run "prob1<- val / (max(survival[,2]))"
        ;sr:run "if (Beta > 0) {Intercept<--(Intercept)}"
        ;sr:run "prob<-exp(Intercept+(Beta*meantemp))/(1+exp(Intercept+(Beta*meantemp)))"
        ;sr:run "prob1 <- (prob * 1)"
        ;sr:run "print(meantemp)"
        set  meantemp sr:runresult "meantemp"
        ;set  larvaetopupaeProb_w sr:runresult "prob1"
        set  larvaetopupaeProb_w sr:runresult "val"
        set val sr:runresult "val"
        file-open outfile-name3
        file-write ticks
        file-write meantemp
        file-write val
        file-write larvaetopupaeProb_w
        ask patch-here [file-write patch-id]
        file-write who
        file-print ""
        file-close

          ;let larvae-count count butterflies-here with [stage = "larvae"]
          ;ifelse larvae-count < (carrying-capacity * 0.05)[
          ;file-open outfile-name2
        ;file-write ticks
        ;file-write "negative dd"
        ;file-write larvae-count
        ;file-write patch-id
        ;file-write (larvaetopupaeProb_w + 0.3)
        ;file-write who
        ;file-print ""
        ;file-close
          ifelse random-float 1 < larvaetopupaeProb_w [
          set stage "pupae"
          set ageAtStage 0
          set lifestageDurationPupae round random-normal 15 3]
          [die]
        ]


        ;[ifelse random-float 1 < larvaetopupaeProb_w [
        ;set stage "pupae"
        ;set ageAtStage 0
        ;set lifestageDurationPupae round random-normal 15 3
        ;]
        ;[die]
        ;]
        ;]

        ;[let larvae-count count butterflies-here with [stage = "larvae"]
        ;ifelse larvae-count < (carrying-capacity * 0.05)[
        ;file-open outfile-name2
        ;file-write ticks
        ;file-write "negative dd no weather"
        ;file-write larvae-count
        ;file-write patch-id
        ;file-write (larvaetopupaeProb + 0.3)
        ;file-write who
        ;file-print ""
        ;file-close
          [ifelse random-float 1 < larvaetopupaeProb_ok[
           set stage "pupae"
           set ageAtStage 0
           set lifestageDurationPupae round random-normal 15 3]
          [die]
          ]
      ]

      ;[ifelse random-float 1 < larvaetopupaeProb_ok
      ;[
      ;  set stage "pupae"
      ;  set ageAtStage 0
      ;  set lifestageDurationPupae round random-normal 15 3
      ;]

    ;[die]
     ;   ]
    ]
  ]


end

to PupaetoAdult

  ask butterflies with [ stage = "pupae"]
  [
    set age age + 1
    set ageAtStage ageAtStage + 1
    if [habitat] of patch-here = "good" and ageAtStage > lifestageDurationPupae [
      set pupaetoadultProb_sd 0.05 + random-float 0.95
      set survive random-float 1
      file-open outfile-name8
        file-write ticks
        ask patch-here [file-write patch-id]
        file-write pupaetoadultProb_sd
        file-write who
        file-write survive
        file-print ""
        file-close

    ifelse  survive < pupaetoadultProb_sd
    [
       set stage "adult"
       set ageAtStage 0
       set  lifestageDurationAdults round random-normal 25 5
       ifelse random-float 1 < 0.5 [ set sex "m"] [set sex "f" ] ; 50% chance of being female or male

  ]
    [ die ]

  ]

    if [habitat] of patch-here = "ok" and ageAtStage > lifestageDurationPupae [
     set pupaetoadultProb_ok_sd 0.05 + random-float 0.95
      set survive random-float 1
      file-open outfile-name8
        file-write ticks
        ask patch-here [file-write patch-id]
        file-write pupaetoadultProb_ok_sd
        file-write who
        file-write survive
        file-print ""
        file-close

    ifelse  survive < pupaetoadultProb_ok_sd

    [
       set stage "adult"
       set ageAtStage 0
       set  lifestageDurationAdults round random-normal 25 5
       ifelse random-float 1 < 0.5 [ set sex "m"] [set sex "f" ] ; 50% chance of being female or male


      ]
    [ die ]

  ]

  ]

end


to moveAdults ;

  let distToMove random-normal 5 5
  ask butterflies with [stage = "adult"]
  [
    if random-float 1 < probmove or needtomove = true
    [
      rt random-float 360 ; random direction
      fd distToMove; move forward
                  ]
    ifelse [habitat] of patch-here = "good" or [habitat] of patch-here = "ok"; if this is a good patch
    [
      set reproduction? true
      ;set adultDistance distToMove ; track distance
      set numberOfDispersalAttempts numberOfDispersalAttempts + 1
      set currentpatch patch-here
    ]

    [
      set numberOfDispersalAttempts numberOfDispersalAttempts + 1
      set needtomove true
      set reproduction? false
    ]
    ]
    ;ask plants-here [

     ; let countButterflies count butterflies-here with [ stage = "adult"]

      ;if countButterflies < maxButterfly
     ;[
      ;    ask butterflies-here with [ stage = "adult" ]
      ;set countButterflyMax countButterflies
  ;FALSE: NO PLANTS, Then do the following:

; [
 ;         ifelse numberOfDispersalAttempts < 3 ; check if attempts are  already
  ;    [
   ;     set numberOfDispersalAttempts numberOfDispersalAttempts + 1 ; if not, increment number of tries and move again
    ;    moveAdults
     ;     ]
      ;[ die ] ; after 3 attempts, die

      ;]
;]
 ; ]
end



to reproduce



  ;; patch = [habitat = "good" and with plant]


  ask butterflies with [reproduction? = true and sex = "f" and stage = "adult" and reproduced? = false] [
    if any? butterflies-here with [sex = "m"] [
    if random-float 1 < reprosuccssProb [  ; if random number below probability, then make offspring

     let numOff round random-negative-binomial-with-mean-vmr meanEggSize sdEggSize ; determine offpsing to produce per female
       file-open outfile-name7
        file-write ticks
        file-write numoff
        file-write patch-id
        file-write who
        file-print ""
        file-close
      hatch numOff [  ;; This is where we set the eggs attributes

        set stage "egg"
        set age 0
        set ageAtStage 0
        set lifestageDurationEgg round random-normal 315 10
        set patchBorn patch-here
        set numberOfDispersalAttempts 0
        set needtomove false
        set reproduction? true
      ]
      set reproduced? true
      ]
   ]
  ]

end


to regulate-population-size  ; Kills turtles in excess of the carrying capacity, in each of the two habitats seperately
; reset-timer ; used to test which procedures are slowing the model down
  ask patches with [habitat = "good"] [if count butterflies-here with [stage = "larvae"] >= carrying-capacity and cc_tracker = 0
    [let larvae-count count butterflies-here with [stage = "larvae"]
     ; if larvae-count >= (carrying-capacity / 2) and cc_tracker = 0
      ;next file
        let chance-to-die (larvae-count - (carrying-capacity / 2)) / larvae-count
        set cc_tracker 1
        file-open outfile-name2
        file-write ticks
        file-write chance-to-die
        file-write patch-id
        ;file-write who
        file-print ""
        file-close
        ask butterflies-here with [stage = "larvae"]

     [if random-float 1 < chance-to-die [die] ]
  ]]

  ask patches with [habitat = "ok"] [if count butterflies-here with [stage = "larvae"] >= carrying-capacity and cc_tracker = 0
    [let larvae-count count butterflies-here with [stage = "larvae"]
     ; if larvae-count >= (carrying-capacity / 2) and cc_tracker = 0
      ;next file
        let chance-to-die (larvae-count - ((carrying-capacity / 2) / 2)) / larvae-count
        set cc_tracker 1
        file-open outfile-name2
        file-write ticks
        file-write chance-to-die
        file-write patch-id
        ;file-write who
        file-print ""
        file-close
        ask butterflies-here with [stage = "larvae"]

     [if random-float 1 < chance-to-die [die] ]
  ]]

  ask patches [if count butterflies-here with [stage = "egg"] >= (carrying-capacity * 3) and cc_tracker1 = 0
    [let egg-count count butterflies-here with [stage = "egg"]
        let chance-to-die (egg-count - ((carrying-capacity * 3) / 2)) / egg-count
        set cc_tracker1 1
        ask butterflies-here with [stage = "egg"]

     [if random-float 1 < chance-to-die [die] ]
  ]]
;  output-print word "white habitat pop size: " count turtles with [pcolor = white]



; To test which procedures are slowing down the model:
;  output-print word "regulate-population-size procedure duration: " timer
end

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;            REPORTING EVENTS            ;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; update of graphs
to my-update-plots
  ;; the bug size histogram
  ;set-current-plot "bug-size distribution"
  ;set-plot-y-range 0 20
  ;histogram [bug-size] of bugs

  ;; the abundance plots
  ;; the plot of predator abundance is not really needed,
  ;; but shows how to make two lines in a plot
  set-current-plot "abundance"
 ; set-current-plot-pen "butterflies"
  plot count butterflies
  ;set-current-plot-pen "predators"
  ;plot count predators
end

;; create an output file
to open-output-file
  set outfile-name (word "output_bsrun"behaviorspace-run-number".txt" );; could use user-new-file here to specify file name
  if file-exists? outfile-name [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name
  ]
  file-open outfile-name
  file-write "Time_step day year count_eggs count_larvae count_pupae count_adults count_per_patch"
  file-print ""
  file-close
end



to open-output-file1
  set outfile-name1 (word "output_1_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name1 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name1
  ]
  file-open outfile-name1
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  file-write sd-plants
  file-write ""
  file-write p-density
  file-write ""
  file-write carrying-capacity
  file-write ""
  file-write num_males
  file-write ""
  file-write num_butterflies
  file-write ""
  file-write Intercept
  file-write ""
  file-write mean-plants
  file-write ""
  file-write years_to_simulate
  file-write ""
  file-write Beta
  file-write ""
  ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor file-write habitat]
  file-write ""
  ask patches with [pcolor = orange] [file-write patch-id file-write pxcor file-write pycor file-write habitat]
  file-close
end
;; file update
to update-file
  ;; opening and closing the file for each write is 'cleaner'
  ;; it avoids half-written lines if the model is stopped
  file-open outfile-name
  file-write ticks
  file-write day
  file-write year
  file-write count butterflies with [stage = "egg"]
  file-write count butterflies with [stage = "larvae"]
  file-write count butterflies with [stage = "pupae"]
  file-write count butterflies with [stage = "adult"]
  file-write [count butterflies-here] of patches with [habitat = "good"]
  ask patches with [habitat = "good"] [file-write count butterflies-here with [stage = "egg"] file-write patch-id]
  ask patches with [habitat = "good"] [file-write count butterflies-here with [stage = "larvae"] file-write patch-id]
  ask patches with [habitat = "good"] [file-write count butterflies-here with [stage = "pupae"] file-write patch-id]
  ask patches with [habitat = "good"] [file-write count butterflies-here with [stage = "adult"] file-write patch-id]
  ask patches with [habitat = "ok"] [file-write count butterflies-here with [stage = "egg"] file-write patch-id]
  ask patches with [habitat = "ok"] [file-write count butterflies-here with [stage = "larvae"] file-write patch-id]
  ask patches with [habitat = "ok"] [file-write count butterflies-here with [stage = "pupae"] file-write patch-id]
  ask patches with [habitat = "ok"] [file-write count butterflies-here with [stage = "adult"] file-write patch-id]
  ;ask butterflies with [stage = "adult"] [file-write numberOfDispersalAttempts]

 ;ask patches [file-write patch-id file-write plabel]

  ;file-write [count butterflies-here] of patches with [pycor = 1]

  ;file-write mean [bug-size] of bugs
  ;file-write max [bug-size] of bugs
  file-print ""
  file-close

end


to open-output-file2
  set outfile-name2 (word "output_2_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name2 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name2
  ]
  file-open outfile-name2
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file3
  set outfile-name3 (word "output_3_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name3 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name3
  ]
  file-open outfile-name3
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file4
  set outfile-name4 (word "output_4_bsrun"behaviorspace-run-number".txt");; could use user-new-file here to specify file name
  if file-exists? outfile-name4 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name4
  ]
  file-open outfile-name4
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file5
  set outfile-name5 (word "output_5_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name5 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name5
  ]
  file-open outfile-name5
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file6
  set outfile-name6 (word "output_6_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name6 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name6
  ]
  file-open outfile-name6
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file7
  set outfile-name7 (word "output_7_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name7 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name7
  ]
  file-open outfile-name7
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end

to open-output-file8
  set outfile-name8 (word "output_8_bsrun"behaviorspace-run-number".txt") ;; could use user-new-file here to specify file name
  if file-exists? outfile-name8 [ ;; delete any existing file
    file-close ;; file must be closed to delete it
    file-delete outfile-name8
  ]
  file-open outfile-name8
  file-write ""
  file-print ""
  ;ask patches [file-write patch-id file-write pxcor file-write pycor]
  ;file-print ""
  ;ask patches with [pcolor = green] [file-write patch-id file-write pxcor file-write pycor]
  file-close
end
@#$#@#$#@
GRAPHICS-WINDOW
217
10
667
435
-1
-1
13.0
1
10
1
1
1
0
1
1
1
0
33
0
31
0
0
1
ticks
30.0

INPUTBOX
8
144
199
204
num_butterflies
300.0
1
0
Number

INPUTBOX
832
139
918
199
p-density
1.0
1
0
Number

INPUTBOX
832
11
916
71
mean-plants
100.0
1
0
Number

INPUTBOX
832
76
916
136
sd-plants
0.01
1
0
Number

INPUTBOX
8
208
198
268
num_males
150.0
1
0
Number

INPUTBOX
7
272
199
332
years_to_simulate
50.0
1
0
Number

BUTTON
11
25
77
58
setup
setup
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

BUTTON
92
25
155
58
NIL
go
T
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

BUTTON
129
72
192
105
step
go
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
0

MONITOR
938
10
1020
55
count eggs
count butterflies with [stage = \"egg\"]
17
1
11

MONITOR
937
59
1026
104
count larvae
count butterflies with [stage = \"larvae\"]
17
1
11

MONITOR
938
108
1028
153
count pupae
count butterflies with [stage = \"pupae\"]
17
1
11

MONITOR
938
157
1028
202
count adults
count butterflies with [stage = \"adult\"]
17
1
11

MONITOR
939
205
996
250
NIL
day
17
1
11

MONITOR
939
252
996
297
NIL
year
17
1
11

INPUTBOX
7
337
199
397
carrying-capacity
200.0
1
0
Number

SWITCH
8
108
137
141
output-file?
output-file?
0
1
-1000

PLOT
1340
675
1540
825
abundance
NIL
NIL
0.0
10.0
0.0
10.0
true
false
"" ""
PENS
"default" 1.0 0 -16777216 true "" "plot count turtles"

INPUTBOX
209
444
437
504
Intercept
3.62
1
0
Number

INPUTBOX
440
444
669
504
Beta
-0.122
1
0
Number

BUTTON
154
552
1444
585
check times
setup                  ;; set up the model\nprofiler:start         ;; start profiling\nrepeat 30 [ go ]       ;; run something you want to measure\nprofiler:stop          ;; stop profiling\nprint profiler:report  ;; view the results\nprofiler:reset         ;; clear the data
NIL
1
T
OBSERVER
NIL
NIL
NIL
NIL
1

@#$#@#$#@
## WHAT IS IT?

(a general understanding of what the model is trying to show or explain)

## HOW IT WORKS

(what rules the agents use to create the overall behavior of the model)

## HOW TO USE IT

(how to use the model, including a description of each of the items in the Interface tab)

## THINGS TO NOTICE

(suggested things for the user to notice while running the model)

## THINGS TO TRY

(suggested things for the user to try to do (move sliders, switches, etc.) with the model)

## EXTENDING THE MODEL

(suggested things to add or change in the Code tab to make the model more complicated, detailed, accurate, etc.)

## NETLOGO FEATURES

(interesting or unusual features of NetLogo that the model uses, particularly in the Code tab; or where workarounds were needed for missing features)

## RELATED MODELS

(models in the NetLogo Models Library and elsewhere which are of related interest)

## CREDITS AND REFERENCES

(a reference to the model's URL on the web if it has one, as well as any other necessary credits, citations, and links)
@#$#@#$#@
default
true
0
Polygon -7500403 true true 150 5 40 250 150 205 260 250

airplane
true
0
Polygon -7500403 true true 150 0 135 15 120 60 120 105 15 165 15 195 120 180 135 240 105 270 120 285 150 270 180 285 210 270 165 240 180 180 285 195 285 165 180 105 180 60 165 15

arrow
true
0
Polygon -7500403 true true 150 0 0 150 105 150 105 293 195 293 195 150 300 150

box
false
0
Polygon -7500403 true true 150 285 285 225 285 75 150 135
Polygon -7500403 true true 150 135 15 75 150 15 285 75
Polygon -7500403 true true 15 75 15 225 150 285 150 135
Line -16777216 false 150 285 150 135
Line -16777216 false 150 135 15 75
Line -16777216 false 150 135 285 75

bug
true
0
Circle -7500403 true true 96 182 108
Circle -7500403 true true 110 127 80
Circle -7500403 true true 110 75 80
Line -7500403 true 150 100 80 30
Line -7500403 true 150 100 220 30

butterfly
true
0
Polygon -7500403 true true 150 165 209 199 225 225 225 255 195 270 165 255 150 240
Polygon -7500403 true true 150 165 89 198 75 225 75 255 105 270 135 255 150 240
Polygon -7500403 true true 139 148 100 105 55 90 25 90 10 105 10 135 25 180 40 195 85 194 139 163
Polygon -7500403 true true 162 150 200 105 245 90 275 90 290 105 290 135 275 180 260 195 215 195 162 165
Polygon -16777216 true false 150 255 135 225 120 150 135 120 150 105 165 120 180 150 165 225
Circle -16777216 true false 135 90 30
Line -16777216 false 150 105 195 60
Line -16777216 false 150 105 105 60

car
false
0
Polygon -7500403 true true 300 180 279 164 261 144 240 135 226 132 213 106 203 84 185 63 159 50 135 50 75 60 0 150 0 165 0 225 300 225 300 180
Circle -16777216 true false 180 180 90
Circle -16777216 true false 30 180 90
Polygon -16777216 true false 162 80 132 78 134 135 209 135 194 105 189 96 180 89
Circle -7500403 true true 47 195 58
Circle -7500403 true true 195 195 58

circle
false
0
Circle -7500403 true true 0 0 300

circle 2
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240

cow
false
0
Polygon -7500403 true true 200 193 197 249 179 249 177 196 166 187 140 189 93 191 78 179 72 211 49 209 48 181 37 149 25 120 25 89 45 72 103 84 179 75 198 76 252 64 272 81 293 103 285 121 255 121 242 118 224 167
Polygon -7500403 true true 73 210 86 251 62 249 48 208
Polygon -7500403 true true 25 114 16 195 9 204 23 213 25 200 39 123

cylinder
false
0
Circle -7500403 true true 0 0 300

dot
false
0
Circle -7500403 true true 90 90 120

face happy
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 255 90 239 62 213 47 191 67 179 90 203 109 218 150 225 192 218 210 203 227 181 251 194 236 217 212 240

face neutral
false
0
Circle -7500403 true true 8 7 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Rectangle -16777216 true false 60 195 240 225

face sad
false
0
Circle -7500403 true true 8 8 285
Circle -16777216 true false 60 75 60
Circle -16777216 true false 180 75 60
Polygon -16777216 true false 150 168 90 184 62 210 47 232 67 244 90 220 109 205 150 198 192 205 210 220 227 242 251 229 236 206 212 183

fish
false
0
Polygon -1 true false 44 131 21 87 15 86 0 120 15 150 0 180 13 214 20 212 45 166
Polygon -1 true false 135 195 119 235 95 218 76 210 46 204 60 165
Polygon -1 true false 75 45 83 77 71 103 86 114 166 78 135 60
Polygon -7500403 true true 30 136 151 77 226 81 280 119 292 146 292 160 287 170 270 195 195 210 151 212 30 166
Circle -16777216 true false 215 106 30

flag
false
0
Rectangle -7500403 true true 60 15 75 300
Polygon -7500403 true true 90 150 270 90 90 30
Line -7500403 true 75 135 90 135
Line -7500403 true 75 45 90 45

flower
false
0
Polygon -10899396 true false 135 120 165 165 180 210 180 240 150 300 165 300 195 240 195 195 165 135
Circle -7500403 true true 85 132 38
Circle -7500403 true true 130 147 38
Circle -7500403 true true 192 85 38
Circle -7500403 true true 85 40 38
Circle -7500403 true true 177 40 38
Circle -7500403 true true 177 132 38
Circle -7500403 true true 70 85 38
Circle -7500403 true true 130 25 38
Circle -7500403 true true 96 51 108
Circle -16777216 true false 113 68 74
Polygon -10899396 true false 189 233 219 188 249 173 279 188 234 218
Polygon -10899396 true false 180 255 150 210 105 210 75 240 135 240

house
false
0
Rectangle -7500403 true true 45 120 255 285
Rectangle -16777216 true false 120 210 180 285
Polygon -7500403 true true 15 120 150 15 285 120
Line -16777216 false 30 120 270 120

leaf
false
0
Polygon -7500403 true true 150 210 135 195 120 210 60 210 30 195 60 180 60 165 15 135 30 120 15 105 40 104 45 90 60 90 90 105 105 120 120 120 105 60 120 60 135 30 150 15 165 30 180 60 195 60 180 120 195 120 210 105 240 90 255 90 263 104 285 105 270 120 285 135 240 165 240 180 270 195 240 210 180 210 165 195
Polygon -7500403 true true 135 195 135 240 120 255 105 255 105 285 135 285 165 240 165 195

line
true
0
Line -7500403 true 150 0 150 300

line half
true
0
Line -7500403 true 150 0 150 150

pentagon
false
0
Polygon -7500403 true true 150 15 15 120 60 285 240 285 285 120

person
false
0
Circle -7500403 true true 110 5 80
Polygon -7500403 true true 105 90 120 195 90 285 105 300 135 300 150 225 165 300 195 300 210 285 180 195 195 90
Rectangle -7500403 true true 127 79 172 94
Polygon -7500403 true true 195 90 240 150 225 180 165 105
Polygon -7500403 true true 105 90 60 150 75 180 135 105

plant
false
0
Rectangle -7500403 true true 135 90 165 300
Polygon -7500403 true true 135 255 90 210 45 195 75 255 135 285
Polygon -7500403 true true 165 255 210 210 255 195 225 255 165 285
Polygon -7500403 true true 135 180 90 135 45 120 75 180 135 210
Polygon -7500403 true true 165 180 165 210 225 180 255 120 210 135
Polygon -7500403 true true 135 105 90 60 45 45 75 105 135 135
Polygon -7500403 true true 165 105 165 135 225 105 255 45 210 60
Polygon -7500403 true true 135 90 120 45 150 15 180 45 165 90

sheep
false
15
Circle -1 true true 203 65 88
Circle -1 true true 70 65 162
Circle -1 true true 150 105 120
Polygon -7500403 true false 218 120 240 165 255 165 278 120
Circle -7500403 true false 214 72 67
Rectangle -1 true true 164 223 179 298
Polygon -1 true true 45 285 30 285 30 240 15 195 45 210
Circle -1 true true 3 83 150
Rectangle -1 true true 65 221 80 296
Polygon -1 true true 195 285 210 285 210 240 240 210 195 210
Polygon -7500403 true false 276 85 285 105 302 99 294 83
Polygon -7500403 true false 219 85 210 105 193 99 201 83

square
false
0
Rectangle -7500403 true true 30 30 270 270

square 2
false
0
Rectangle -7500403 true true 30 30 270 270
Rectangle -16777216 true false 60 60 240 240

star
false
0
Polygon -7500403 true true 151 1 185 108 298 108 207 175 242 282 151 216 59 282 94 175 3 108 116 108

target
false
0
Circle -7500403 true true 0 0 300
Circle -16777216 true false 30 30 240
Circle -7500403 true true 60 60 180
Circle -16777216 true false 90 90 120
Circle -7500403 true true 120 120 60

tree
false
0
Circle -7500403 true true 118 3 94
Rectangle -6459832 true false 120 195 180 300
Circle -7500403 true true 65 21 108
Circle -7500403 true true 116 41 127
Circle -7500403 true true 45 90 120
Circle -7500403 true true 104 74 152

triangle
false
0
Polygon -7500403 true true 150 30 15 255 285 255

triangle 2
false
0
Polygon -7500403 true true 150 30 15 255 285 255
Polygon -16777216 true false 151 99 225 223 75 224

truck
false
0
Rectangle -7500403 true true 4 45 195 187
Polygon -7500403 true true 296 193 296 150 259 134 244 104 208 104 207 194
Rectangle -1 true false 195 60 195 105
Polygon -16777216 true false 238 112 252 141 219 141 218 112
Circle -16777216 true false 234 174 42
Rectangle -7500403 true true 181 185 214 194
Circle -16777216 true false 144 174 42
Circle -16777216 true false 24 174 42
Circle -7500403 false true 24 174 42
Circle -7500403 false true 144 174 42
Circle -7500403 false true 234 174 42

turtle
true
0
Polygon -10899396 true false 215 204 240 233 246 254 228 266 215 252 193 210
Polygon -10899396 true false 195 90 225 75 245 75 260 89 269 108 261 124 240 105 225 105 210 105
Polygon -10899396 true false 105 90 75 75 55 75 40 89 31 108 39 124 60 105 75 105 90 105
Polygon -10899396 true false 132 85 134 64 107 51 108 17 150 2 192 18 192 52 169 65 172 87
Polygon -10899396 true false 85 204 60 233 54 254 72 266 85 252 107 210
Polygon -7500403 true true 119 75 179 75 209 101 224 135 220 225 175 261 128 261 81 224 74 135 88 99

wheel
false
0
Circle -7500403 true true 3 3 294
Circle -16777216 true false 30 30 240
Line -7500403 true 150 285 150 15
Line -7500403 true 15 150 285 150
Circle -7500403 true true 120 120 60
Line -7500403 true 216 40 79 269
Line -7500403 true 40 84 269 221
Line -7500403 true 40 216 269 79
Line -7500403 true 84 40 221 269

wolf
false
0
Polygon -16777216 true false 253 133 245 131 245 133
Polygon -7500403 true true 2 194 13 197 30 191 38 193 38 205 20 226 20 257 27 265 38 266 40 260 31 253 31 230 60 206 68 198 75 209 66 228 65 243 82 261 84 268 100 267 103 261 77 239 79 231 100 207 98 196 119 201 143 202 160 195 166 210 172 213 173 238 167 251 160 248 154 265 169 264 178 247 186 240 198 260 200 271 217 271 219 262 207 258 195 230 192 198 210 184 227 164 242 144 259 145 284 151 277 141 293 140 299 134 297 127 273 119 270 105
Polygon -7500403 true true -1 195 14 180 36 166 40 153 53 140 82 131 134 133 159 126 188 115 227 108 236 102 238 98 268 86 269 92 281 87 269 103 269 113

x
false
0
Polygon -7500403 true true 270 75 225 30 30 225 75 270
Polygon -7500403 true true 30 75 75 30 270 225 225 270
@#$#@#$#@
NetLogo 6.4.0
@#$#@#$#@
@#$#@#$#@
@#$#@#$#@
<experiments>
  <experiment name="experiment" repetitions="5" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <enumeratedValueSet variable="sd-plants">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="p-density">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="carrying-capacity">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num_males">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num_butterflies">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Intercept">
      <value value="5"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="output-file?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="mean-plants">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="years_to_simulate">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Beta">
      <value value="-0.2"/>
    </enumeratedValueSet>
  </experiment>
  <experiment name="experiment (1)" repetitions="2" runMetricsEveryStep="true">
    <setup>setup</setup>
    <go>go</go>
    <enumeratedValueSet variable="sd-plants">
      <value value="0.01"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="p-density">
      <value value="1"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="carrying-capacity">
      <value value="200"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num_males">
      <value value="150"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="num_butterflies">
      <value value="300"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Intercept">
      <value value="3.62"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="output-file?">
      <value value="true"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="mean-plants">
      <value value="100"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="years_to_simulate">
      <value value="50"/>
    </enumeratedValueSet>
    <enumeratedValueSet variable="Beta">
      <value value="-0.122"/>
    </enumeratedValueSet>
  </experiment>
</experiments>
@#$#@#$#@
@#$#@#$#@
default
0.0
-0.2 0 0.0 1.0
0.0 1 1.0 0.0
0.2 0 0.0 1.0
link direction
true
0
Line -7500403 true 150 150 90 180
Line -7500403 true 150 150 210 180
@#$#@#$#@
0
@#$#@#$#@
