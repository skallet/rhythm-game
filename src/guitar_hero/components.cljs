(ns guitar-hero.components
  (:require [reagent.core :as r]
            [guitar-hero.state :as state]
            [guitar-hero.metronome :as metro]
            [guitar-hero.patterns :as pat]
            [guitar-hero.pattern-library :as lib]))

;; ---- Colors ----

(def c
  {:bg      "#0f172a"
   :surface "#1e293b"
   :surface2 "#334155"
   :border  "#475569"
   :text    "#e2e8f0"
   :dim     "#64748b"
   :dim2    "#94a3b8"
   :gold    "#fbbf24"
   :gold-bg "rgba(251,191,36,0.15)"
   :green   "#22c55e"
   :green-bg "rgba(34,197,94,0.12)"
   :red     "#ef4444"
   :red-bg  "rgba(239,68,68,0.12)"
   :skip-bg "#2d1520"
   :skip-border "#7f1d1d"
   :played  "#151525"
   :blue    "#3b82f6"
   :purple  "#a855f7"
   :purple-bg "rgba(168,85,247,0.12)"})

(declare measure-row)

;; ---- Song facts for library patterns ----

(def pattern-songs
  "Fun facts: songs that use each library pattern."
  {:island     ["Somewhere Over the Rainbow (IZ)" "Riptide (Vance Joy)" "I'm Yours (Jason Mraz)"]
   :folk       ["Knockin' on Heaven's Door (Bob Dylan)" "Horse With No Name (America)"]
   :pop-rock   ["Wonderwall (Oasis)" "Let It Be (Beatles)"]
   :country    ["Ring of Fire (Johnny Cash)" "Wagon Wheel (Bob Dylan)"]
   :ballad     ["Hallelujah (Leonard Cohen)" "House of the Rising Sun"]
   :reggae     ["Three Little Birds (Bob Marley)" "Stir It Up (Bob Marley)"]
   :syncopated ["Wish You Were Here (Pink Floyd)" "Fast Car (Tracy Chapman)"]
   :ska        ["Message in a Bottle (The Police)"]
   :blues-shuffle ["Sweet Home Chicago" "Pride and Joy (SRV)"]
   :down-only-8  ["We Will Rock You (Queen)" "Another One Bites the Dust"]
   :backbeat   ["Billie Jean (Michael Jackson)"]
   :funk-16    ["Superstition (Stevie Wonder)"]})

(defn- pick-song-fact
  "Pick a random song for a pattern id. Called once when pattern changes."
  [pattern-id]
  (when-let [songs (get pattern-songs pattern-id)]
    (rand-nth songs)))

;; ---- Helpers ----

(defn- format-time [ms]
  (let [s (quot ms 1000)]
    (str (quot s 60) ":" (let [sec (mod s 60)] (if (< sec 10) (str "0" sec) sec)))))

(defn- playing? []
  (#{:warmup :playing :paused} (:game-state @state/app-state)))

(defn- advanced? []
  (= :advanced (get-in @state/app-state [:settings :level])))

(defn- start-metronome! []
  (let [{:keys [moves-per-measure measures-per-block level sound-on]}
        (:settings @state/app-state)
        effective-bpm (state/get-effective-bpm)
        measures (if (= level :advanced) measures-per-block 1)]
    (metro/start!
     {:bpm effective-bpm
      :moves-per-measure moves-per-measure
      :measures measures
      :sound-on sound-on
      :on-beat (fn [idx] (state/set-beat! idx))
      :on-round-complete (fn []
                           (state/advance-round!)
                           (let [new-state @state/app-state]
                             (when (= :finished (:game-state new-state))
                               (metro/stop!))
                             ;; Update BPM if it changed (auto-increase)
                             (when-let [new-bpm (:effective-bpm (:session new-state))]
                               (metro/update-bpm! new-bpm moves-per-measure))))
      :get-move-value (fn [idx]
                        (let [pat (:current-pattern (:session @state/app-state))]
                          (if (vector? (first pat))
                            (let [mpm (get-in @state/app-state [:settings :moves-per-measure])
                                  midx (quot idx mpm)
                                  lidx (mod idx mpm)]
                              (get-in pat [midx lidx]))
                            (get pat idx))))})))

(defn- handle-start! []
  (metro/ensure-ctx!)
  (state/start-countdown!
   (fn [high?]
     (when (:sound-on (:settings @state/app-state))
       (metro/countdown-beep! high?)))
   (fn []
     (state/start-session!)
     (start-metronome!))))

(defn- handle-pause! []  (state/pause!) (metro/pause!))
(defn- handle-resume! [] (state/resume!) (metro/resume!))
(defn- handle-stop! []   (metro/stop!) (state/stop!))

(defn- handle-repeat! []
  (state/repeat-pattern!))

;; =====================================================
;; COMPONENTS
;; =====================================================

;; ---- Header (compact during play) ----

(defn header []
  (let [is-playing (playing?)]
    [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"
                   :padding (if is-playing "8px 16px" "16px 24px")
                   :border-bottom (str "1px solid " (:border c))
                   :transition "padding 0.3s ease"}}
     [:div {:style {:display "flex" :align-items "center" :gap "8px"}}
      [:span {:style {:font-size (if is-playing "16px" "24px")}} "\uD83C\uDFB8"]
      [:span {:style {:font-size (if is-playing "14px" "20px") :font-weight "700"
                      :color (:gold c)}}
       "Guitar Rhythm Trainer"]]
     ;; Status during play
     (when is-playing
       (let [{:keys [current-phase repeat-count current-pattern-info]} (:session @state/app-state)
             {:keys [pattern-repeats]} (:settings @state/app-state)
             gs (:game-state @state/app-state)
             effective-bpm (state/get-effective-bpm)
             base-bpm (get-in @state/app-state [:settings :bpm])]
         [:div {:style {:display "flex" :align-items "center" :gap "12px"
                        :font-size "12px" :color (:dim2 c)}}
          (when (= gs :paused)
            [:span {:style {:color (:gold c) :font-weight "700"}} "PAUSED"])
          (when (= gs :warmup)
            [:span "Warmup"])
          (when (and (not= gs :warmup) current-pattern-info)
            [:span {:style {:color (:blue c) :font-weight "600"}}
             (:name current-pattern-info)])
          (when (and (not= gs :warmup) (not current-pattern-info) (pos? current-phase))
            [:span (str "Phase " current-phase)])
          [:span (str repeat-count "/" pattern-repeats)]
          ;; Show effective BPM if different from base
          (when (and effective-bpm (not= effective-bpm base-bpm))
            [:span {:style {:color (:gold c)}} (str effective-bpm " BPM")])]))]))

;; ---- BPM Control ----

(defn bpm-control []
  (let [settings (:settings @state/app-state)
        {:keys [bpm bpm-increment]} settings
        is-playing (playing?)
        btn-style {:width "44px" :height "44px" :border-radius "50%" :border "none"
                   :background (:surface2 c) :color (:text c) :font-size "20px"
                   :cursor "pointer" :display "flex" :align-items "center"
                   :justify-content "center"
                   :opacity (if is-playing "0.4" "1")}]
    [:div {:style {:display "flex" :align-items "center" :gap "16px"
                   :justify-content "center" :padding "12px 0"}}
     [:button {:style btn-style :disabled is-playing
               :on-click #(state/update-setting! :bpm (max 40 (- bpm bpm-increment)))} "-"]
     [:div {:style {:text-align "center" :min-width "90px"}}
      [:div {:style {:font-size "40px" :font-weight "800" :color (:text c)
                     :line-height "1"}} bpm]
      [:div {:style {:font-size "11px" :color (:dim c) :margin-top "4px"
                     :text-transform "uppercase" :letter-spacing "2px"}} "BPM"]]
     [:button {:style btn-style :disabled is-playing
               :on-click #(state/update-setting! :bpm (min 240 (+ bpm bpm-increment)))} "+"]]))

;; ---- Controls ----

(defn controls []
  (let [gs (:game-state @state/app-state)
        btn (fn [label bg color on-click & [extra]]
              [:button (merge
                        {:style {:padding "14px 32px" :border-radius "14px" :border "none"
                                 :background bg :color color
                                 :font-size "16px" :font-weight "700" :cursor "pointer"
                                 :letter-spacing "0.5px" :min-width "120px"}
                         :on-click on-click}
                        extra)
               label])]
    [:div {:style {:display "flex" :gap "10px" :justify-content "center" :padding "8px 0"
                   :flex-wrap "wrap"}}
     (case gs
       :idle      [btn "\u25B6  Start" (:green c) "#fff" handle-start!]
       :countdown [btn "\u25A0  Cancel" (:red c) "#fff" handle-stop!]
       :paused    [:<>
                   [btn "\u25B6  Resume" (:green c) "#fff" handle-resume!]
                   [btn "\u25A0  Stop" (:red c) "#fff" handle-stop!]]
       (:warmup :playing)
                  [:<>
                   [btn "\u2759\u2759 Pause" (:gold c) "#000" handle-pause!]
                   [btn "\u21BB Repeat" (:purple c) "#fff" handle-repeat!]
                   [btn "\u25A0  Stop" "#3f3f46" (:dim2 c) handle-stop!]]
       :finished  nil
       nil)]))

;; ---- Countdown ----

(defn countdown-overlay []
  (let [countdown (:countdown @state/app-state)
        preview (:countdown-preview @state/app-state)
        {:keys [level]} (:settings @state/app-state)
        is-adv (= level :advanced)]
    (when (= :countdown (:game-state @state/app-state))
      [:div {:style {:display "flex" :flex-direction "column" :align-items "center"
                     :padding "40px 0 24px"}}
       [:div {:key countdown
              :class "countdown-num"
              :style {:font-size "120px" :font-weight "900" :line-height "1"
                      :color (if (zero? countdown) (:green c) (:gold c))
                      :text-shadow (str "0 0 60px "
                                        (if (zero? countdown)
                                          "rgba(34,197,94,0.4)"
                                          "rgba(251,191,36,0.3)"))}}
        (if (zero? countdown) "GO!" (str countdown))]
       [:div {:style {:font-size "14px" :color (:dim2 c) :margin-top "16px"
                      :font-weight "500"}}
        "Get your strumming hand ready..."]
       ;; Pattern preview — show what's coming
       (when preview
         [:div {:style {:margin-top "28px" :width "100%" :max-width "500px" :padding "0 16px"}}
          [:div {:style {:font-size "11px" :color (:dim c) :text-transform "uppercase"
                         :letter-spacing "2px" :margin-bottom "8px" :text-align "center"}}
           "First pattern"]
          (if is-adv
            (doall
             (map-indexed
              (fn [midx measure]
                ^{:key (str "cd-" midx)}
                [measure-row measure 0 -1 true (str "countdown-" midx)])
              preview))
            [measure-row preview 0 -1 true "countdown"])])])))

;; ---- Phase transition banner ----

(defn phase-banner []
  (when-let [{:keys [text key]} (:phase-banner @state/app-state)]
    [:div {:key key
           :class "phase-banner"
           :style {:position "fixed" :top "50%" :left "50%"
                   :transform "translate(-50%, -50%)"
                   :background "rgba(15,23,42,0.92)" :backdrop-filter "blur(8px)"
                   :border (str "2px solid " (:gold c))
                   :border-radius "20px" :padding "28px 48px"
                   :z-index "100" :text-align "center"
                   :pointer-events "none"}}
     [:div {:style {:font-size "24px" :font-weight "800" :color (:gold c)}}
      text]]))

;; ---- Chord display ----

(defn chord-display []
  (let [{:keys [show-chords chord-progression-idx]} (:settings @state/app-state)
        {:keys [chord-round-counter]} (:session @state/app-state)]
    (when (and show-chords (playing?))
      (let [chord (lib/get-chord chord-progression-idx chord-round-counter)]
        (when chord
          [:div {:style {:text-align "center" :padding "4px 0"}}
           [:span {:key chord
                   :class "chord-change"
                   :style {:font-size "32px" :font-weight "800" :color (:green c)
                           :letter-spacing "2px"
                           :text-shadow "0 0 20px rgba(34,197,94,0.3)"}}
            chord]])))))

;; ---- Pattern info (library mode) ----

(def ^:private last-pattern-id (atom nil))

(defn pattern-info-display []
  (let [{:keys [current-pattern-info current-song-fact]} (:session @state/app-state)
        gs (:game-state @state/app-state)]
    (when (and current-pattern-info (#{:playing :paused} gs))
      (let [{:keys [name description id shorthand]} current-pattern-info
            ;; Pick a song fact once when pattern changes, not on every render
            _ (when (not= id @last-pattern-id)
                (reset! last-pattern-id id)
                (state/set-song-fact! (pick-song-fact id)))
            song current-song-fact]
        [:div {:style {:text-align "center" :padding "4px 16px" :margin "0 auto"
                       :max-width "500px"}}
         [:div {:style {:font-size "16px" :font-weight "700" :color (:text c)
                        :margin-bottom "2px"}}
          name
          (when shorthand
            [:span {:style {:font-size "13px" :color (:dim2 c) :margin-left "8px"
                            :font-family "monospace" :font-weight "400"}}
             shorthand])]
         [:div {:style {:font-size "12px" :color (:dim c)}} description]
         ;; Song fun fact
         (when song
           [:div {:style {:font-size "11px" :color (:purple c) :margin-top "4px"
                          :font-style "italic"}}
            "\uD83C\uDFB5 Used in: " song])]))))

;; ---- Strum direction indicator ----

(defn strum-indicator []
  (let [beat (:current-beat (:session @state/app-state))
        moves-per-measure (get-in @state/app-state [:settings :moves-per-measure])
        active? (and (playing?) (>= beat 0))
        ;; Quarter notes (4 moves) = always down; 8th/16th = alternating
        is-down (if (= moves-per-measure 4) true (even? beat))
        arrow (if is-down "\u2193" "\u2191")
        label (if is-down "DOWN" "UP")]
    [:div {:style {:display "flex" :align-items "center" :justify-content "center"
                   :gap "12px" :padding "8px 0" :min-height "50px"}}
     (when active?
       [:div {:key (str "strum-" beat)
              :class (if is-down "swing-down" "swing-up")
              :style {:display "flex" :align-items "center" :gap "10px"}}
        [:span {:style {:font-size "36px" :color (if is-down (:gold c) (:blue c))}}
         arrow]
        [:span {:style {:font-size "15px" :font-weight "700" :letter-spacing "3px"
                        :color (if is-down (:gold c) (:blue c))
                        :text-transform "uppercase"}}
         label]])]))

;; ---- Beat cell (the core visual) ----

(defn beat-cell [value local-idx measure-offset current-global-beat is-preview]
  (let [my-global (+ measure-offset local-idx)
        is-current (and (not is-preview) (= my-global current-global-beat))
        is-played (and (not is-preview) (>= current-global-beat 0) (< my-global current-global-beat))
        is-omit (= value :omit)
        moves-per-measure (get-in @state/app-state [:settings :moves-per-measure])
        ;; Direction: quarter notes = all down; 8th/16th = even=down, odd=up
        is-down (if (= moves-per-measure 4) true (even? local-idx))
        dir-arrow (pat/display-arrow local-idx moves-per-measure)
        label (pat/move-label local-idx moves-per-measure)
        is-downbeat (pat/beat-boundary? local-idx moves-per-measure)
        ;; Colors
        bg (cond
             is-preview (if is-omit "#2a1525" (:surface2 c))
             is-current (if is-omit (:skip-bg c) (if is-down "rgba(251,191,36,0.25)" "rgba(59,130,246,0.2)"))
             (and is-omit (not is-played)) (:skip-bg c)
             is-played (:played c)
             :else (:surface2 c))
        border-color (cond
                       is-preview (if is-omit "#6b2d3d" (:border c))
                       is-current (:gold c)
                       (and is-omit (not is-played)) (:skip-border c)
                       is-played "transparent"
                       :else (:border c))
        arrow-color (cond
                      is-preview (if is-omit "#e05070" (:dim2 c))
                      is-current (if is-omit "#ef444480" (if is-down (:gold c) (:blue c)))
                      (and is-omit (not is-played)) "#ef444460"
                      is-played "#334155"
                      :else (:text c))
        label-color (cond
                      is-preview (:dim2 c)
                      is-current (:gold c)
                      is-downbeat (:dim2 c)
                      :else (:dim c))
        cell-height (if is-preview "48px" "68px")
        arrow-size (if is-preview "22px" "32px")]
    [:div {:style {:display "flex" :flex-direction "column" :align-items "center"
                   :gap (if is-preview "2px" "4px") :flex "1" :min-width "0"}}
     ;; Beat label (musical counting)
     [:div {:style {:font-size (if is-preview "10px" (if is-downbeat "13px" "11px"))
                    :font-weight (if is-downbeat "700" "400")
                    :color label-color}}
      label]
     ;; The cell
     [:div {:class (when is-current "beat-current")
            :style {:width "100%" :height cell-height :border-radius (if is-preview "8px" "12px")
                    :display "flex" :flex-direction "column"
                    :align-items "center" :justify-content "center"
                    :background bg
                    :border (str "2px solid " border-color)
                    :position "relative"
                    :transition "background 0.08s ease"}}
      (if is-omit
        ;; Omission: show ghost arrow (dimmed) to show arm still moves
        [:div {:style {:display "flex" :flex-direction "column" :align-items "center"}}
         [:span {:style {:font-size (if is-preview "14px" "20px") :line-height "1"
                         :color arrow-color :opacity "0.4"}}
          dir-arrow]
         [:span {:style {:font-size (if is-preview "10px" "12px") :line-height "1"
                         :color (:red c) :font-weight "700" :margin-top "2px"}}
          "skip"]]
        ;; Normal: show direction arrow
        [:span {:style {:font-size arrow-size :line-height "1"
                        :color arrow-color
                        :font-weight (if is-current "800" "500")}}
         dir-arrow])]]))

;; ---- Measure row ----

(defn measure-row [measure measure-offset current-global-beat is-preview row-key]
  (let [moves-per-measure (get-in @state/app-state [:settings :moves-per-measure])]
    [:div {:key row-key
           :style {:display "flex" :gap (if is-preview "4px" "6px")
                   :justify-content "center" :padding "4px 0"}}
     (doall
      (map-indexed
       (fn [idx val]
         (let [beat-gap (and (pat/beat-boundary? idx moves-per-measure) (pos? idx))]
           ^{:key (str row-key "-" idx)}
           [:div {:style {:flex "1" :min-width "0"
                          :margin-left (if beat-gap (if is-preview "6px" "10px") "0")}}
            [beat-cell val idx measure-offset current-global-beat is-preview]]))
       measure))]))

;; ---- Teaching tip ----

(defn teaching-tip []
  (let [gs (:game-state @state/app-state)
        phase (:current-phase (:session @state/app-state))]
    (when (= gs :idle)
      [:div {:style {:margin "8px 24px" :padding "14px 18px" :border-radius "12px"
                     :background (:green-bg c) :border (str "1px solid rgba(34,197,94,0.2)")
                     :font-size "13px" :color (:dim2 c) :line-height "1.6"
                     :text-align "center"}}
       [:div {:style {:margin-bottom "8px"}}
        [:span {:style {:color (:green c) :font-weight "700"}} "How it works: "]
        "Your strumming arm swings like a pendulum \u2014 it "
        [:strong {:style {:color (:text c)}} "never stops"]
        ". On skipped beats ("
        [:span {:style {:color (:red c) :font-weight "600"}} "skip"]
        "), your arm still swings through the motion \u2014 "
        [:strong {:style {:color (:text c)}} "just lift your pick away from the strings"]
        ". Don't freeze your arm!"]
       [:div {:style {:font-size "12px" :color (:dim c) :border-top (str "1px solid " (:border c))
                      :padding-top "8px" :margin-top "4px"}}
        "\uD83C\uDFAF Start slow, nail the pattern, then increase BPM gradually."]])))

;; ---- Rhythm display ----

(defn- get-current-measure-idx [current-beat moves-per-measure]
  (if (neg? current-beat)
    0
    (quot current-beat moves-per-measure)))

(defn- get-display-lines
  [current-pattern next-pattern current-beat moves-per-measure is-advanced]
  (if is-advanced
    (let [measures current-pattern
          num-measures (count measures)
          midx (get-current-measure-idx current-beat moves-per-measure)
          active-midx (min midx (dec num-measures))
          active-line (nth measures active-midx)
          active-offset (* active-midx moves-per-measure)
          next-midx (inc active-midx)
          preview-line (if (< next-midx num-measures)
                         (nth measures next-midx)
                         (first next-pattern))]
      [active-line active-offset preview-line])
    [current-pattern 0 next-pattern]))

(defn rhythm-display []
  (let [{:keys [game-state session settings]} @state/app-state
        {:keys [current-pattern next-pattern current-beat repeat-count]} session
        {:keys [level moves-per-measure pattern-repeats]} settings
        is-adv (= level :advanced)
        last-repeat? (>= repeat-count pattern-repeats)
        effective-next (if last-repeat? next-pattern current-pattern)]
    (when (and current-pattern (playing?))
      (let [[active-line active-offset preview-line]
            (get-display-lines current-pattern effective-next current-beat
                               moves-per-measure is-adv)]
        [:div {:style {:padding "8px 16px 16px" :display "flex" :flex-direction "column"
                       :align-items "center" :gap "4px"}}
         ;; Active line
         [:div {:style {:width "100%" :max-width "600px"}}
          [measure-row active-line active-offset current-beat false "active"]]
         ;; Preview label + line
         [:div {:style {:width "100%" :max-width "600px" :margin-top "8px"}}
          [:div {:style {:font-size "10px" :color (:dim c) :text-transform "uppercase"
                         :letter-spacing "2px" :margin-bottom "4px" :padding-left "2px"}}
           (if last-repeat? "next" "repeat")]
          [measure-row preview-line 0 -1 true "preview"]]]))))

;; ---- Progress ----

(defn progress-bar []
  (let [{:keys [game-state session settings]} @state/app-state
        {:keys [current-phase current-round repeat-count library-index]} session
        {:keys [rounds-per-phase max-omissions warmup-rounds pattern-repeats
                moves-per-measure pattern-mode level]} settings
        is-lib (and (= pattern-mode :library) (not= level :advanced))]
    (when (playing?)
      (let [total (if is-lib
                    (* (lib/library-count moves-per-measure) pattern-repeats)
                    (let [plays-per-phase (* rounds-per-phase pattern-repeats)
                          total-playing (* max-omissions plays-per-phase)
                          total-warmup (* warmup-rounds pattern-repeats)]
                      (+ total-warmup total-playing)))
            completed (if is-lib
                        (+ (* (max 0 (dec current-round)) pattern-repeats)
                           (dec repeat-count)
                           (* warmup-rounds pattern-repeats))
                        (let [plays-per-phase (* rounds-per-phase pattern-repeats)
                              total-warmup (* warmup-rounds pattern-repeats)]
                          (if (= game-state :warmup)
                            (+ (* (dec current-round) pattern-repeats) (dec repeat-count))
                            (+ total-warmup
                               (* (dec current-phase) plays-per-phase)
                               (* (dec current-round) pattern-repeats)
                               (dec repeat-count)))))
            pct (if (pos? total) (min 100 (* 100 (/ completed total))) 0)]
        [:div {:style {:padding "4px 24px 12px" :max-width "560px" :margin "0 auto" :width "100%"}}
         [:div {:style {:height "4px" :border-radius "2px" :background (:surface2 c)
                        :overflow "hidden"}}
          [:div {:style {:height "100%" :width (str pct "%")
                         :background (str "linear-gradient(90deg, " (:blue c) ", " (:gold c) ")")
                         :border-radius "2px" :transition "width 0.3s ease"}}]]]))))

;; ---- Settings ----

(defn settings-panel []
  (let [{:keys [settings show-advanced game-state]} @state/app-state]
    (when (= game-state :idle)
      [:div {:style {:padding "12px 24px 24px" :max-width "480px" :margin "0 auto"}}
       [:div {:style {:display "flex" :flex-direction "column" :gap "14px"}}
        ;; Mode (single bar vs multi-bar)
        [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
         [:label {:style {:color (:dim2 c) :font-size "14px"}} "Measures"]
         [:div {:style {:display "flex" :gap "4px"}}
          (for [[lvl label] [[:simple "1 Bar"] [:advanced "Multi-Bar"]]]
            ^{:key lvl}
            [:button {:style {:padding "8px 20px" :border-radius "8px" :border "none"
                              :background (if (= lvl (:level settings)) (:blue c) (:surface2 c))
                              :color (if (= lvl (:level settings)) "#fff" (:dim2 c))
                              :font-size "13px" :cursor "pointer" :font-weight "600"}
                      :on-click #(state/update-setting! :level lvl)}
             label])]]
        ;; Pattern mode
        [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
         [:label {:style {:color (:dim2 c) :font-size "14px"}} "Patterns"]
         [:div {:style {:display "flex" :gap "4px"}}
          (for [[mode label] [[:library "Real Patterns"] [:random "Random"]]]
            ^{:key mode}
            [:button {:style {:padding "8px 20px" :border-radius "8px" :border "none"
                              :background (if (= mode (:pattern-mode settings)) (:purple c) (:surface2 c))
                              :color (if (= mode (:pattern-mode settings)) "#fff" (:dim2 c))
                              :font-size "13px" :cursor "pointer" :font-weight "600"
                              :opacity (if (and (= mode :library) (= (:level settings) :advanced))
                                         "0.4" "1")}
                      :disabled (and (= mode :library) (= (:level settings) :advanced))
                      :on-click #(state/update-setting! :pattern-mode mode)}
             label])]]
        ;; Sound
        [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
         [:label {:style {:color (:dim2 c) :font-size "14px"}} "Metronome Sound"]
         [:button {:style {:padding "8px 20px" :border-radius "8px" :border "none"
                           :background (if (:sound-on settings) (:green c) (:surface2 c))
                           :color "#fff" :font-size "13px" :cursor "pointer" :font-weight "600"}
                   :on-click #(state/update-setting! :sound-on (not (:sound-on settings)))}
          (if (:sound-on settings) "ON" "OFF")]]
        ;; Chord prompts
        [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
         [:label {:style {:color (:dim2 c) :font-size "14px"}} "Chord Changes"]
         [:button {:style {:padding "8px 20px" :border-radius "8px" :border "none"
                           :background (if (:show-chords settings) (:green c) (:surface2 c))
                           :color "#fff" :font-size "13px" :cursor "pointer" :font-weight "600"}
                   :on-click #(state/update-setting! :show-chords (not (:show-chords settings)))}
          (if (:show-chords settings) "ON" "OFF")]]
        ;; Chord progression selector
        (when (:show-chords settings)
          [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
           [:label {:style {:color (:dim2 c) :font-size "13px"}} "Progression"]
           [:select {:style {:padding "6px 12px" :border-radius "8px"
                             :border (str "1px solid " (:border c))
                             :background (:surface2 c) :color (:text c)
                             :font-size "13px" :cursor "pointer"}
                     :value (:chord-progression-idx settings)
                     :on-change #(state/update-setting! :chord-progression-idx
                                                        (js/parseInt (.. % -target -value)))}
            (doall
             (map-indexed
              (fn [idx prog]
                ^{:key idx}
                [:option {:value idx} (:name prog)])
              lib/chord-progressions))]])
        ;; Advanced toggle
        [:button {:style {:margin-top "12px" :padding "8px" :border "none"
                         :background "transparent" :color (:blue c)
                         :cursor "pointer" :font-size "13px" :width "100%" :text-align "center"}
                 :on-click state/toggle-advanced!}
         (str (if show-advanced "\u25B2" "\u25BC") " Advanced Settings")]
        (when show-advanced
          [:div {:style {:display "flex" :flex-direction "column" :gap "10px"
                         :margin-top "8px" :padding "14px" :background (:surface c)
                         :border-radius "12px" :border (str "1px solid " (:border c))}}
           (for [[label k min-v max-v opts]
                 [["Subdivision" :moves-per-measure nil nil [4 8 16]]
                  ["Measures per block" :measures-per-block nil nil [1 2 4]]
                  ["Rounds per phase" :rounds-per-phase 3 50 nil]
                  ["Pattern repeats" :pattern-repeats 1 10 nil]
                  ["Max omissions" :max-omissions 1 7 nil]
                  ["Warmup rounds" :warmup-rounds 0 10 nil]
                  ["BPM increment" :bpm-increment nil nil [1 5 10]]
                  ["Auto BPM increase/phase" :auto-bpm-increase nil nil [0 2 5 10]]]]
             ^{:key k}
             [:div {:style {:display "flex" :align-items "center" :justify-content "space-between"}}
              [:label {:style {:color (:dim2 c) :font-size "13px"}} label]
              (if opts
                [:div {:style {:display "flex" :gap "3px"}}
                 (for [v opts]
                   ^{:key v}
                   [:button {:style {:padding "5px 12px" :border-radius "6px" :border "none"
                                     :background (if (= v (get settings k)) (:blue c) (:surface2 c))
                                     :color (if (= v (get settings k)) "#fff" (:dim2 c))
                                     :font-size "12px" :cursor "pointer"}
                             :on-click #(state/update-setting! k v)}
                    (str v)])]
                [:div {:style {:display "flex" :align-items "center" :gap "6px"}}
                 [:button {:style {:width "28px" :height "28px" :border-radius "6px" :border "none"
                                   :background (:surface2 c) :color (:text c)
                                   :cursor "pointer" :font-size "14px"}
                           :on-click #(state/update-setting! k (max min-v (dec (get settings k))))} "-"]
                 [:span {:style {:min-width "30px" :text-align "center" :font-size "14px"
                                 :color (:text c)}} (get settings k)]
                 [:button {:style {:width "28px" :height "28px" :border-radius "6px" :border "none"
                                   :background (:surface2 c) :color (:text c)
                                   :cursor "pointer" :font-size "14px"}
                           :on-click #(state/update-setting! k (min max-v (inc (get settings k))))} "+"]])])])]])))

;; ---- Results ----

(defn results-screen []
  (let [{:keys [game-state results settings]} @state/app-state
        {:keys [total-time rounds-played max-phase]} results
        is-lib (and (= (:pattern-mode settings) :library) (not= (:level settings) :advanced))]
    (when (= game-state :finished)
      [:div {:style {:padding "40px 24px" :text-align "center" :max-width "440px" :margin "0 auto"}}
       [:div {:style {:font-size "56px" :margin-bottom "12px"}} "\uD83C\uDFC6"]
       [:h2 {:style {:font-size "26px" :font-weight "800" :color (:gold c) :margin-bottom "8px"}}
        "Session Complete!"]
       [:p {:style {:font-size "14px" :color (:dim2 c) :margin-bottom "24px"}}
        "Great practice! Consistency builds rhythm."]
       [:div {:style {:display "flex" :flex-direction "column" :gap "1px"
                      :background (:border c) :border-radius "14px" :overflow "hidden"
                      :margin-bottom "24px"}}
        (for [[label val] (concat
                           [["Total Time" (format-time total-time)]
                            ["Rounds Played" rounds-played]]
                           (if is-lib
                             [["Patterns Completed" (str rounds-played " patterns")]]
                             [["Max Phase" (str max-phase " omission" (when (> max-phase 1) "s"))]])
                           (when (and (:effective-bpm (:session @state/app-state))
                                      (not= (:effective-bpm (:session @state/app-state))
                                             (:bpm settings)))
                             [["Final BPM" (str (state/get-effective-bpm))]]))]
          ^{:key label}
          [:div {:style {:display "flex" :justify-content "space-between" :padding "14px 18px"
                         :background (:surface c)}}
           [:span {:style {:color (:dim2 c) :font-size "14px"}} label]
           [:span {:style {:font-weight "700" :font-size "14px"}} val]])]
       [:div {:style {:display "flex" :gap "12px" :justify-content "center"}}
        [:button {:style {:padding "12px 32px" :border-radius "12px" :border "none"
                          :background (:green c) :color "#fff"
                          :font-size "16px" :font-weight "700" :cursor "pointer"}
                  :on-click handle-start!}
         "Play Again"]
        [:button {:style {:padding "12px 32px" :border-radius "12px" :border "none"
                          :background (:surface2 c) :color (:text c)
                          :font-size "16px" :font-weight "600" :cursor "pointer"}
                  :on-click handle-stop!}
         "Settings"]]])))

;; ---- App ----

(defn app []
  [:div {:style {:min-height "100vh" :background (:bg c) :max-width "720px" :margin "0 auto"}}
   [header]
   (when-not (playing?)
     [:div {:style {:padding "8px 0"}}
      [bpm-control]])
   [controls]
   [countdown-overlay]
   ;; Chord display
   [chord-display]
   ;; Pattern info (library mode)
   [pattern-info-display]
   ;; Strum direction indicator during play
   (when (playing?)
     [strum-indicator])
   [rhythm-display]
   [progress-bar]
   [teaching-tip]
   [settings-panel]
   [results-screen]
   [phase-banner]])
