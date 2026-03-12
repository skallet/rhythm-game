(ns guitar-hero.state
  (:require [reagent.core :as r]
            [guitar-hero.patterns :as pat]))

;; ---- Default settings ----
;; Always 4 beats per measure. moves-per-measure controls subdivision.

(def default-settings
  {:bpm 80
   :level :simple
   :sound-on true
   :moves-per-measure 4      ;; 4=quarter, 8=eighth, 16=sixteenth notes
   :measures-per-block 2     ;; rows in advanced mode
   :rounds-per-phase 10
   :pattern-repeats 2
   :max-omissions 2
   :warmup-rounds 2
   :bpm-increment 5})

;; ---- App state ----

(defonce app-state
  (r/atom {:game-state :idle
           :settings default-settings
           :show-advanced false
           :countdown nil
           :countdown-timer-id nil
           :phase-banner nil
           :session {:current-phase 0
                     :current-round 0
                     :repeat-count 0
                     :total-rounds-played 0
                     :start-time nil
                     :current-pattern nil
                     :next-pattern nil
                     :current-beat -1}
           :results {:total-time 0
                     :rounds-played 0
                     :max-phase 0}}))

;; ---- localStorage persistence ----

(defn save-settings! []
  (let [s (:settings @app-state)]
    (.setItem js/localStorage "guitar-hero-settings"
              (js/JSON.stringify (clj->js s)))))

(defn load-settings! []
  (when-let [raw (.getItem js/localStorage "guitar-hero-settings")]
    (try
      (let [parsed (js->clj (js/JSON.parse raw) :keywordize-keys true)
            parsed (update parsed :level keyword)]
        (swap! app-state update :settings merge parsed))
      (catch :default _e nil))))

;; ---- Pattern helpers ----

(defn- gen-pattern [settings omissions]
  (let [{:keys [moves-per-measure level measures-per-block]} settings]
    (if (= level :advanced)
      (pat/generate-block measures-per-block moves-per-measure omissions)
      (pat/generate-pattern moves-per-measure omissions))))

(defn- gen-clean [settings]
  (let [{:keys [moves-per-measure level measures-per-block]} settings]
    (if (= level :advanced)
      (vec (repeat measures-per-block (pat/clean-pattern moves-per-measure)))
      (pat/clean-pattern moves-per-measure))))

;; ---- Phase banner ----

(defn show-phase-banner! [text]
  (swap! app-state assoc :phase-banner {:text text :key (.now js/Date)})
  (js/setTimeout #(swap! app-state assoc :phase-banner nil) 2800))

;; ---- State machine ----

(defn start-countdown! [on-beep on-done]
  (when-let [tid (:countdown-timer-id @app-state)]
    (js/clearInterval tid))
  ;; Pre-generate the first pattern so we can preview it during countdown
  (let [settings (:settings @app-state)
        warmup? (pos? (:warmup-rounds settings))
        preview-pattern (gen-clean settings)]
    (swap! app-state assoc
           :game-state :countdown :countdown 3
           :countdown-preview preview-pattern))
  (on-beep false)
  (let [tid (js/setInterval
             (fn []
               (let [current (:countdown @app-state)]
                 (cond
                   (> current 1)
                   (do (swap! app-state update :countdown dec)
                       (on-beep false))
                   (= current 1)
                   (do (swap! app-state assoc :countdown 0)
                       (on-beep true)
                       (js/clearInterval (:countdown-timer-id @app-state))
                       (js/setTimeout on-done 400)))))
             1000)]
    (swap! app-state assoc :countdown-timer-id tid)))

(defn start-session! []
  (let [settings (:settings @app-state)
        warmup? (pos? (:warmup-rounds settings))
        pattern (gen-clean settings)
        next-pat (if (and warmup? (> (:warmup-rounds settings) 1))
                   (gen-clean settings)
                   (gen-pattern settings 1))]
    (swap! app-state assoc
           :game-state (if warmup? :warmup :playing)
           :countdown nil
           :countdown-timer-id nil
           :phase-banner nil
           :session {:current-phase (if warmup? 0 1)
                     :current-round 1
                     :repeat-count 1
                     :total-rounds-played 0
                     :start-time (.now js/Date)
                     :current-pattern pattern
                     :next-pattern next-pat
                     :current-beat -1})
    (when warmup?
      (show-phase-banner! "Warmup \u2014 No skips, feel the groove"))))

(defn advance-round!
  "Called when a full pattern playthrough completes.
   Does NOT reset current-beat — the metronome owns it."
  []
  (let [{:keys [game-state settings session]} @app-state
        {:keys [current-phase current-round repeat-count total-rounds-played
                next-pattern]} session
        {:keys [rounds-per-phase pattern-repeats max-omissions warmup-rounds]} settings]
    (cond
      ;; --- Warmup ---
      (= game-state :warmup)
      (let [new-repeat (inc repeat-count)]
        (if (> new-repeat pattern-repeats)
          (let [new-round (inc current-round)]
            (if (> new-round warmup-rounds)
              (let [pat (gen-pattern settings 1)
                    nxt (gen-pattern settings 1)]
                (swap! app-state assoc
                       :game-state :playing
                       :session (assoc (:session @app-state)
                                       :current-phase 1
                                       :current-round 1
                                       :repeat-count 1
                                       :total-rounds-played (inc total-rounds-played)
                                       :current-pattern pat
                                       :next-pattern nxt))
                (show-phase-banner! "Phase 1 \u2014 1 skip per measure"))
              (let [nxt (if (= new-round warmup-rounds)
                          (gen-pattern settings 1)
                          (gen-clean settings))]
                (swap! app-state update :session assoc
                       :current-round new-round
                       :repeat-count 1
                       :total-rounds-played (inc total-rounds-played)
                       :current-pattern next-pattern
                       :next-pattern nxt))))
          (swap! app-state update :session assoc
                 :repeat-count new-repeat
                 :total-rounds-played (inc total-rounds-played))))

      ;; --- Playing ---
      (= game-state :playing)
      (let [new-repeat (inc repeat-count)]
        (if (> new-repeat pattern-repeats)
          (let [new-round (inc current-round)]
            (if (> new-round rounds-per-phase)
              (let [new-phase (inc current-phase)]
                (if (> new-phase max-omissions)
                  (swap! app-state assoc
                         :game-state :finished
                         :results {:total-time (- (.now js/Date) (:start-time session))
                                   :rounds-played (inc total-rounds-played)
                                   :max-phase current-phase})
                  (let [pat (gen-pattern settings new-phase)
                        nxt (gen-pattern settings new-phase)]
                    (swap! app-state update :session assoc
                           :current-phase new-phase
                           :current-round 1
                           :repeat-count 1
                           :total-rounds-played (inc total-rounds-played)
                           :current-pattern pat
                           :next-pattern nxt)
                    (show-phase-banner!
                     (str "Phase " new-phase " \u2014 " new-phase
                          " skip" (when (> new-phase 1) "s") " per measure")))))
              (let [nxt (gen-pattern settings current-phase)]
                (swap! app-state update :session assoc
                       :current-round new-round
                       :repeat-count 1
                       :total-rounds-played (inc total-rounds-played)
                       :current-pattern next-pattern
                       :next-pattern nxt))))
          (swap! app-state update :session assoc
                 :repeat-count new-repeat
                 :total-rounds-played (inc total-rounds-played)))))))

(defn pause! []
  (when (#{:warmup :playing} (:game-state @app-state))
    (swap! app-state assoc
           :game-state :paused
           :previous-state (:game-state @app-state))))

(defn resume! []
  (when (= :paused (:game-state @app-state))
    (swap! app-state assoc
           :game-state (or (:previous-state @app-state) :playing))))

(defn stop! []
  (when-let [tid (:countdown-timer-id @app-state)]
    (js/clearInterval tid))
  (swap! app-state assoc
         :game-state :idle
         :countdown nil
         :countdown-timer-id nil
         :phase-banner nil
         :session {:current-phase 0
                   :current-round 0
                   :repeat-count 0
                   :total-rounds-played 0
                   :start-time nil
                   :current-pattern nil
                   :next-pattern nil
                   :current-beat -1}))

(defn set-beat! [idx]
  (swap! app-state assoc-in [:session :current-beat] idx))

(defn update-setting! [k v]
  (swap! app-state assoc-in [:settings k] v)
  (save-settings!))

(defn toggle-advanced! []
  (swap! app-state update :show-advanced not))
