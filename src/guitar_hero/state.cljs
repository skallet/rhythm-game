(ns guitar-hero.state
  (:require [reagent.core :as r]
            [guitar-hero.patterns :as pat]
            [guitar-hero.pattern-library :as lib]))

;; ---- Default settings ----
;; Always 4 beats per measure. moves-per-measure controls subdivision.

(def default-settings
  {:bpm 80
   :level :simple
   :sound-on true
   :moves-per-measure 8      ;; 4=quarter, 8=eighth, 16=sixteenth notes (default: 8)
   :measures-per-block 2     ;; rows in advanced mode
   :rounds-per-phase 10
   :pattern-repeats 2
   :max-omissions 2
   :warmup-rounds 2
   :bpm-increment 5
   ;; New settings
   :pattern-mode :library    ;; :random or :library
   :auto-bpm-increase 0      ;; BPM added per phase transition (0/2/5/10)
   :show-chords false
   :chord-progression-idx 0})

;; ---- App state ----

(defonce app-state
  (r/atom {:game-state :idle
           :settings default-settings
           :show-advanced false
           :countdown nil
           :countdown-timer-id nil
           :countdown-preview nil
           :phase-banner nil
           :session {:current-phase 0
                     :current-round 0
                     :repeat-count 0
                     :total-rounds-played 0
                     :start-time nil
                     :current-pattern nil
                     :next-pattern nil
                     :current-beat -1
                     ;; New fields
                     :current-pattern-info nil   ;; {:name :description :id} from library
                     :next-pattern-info nil
                     :library-index 0            ;; position in sorted library
                     :effective-bpm nil           ;; actual BPM (with auto-increase)
                     :chord-round-counter 0      ;; for chord cycling
                     :repeat-requested false
                     :current-song-fact nil}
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
            parsed (-> parsed
                       (update :level keyword)
                       (update :pattern-mode #(if % (keyword %) :library)))]
        (swap! app-state update :settings merge parsed))
      (catch :default _e nil))))

;; ---- Pattern helpers ----

(defn- gen-pattern-random [settings omissions]
  (let [{:keys [moves-per-measure level measures-per-block]} settings]
    (if (= level :advanced)
      (pat/generate-block measures-per-block moves-per-measure omissions)
      (pat/generate-pattern moves-per-measure omissions))))

(defn- gen-pattern-from-library [settings lib-idx]
  (let [{:keys [moves-per-measure]} settings
        entry (lib/get-pattern-at moves-per-measure lib-idx)]
    {:pattern (:pattern entry)
     :info (select-keys entry [:name :description :id :difficulty :shorthand])}))

(defn- gen-pattern [settings omissions & [{:keys [lib-idx]}]]
  (let [{:keys [pattern-mode level]} settings]
    (if (and (= pattern-mode :library) (not= level :advanced))
      (gen-pattern-from-library settings (or lib-idx 0))
      (gen-pattern-random settings omissions))))

(defn- gen-clean [settings]
  (let [{:keys [moves-per-measure level measures-per-block]} settings]
    (if (= level :advanced)
      (vec (repeat measures-per-block (pat/clean-pattern moves-per-measure)))
      (pat/clean-pattern moves-per-measure))))

(defn library-mode? []
  (and (= :library (get-in @app-state [:settings :pattern-mode]))
       (not= :advanced (get-in @app-state [:settings :level]))))

;; ---- Phase banner ----

(defn show-phase-banner! [text]
  (swap! app-state assoc :phase-banner {:text text :key (.now js/Date)})
  (js/setTimeout #(swap! app-state assoc :phase-banner nil) 2800))

;; ---- BPM auto-increase ----

(defn- apply-bpm-increase [session settings]
  (let [increase (:auto-bpm-increase settings)
        current-effective (or (:effective-bpm session) (:bpm settings))
        new-bpm (min 240 (+ current-effective increase))]
    new-bpm))

;; ---- State machine ----

(defn start-countdown! [on-beep on-done]
  (when-let [tid (:countdown-timer-id @app-state)]
    (js/clearInterval tid))
  (let [settings (:settings @app-state)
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
        is-lib (and (= (:pattern-mode settings) :library)
                    (not= (:level settings) :advanced))
        ;; In library mode, first real pattern is index 0
        first-lib (when is-lib (gen-pattern-from-library settings 0))
        next-pat (cond
                   ;; Library mode
                   is-lib
                   (if (and warmup? (> (:warmup-rounds settings) 1))
                     (gen-clean settings)
                     (:pattern first-lib))
                   ;; Random mode warmup
                   (and warmup? (> (:warmup-rounds settings) 1))
                   (gen-clean settings)
                   ;; Random mode first pattern
                   :else
                   (gen-pattern-random settings 1))
        next-info (when (and is-lib (not (and warmup? (> (:warmup-rounds settings) 1))))
                    (:info first-lib))]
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
                     :current-pattern (if (and (not warmup?) is-lib)
                                        (:pattern first-lib)
                                        pattern)
                     :next-pattern next-pat
                     :current-beat -1
                     :current-pattern-info (when (and (not warmup?) is-lib) (:info first-lib))
                     :next-pattern-info next-info
                     :library-index (if (and (not warmup?) is-lib) 1 0)
                     :effective-bpm (:bpm settings)
                     :chord-round-counter 0
                     :repeat-requested false})
    (when warmup?
      (show-phase-banner! "Warmup \u2014 No skips, feel the groove"))))

(defn advance-round!
  "Called when a full pattern playthrough completes.
   Does NOT reset current-beat \u2014 the metronome owns it."
  []
  (let [{:keys [game-state settings session]} @app-state
        {:keys [current-phase current-round repeat-count total-rounds-played
                next-pattern next-pattern-info library-index
                effective-bpm chord-round-counter repeat-requested]} session
        {:keys [rounds-per-phase pattern-repeats max-omissions warmup-rounds
                auto-bpm-increase]} settings
        is-lib (library-mode?)
        lib-total (when is-lib (lib/library-count (:moves-per-measure settings)))]

    ;; --- Handle repeat request ---
    (if repeat-requested
      (swap! app-state update :session assoc
             :repeat-count 1
             :repeat-requested false
             :total-rounds-played (inc total-rounds-played))

      (cond
        ;; --- Warmup ---
        (= game-state :warmup)
        (let [new-repeat (inc repeat-count)]
          (if (> new-repeat pattern-repeats)
            (let [new-round (inc current-round)]
              (if (> new-round warmup-rounds)
                ;; Warmup done, start playing
                (let [result (if is-lib
                               (gen-pattern-from-library settings 0)
                               {:pattern (gen-pattern-random settings 1)})
                      next-result (if is-lib
                                    (gen-pattern-from-library settings 1)
                                    {:pattern (gen-pattern-random settings 1)})
                      pat (or (:pattern result) result)
                      nxt (or (:pattern next-result) next-result)]
                  (swap! app-state assoc
                         :game-state :playing
                         :session (assoc (:session @app-state)
                                         :current-phase 1
                                         :current-round 1
                                         :repeat-count 1
                                         :total-rounds-played (inc total-rounds-played)
                                         :current-pattern pat
                                         :next-pattern nxt
                                         :current-pattern-info (:info result)
                                         :next-pattern-info (:info next-result)
                                         :library-index (if is-lib 2 0)
                                         :chord-round-counter 1))
                  (if is-lib
                    (show-phase-banner! (str (:name (:info result))))
                    (show-phase-banner! "Phase 1 \u2014 1 skip per measure")))
                ;; More warmup rounds
                (let [nxt (if (= new-round warmup-rounds)
                            (if is-lib
                              (:pattern (gen-pattern-from-library settings 0))
                              (gen-pattern-random settings 1))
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

        ;; --- Playing (Library mode) ---
        (and (= game-state :playing) is-lib)
        (let [new-repeat (inc repeat-count)]
          (if (> new-repeat pattern-repeats)
            ;; Move to next library pattern
            (let [new-lib-idx library-index
                  new-chord (inc chord-round-counter)]
              (if (>= new-lib-idx lib-total)
                ;; All library patterns done
                (swap! app-state assoc
                       :game-state :finished
                       :results {:total-time (- (.now js/Date) (:start-time session))
                                 :rounds-played (inc total-rounds-played)
                                 :max-phase current-phase})
                ;; Next pattern from library
                (let [result (gen-pattern-from-library settings new-lib-idx)
                      next-lib-idx (inc new-lib-idx)
                      next-result (when (< next-lib-idx lib-total)
                                    (gen-pattern-from-library settings next-lib-idx))
                      new-bpm (if (and (pos? auto-bpm-increase)
                                       (not= (:difficulty (:info result))
                                              (:difficulty (or next-pattern-info
                                                               (:current-pattern-info session)))))
                                (apply-bpm-increase session settings)
                                (or effective-bpm (:bpm settings)))]
                  (swap! app-state update :session assoc
                         :current-round (inc current-round)
                         :repeat-count 1
                         :total-rounds-played (inc total-rounds-played)
                         :current-pattern (:pattern result)
                         :next-pattern (or (:pattern next-result) (:pattern result))
                         :current-pattern-info (:info result)
                         :next-pattern-info (:info next-result)
                         :library-index (inc new-lib-idx)
                         :effective-bpm new-bpm
                         :chord-round-counter new-chord)
                  (when (not= (:difficulty (:info result))
                              (:difficulty (:current-pattern-info session)))
                    (show-phase-banner! (str (:name (:info result))))))))
            ;; Still repeating current pattern
            (swap! app-state update :session assoc
                   :repeat-count new-repeat
                   :total-rounds-played (inc total-rounds-played))))

        ;; --- Playing (Random mode) ---
        (= game-state :playing)
        (let [new-repeat (inc repeat-count)]
          (if (> new-repeat pattern-repeats)
            (let [new-round (inc current-round)
                  new-chord (inc chord-round-counter)]
              (if (> new-round rounds-per-phase)
                (let [new-phase (inc current-phase)]
                  (if (> new-phase max-omissions)
                    (swap! app-state assoc
                           :game-state :finished
                           :results {:total-time (- (.now js/Date) (:start-time session))
                                     :rounds-played (inc total-rounds-played)
                                     :max-phase current-phase})
                    (let [pat (gen-pattern-random settings new-phase)
                          nxt (gen-pattern-random settings new-phase)
                          new-bpm (if (pos? auto-bpm-increase)
                                    (apply-bpm-increase session settings)
                                    (or effective-bpm (:bpm settings)))]
                      (swap! app-state update :session assoc
                             :current-phase new-phase
                             :current-round 1
                             :repeat-count 1
                             :total-rounds-played (inc total-rounds-played)
                             :current-pattern pat
                             :next-pattern nxt
                             :effective-bpm new-bpm
                             :chord-round-counter new-chord)
                      (show-phase-banner!
                       (str "Phase " new-phase " \u2014 " new-phase
                            " skip" (when (> new-phase 1) "s") " per measure")))))
                (let [nxt (gen-pattern-random settings current-phase)]
                  (swap! app-state update :session assoc
                         :current-round new-round
                         :repeat-count 1
                         :total-rounds-played (inc total-rounds-played)
                         :current-pattern next-pattern
                         :next-pattern nxt
                         :chord-round-counter new-chord))))
            (swap! app-state update :session assoc
                   :repeat-count new-repeat
                   :total-rounds-played (inc total-rounds-played))))))))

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
                   :current-beat -1
                   :current-pattern-info nil
                   :next-pattern-info nil
                   :library-index 0
                   :effective-bpm nil
                   :chord-round-counter 0
                   :repeat-requested false
                   :current-song-fact nil}))

(defn repeat-pattern! []
  (swap! app-state assoc-in [:session :repeat-requested] true))

(defn set-beat! [idx]
  (swap! app-state assoc-in [:session :current-beat] idx))

(defn set-song-fact! [fact]
  (swap! app-state assoc-in [:session :current-song-fact] fact))

(defn update-setting! [k v]
  (swap! app-state assoc-in [:settings k] v)
  (save-settings!))

(defn toggle-advanced! []
  (swap! app-state update :show-advanced not))

(defn get-effective-bpm []
  (or (get-in @app-state [:session :effective-bpm])
      (get-in @app-state [:settings :bpm])))
