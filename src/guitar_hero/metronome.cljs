(ns guitar-hero.metronome)

;; Web Audio API lookahead scheduler
;; BPM = quarter notes (beats). Moves subdivide beats (4/8/16 per measure).

(defonce audio-ctx (atom nil))
(defonce scheduler-id (atom nil))
(defonce state (atom nil))

(def ^:const schedule-ahead 0.1)
(def ^:const scheduler-interval 25)

(defn- create-click! [ctx time freq gain-val duration & [{:keys [type]}]]
  (let [osc (.createOscillator ctx)
        gain (.createGain ctx)]
    (set! (.-type osc) (or type "square"))
    (set! (.. osc -frequency -value) freq)
    (.setValueAtTime (.-gain gain) gain-val time)
    (.exponentialRampToValueAtTime (.-gain gain) 0.001 (+ time duration))
    (.connect osc gain)
    (.connect gain (.-destination ctx))
    (.start osc time)
    (.stop osc (+ time duration))))

(defn- create-strum-sound!
  "Create a more guitar-like strum sound using filtered noise."
  [ctx time is-down gain-val duration]
  (let [;; Use multiple detuned oscillators for a richer strum
        freqs (if is-down [196 247 330] [330 392 494])
        master-gain (.createGain ctx)]
    (.setValueAtTime (.-gain master-gain) gain-val time)
    (.exponentialRampToValueAtTime (.-gain master-gain) 0.001 (+ time duration))
    (.connect master-gain (.-destination ctx))
    (doseq [freq freqs]
      (let [osc (.createOscillator ctx)
            osc-gain (.createGain ctx)]
        (set! (.-type osc) "triangle")
        (set! (.. osc -frequency -value) freq)
        (.setValueAtTime (.-gain osc-gain) (/ gain-val (count freqs)) time)
        (.connect osc osc-gain)
        (.connect osc-gain master-gain)
        (.start osc time)
        (.stop osc (+ time duration))))))

(defn- schedule-note! [ctx time move-idx moves-per-measure moves-per-beat sound-on on-beat get-move-value]
  ;; Visual update for every move
  (let [delay-ms (* 1000 (max 0 (- time (.-currentTime ctx))))]
    (js/setTimeout #(on-beat move-idx) delay-ms))
  (when sound-on
    (let [move-val (when get-move-value (get-move-value move-idx))
          is-omit (= move-val :omit)
          is-down (or (= moves-per-measure 4) (even? move-idx))]
      ;; Beat boundary: normal click or muted ghost click if omitted
      (if (zero? (mod move-idx moves-per-beat))
        (let [beat-in-measure (quot move-idx moves-per-beat)
              accent? (zero? beat-in-measure)]
          (if is-omit
            ;; Muted ghost tick — very quiet, short, sine wave
            (create-click! ctx time 400 0.06 0.02 {:type "sine"})
            ;; Strum-like sound on beat boundaries
            (if accent?
              (do
                (create-click! ctx time 1000 0.25 0.04)
                (create-strum-sound! ctx time is-down 0.12 0.08))
              (do
                (create-click! ctx time 800 0.15 0.03)
                (create-strum-sound! ctx time is-down 0.08 0.06)))))
        ;; Off-beat: strum sound or ghost tick
        (if is-omit
          (create-click! ctx time 300 0.04 0.015 {:type "sine"})
          ;; Subtle strum on off-beats
          (create-strum-sound! ctx time is-down 0.05 0.05))))))

(defn- scheduler-tick! []
  (when-let [_s @state]
    (let [ctx @audio-ctx
          current-time (.-currentTime ctx)]
      (loop []
        (when (and @state (< (:next-note-time @state) (+ current-time schedule-ahead)))
          (let [{:keys [next-note-time move-idx total-moves
                        seconds-per-move moves-per-measure moves-per-beat
                        sound-on on-beat on-round-complete get-move-value]} @state
                next-idx (mod (inc move-idx) total-moves)
                wrapped? (zero? next-idx)]
            ;; Schedule round-complete slightly before beat 0 of next round
            (when wrapped?
              (let [beat-0-time (+ next-note-time seconds-per-move)
                    delay-ms (* 1000 (max 0 (- (- beat-0-time 0.03) (.-currentTime ctx))))]
                (js/setTimeout on-round-complete delay-ms)))
            ;; Schedule this move
            (schedule-note! ctx next-note-time move-idx moves-per-measure
                            moves-per-beat sound-on on-beat get-move-value)
            ;; Advance
            (swap! state assoc
                   :move-idx next-idx
                   :next-note-time (+ next-note-time seconds-per-move)))
          (recur))))))

(defn start!
  "Start the metronome.
   :bpm - quarter notes per minute (beats)
   :moves-per-measure - 4/8/16 moves in one measure
   :measures - number of measures (1 for simple, 2+ for advanced)
   :sound-on, :on-beat, :on-round-complete"
  [{:keys [bpm moves-per-measure measures sound-on on-beat on-round-complete get-move-value]}]
  (when-not @audio-ctx
    (reset! audio-ctx (js/AudioContext.)))
  (when (= "suspended" (.-state @audio-ctx))
    (.resume @audio-ctx))
  (let [ctx @audio-ctx
        moves-per-beat (/ moves-per-measure 4)
        seconds-per-beat (/ 60.0 bpm)
        seconds-per-move (/ seconds-per-beat moves-per-beat)
        total-moves (* moves-per-measure measures)]
    (reset! state
            {:move-idx 0
             :next-note-time (+ (.-currentTime ctx) 0.05)
             :seconds-per-move seconds-per-move
             :total-moves total-moves
             :moves-per-measure moves-per-measure
             :moves-per-beat moves-per-beat
             :sound-on sound-on
             :on-beat on-beat
             :on-round-complete on-round-complete
             :get-move-value get-move-value})
    (when @scheduler-id
      (js/clearInterval @scheduler-id))
    (reset! scheduler-id (js/setInterval scheduler-tick! scheduler-interval))))

(defn stop! []
  (when @scheduler-id
    (js/clearInterval @scheduler-id)
    (reset! scheduler-id nil))
  (reset! state nil)
  (when @audio-ctx
    (.close @audio-ctx)
    (reset! audio-ctx nil)))

(defn pause! []
  (when @audio-ctx
    (.suspend @audio-ctx))
  (when @scheduler-id
    (js/clearInterval @scheduler-id)
    (reset! scheduler-id nil)))

(defn resume! []
  (when @audio-ctx
    (.resume @audio-ctx)
    (when (and @state (nil? @scheduler-id))
      (swap! state assoc :next-note-time (+ (.-currentTime @audio-ctx) 0.05))
      (reset! scheduler-id (js/setInterval scheduler-tick! scheduler-interval)))))

(defn ensure-ctx! []
  (when-not @audio-ctx
    (reset! audio-ctx (js/AudioContext.)))
  (when (= "suspended" (.-state @audio-ctx))
    (.resume @audio-ctx)))

(defn countdown-beep! [high?]
  (when @audio-ctx
    (create-click! @audio-ctx (.-currentTime @audio-ctx)
                   (if high? 1200 800) 0.25 0.08)))

(defn update-sound! [on?]
  (when @state
    (swap! state assoc :sound-on on?)))

(defn update-bpm!
  "Update the metronome BPM without restarting. Adjusts timing seamlessly."
  [bpm moves-per-measure]
  (when @state
    (let [moves-per-beat (/ moves-per-measure 4)
          seconds-per-beat (/ 60.0 bpm)
          seconds-per-move (/ seconds-per-beat moves-per-beat)]
      (swap! state assoc :seconds-per-move seconds-per-move))))
