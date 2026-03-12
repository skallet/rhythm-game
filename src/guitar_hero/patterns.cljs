(ns guitar-hero.patterns)

;; Always 4 beats per measure. Moves-per-measure (4/8/16) controls subdivision.
;; moves-per-beat = moves-per-measure / 4

(defn clean-pattern
  "Generate a clean pattern of given length.
   4 moves (quarter notes): all :down (real quarter-note strumming).
   8/16 moves (eighth/sixteenth notes): alternates :down :up."
  [num-moves]
  (if (= num-moves 4)
    [:down :down :down :down]
    (vec (take num-moves (cycle [:down :up])))))

(defn generate-pattern
  "Generate a pattern with num-omissions random omissions."
  [num-moves num-omissions]
  (let [base (clean-pattern num-moves)
        positions (take num-omissions (shuffle (range num-moves)))]
    (reduce (fn [p idx] (assoc p idx :omit)) base positions)))

(defn generate-block
  "Generate a block of measures for advanced level."
  [num-measures num-moves num-omissions]
  (mapv (fn [_] (generate-pattern num-moves num-omissions))
        (range num-measures)))

(defn move-label
  "Musical counting label for a move position.
   4 moves:  1, 2, 3, 4
   8 moves:  1, &, 2, &, 3, &, 4, &
   16 moves: 1, e, &, a, 2, e, &, a, 3, e, &, a, 4, e, &, a"
  [idx moves-per-measure]
  (let [mpb (/ moves-per-measure 4)  ;; moves per beat
        beat-num (inc (quot idx mpb))
        pos-in-beat (mod idx mpb)]
    (case mpb
      1 (str beat-num)
      2 (if (zero? pos-in-beat) (str beat-num) "&")
      4 (case pos-in-beat
          0 (str beat-num)
          1 "e"
          2 "&"
          3 "a")
      (str (inc idx)))))

(defn beat-boundary?
  "Is this move index on a beat boundary (where metronome clicks)?"
  [idx moves-per-measure]
  (zero? (mod idx (/ moves-per-measure 4))))

(defn downbeat?
  "Is this a downbeat (beat 1) of the measure?"
  [idx]
  (zero? idx))

(defn display-arrow
  "Arrow for the arm direction at this position.
   4 moves (quarter notes): always downstroke.
   8/16 moves: even=down, odd=up."
  [idx moves-per-measure]
  (if (= moves-per-measure 4)
    "\u2193"
    (if (even? idx) "\u2193" "\u2191")))

(defn display-char
  "Display character for a beat value."
  [v]
  (case v
    :down "\u2193"
    :up   "\u2191"
    :omit "\u2013"
    "?"))
