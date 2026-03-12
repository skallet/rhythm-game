(ns guitar-hero.pattern-library)

;; ============================================================
;; Curated strumming patterns from real music
;; ============================================================
;; Each position: :down, :up, or :omit
;; Even index = downstroke direction, odd = upstroke direction
;; :omit means arm still moves but doesn't touch strings

;; ---- 8th-note patterns (8 moves per measure) ----

(def patterns-8
  [{:id :full-8
    :name "Full Strum"
    :description "All 8th notes — master this first"
    :difficulty 1
    :pattern [:down :up :down :up :down :up :down :up]}
   {:id :down-only-8
    :name "Downstrokes Only"
    :description "Skip all upstrokes"
    :difficulty 1
    :pattern [:down :omit :down :omit :down :omit :down :omit]}
   {:id :island
    :name "Island Strum"
    :description "The world's most popular pattern"
    :shorthand "D_DU_UDU"
    :difficulty 2
    :pattern [:down :omit :down :up :omit :up :down :up]}
   {:id :folk
    :name "Folk Strum"
    :description "Steady and driving"
    :shorthand "D_D_DUDU"
    :difficulty 2
    :pattern [:down :omit :down :omit :down :up :down :up]}
   {:id :pop-rock
    :name "Pop Rock"
    :description "Energetic and common"
    :shorthand "DU_UDU_U"
    :difficulty 2
    :pattern [:down :up :omit :up :down :up :omit :up]}
   {:id :country
    :name "Country"
    :description "Bass note then strum"
    :shorthand "D__UDU_U"
    :difficulty 2
    :pattern [:down :omit :omit :up :down :up :omit :up]}
   {:id :ballad
    :name "Ballad"
    :description "Gentle and flowing"
    :shorthand "D_DU_UDU"
    :difficulty 2
    :pattern [:down :omit :down :up :omit :up :down :up]}
   {:id :reggae
    :name "Reggae Skank"
    :description "Upstrokes on the off-beats"
    :shorthand "_U_U_U_U"
    :difficulty 3
    :pattern [:omit :up :omit :up :omit :up :omit :up]}
   {:id :syncopated
    :name "Syncopated"
    :description "Accents land between beats"
    :shorthand "D_D__UDU"
    :difficulty 3
    :pattern [:down :omit :down :omit :omit :up :down :up]}
   {:id :ska
    :name "Ska Upstroke"
    :description "All upstrokes with accent"
    :shorthand "_U_U_U_U"
    :difficulty 3
    :pattern [:omit :up :omit :up :omit :up :omit :up]}
   {:id :blues-shuffle
    :name "Blues Shuffle"
    :description "Swung feel, strong downbeats"
    :shorthand "DU_UDUDU"
    :difficulty 3
    :pattern [:down :up :omit :up :down :up :down :up]}])

;; ---- Quarter-note patterns (4 moves per measure) — all downstrokes ----

(def patterns-4
  [{:id :full-4
    :name "Quarter Notes"
    :description "Steady downstrokes on every beat"
    :difficulty 1
    :pattern [:down :down :down :down]}
   {:id :half-time
    :name "Half Time"
    :description "Beats 1 and 3 only"
    :difficulty 1
    :pattern [:down :omit :down :omit]}
   {:id :backbeat
    :name "Backbeat"
    :description "Beats 2 and 4 — feel the groove"
    :difficulty 2
    :pattern [:omit :down :omit :down]}
   {:id :one-drop
    :name "One Drop"
    :description "Only beat 1 — minimalist"
    :difficulty 2
    :pattern [:down :omit :omit :omit]}])

;; ---- 16th-note patterns (16 moves per measure) ----

(def patterns-16
  [{:id :full-16
    :name "Full 16ths"
    :description "All sixteenth notes — fast!"
    :difficulty 1
    :pattern [:down :up :down :up :down :up :down :up
              :down :up :down :up :down :up :down :up]}
   {:id :funk-16
    :name "Funk 16ths"
    :description "Classic funk with ghost strums"
    :difficulty 3
    :pattern [:down :omit :down :up :omit :up :down :omit
              :omit :up :down :up :omit :up :down :up]}
   {:id :latin-16
    :name "Latin 16ths"
    :description "Syncopated Latin feel"
    :difficulty 3
    :pattern [:down :up :omit :up :down :omit :down :up
              :omit :up :down :up :down :omit :down :up]}])

;; ---- Library access functions ----

(defn get-library
  "Get all patterns for a given subdivision."
  [moves-per-measure]
  (case (int moves-per-measure)
    4  patterns-4
    8  patterns-8
    16 patterns-16
    patterns-8))

(defn get-sorted-library
  "Get patterns sorted by difficulty."
  [moves-per-measure]
  (sort-by :difficulty (get-library moves-per-measure)))

(defn library-count
  "Number of patterns in library for given subdivision."
  [moves-per-measure]
  (count (get-library moves-per-measure)))

(defn get-pattern-at
  "Get pattern at index (wrapping around)."
  [moves-per-measure idx]
  (let [lib (get-sorted-library moves-per-measure)]
    (nth lib (mod idx (count lib)))))

;; ---- Chord progressions ----

(def chord-progressions
  [{:name "Am - G"
    :chords ["Am" "G"]}
   {:name "C - G - Am - F"
    :chords ["C" "G" "Am" "F"]}
   {:name "G - Em - C - D"
    :chords ["G" "Em" "C" "D"]}
   {:name "Em - C - G - D"
    :chords ["Em" "C" "G" "D"]}
   {:name "A - D - E"
    :chords ["A" "D" "E"]}
   {:name "Am - Dm - E - Am"
    :chords ["Am" "Dm" "E" "Am"]}
   {:name "D - A - Bm - G"
    :chords ["D" "A" "Bm" "G"]}
   {:name "C - F - G - C"
    :chords ["C" "F" "G" "C"]}])

(defn get-chord
  "Get chord name for a given round within a progression."
  [progression-idx round]
  (when-let [prog (nth chord-progressions progression-idx nil)]
    (let [chords (:chords prog)]
      (nth chords (mod round (count chords))))))

(defn progression-count [] (count chord-progressions))
