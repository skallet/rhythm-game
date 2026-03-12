(ns guitar-hero.core
  (:require [reagent.dom :as rdom]
            [guitar-hero.state :as state]
            [guitar-hero.components :as components]))

(defn mount-root []
  (rdom/render [components/app]
               (.getElementById js/document "app")))

(defn init []
  (state/load-settings!)
  (mount-root))
