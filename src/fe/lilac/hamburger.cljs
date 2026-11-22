(ns lilac.hamburger
  (:require [lilac.block-controls :refer [set-expanded!]]))

(defn init-sidebar-for-mobile []
  (let [sidebar (.getElementById js/document "tocs")
        hamburger  (.getElementById js/document "hamburger")
        set-open! (fn [open?] ;
                    (-> sidebar .-classList (.toggle "active" open?))
                    (set-expanded! hamburger open?))]

    ;
    (.addEventListener hamburger "click"
      (fn [e]
        (.stopPropagation e)
        (set-open! (not (-> sidebar .-classList (.contains "active"))))))

    ;
    (.addEventListener js/document "click"
      (fn [e]
        (let [target (.-target e)]
          (when (and (-> sidebar .-classList (.contains "active"))
                     (or (not (.contains sidebar target))
                         (.closest target "a"))) ;
            (set-open! false)))))

    ;
    (.addEventListener js/document "keydown"
      (fn [e]
        (when (and (= (.-key e) "Escape")
                   (-> sidebar .-classList (.contains "active")))
          (set-open! false)
          (when (.contains sidebar (.-activeElement js/document))
            (.focus hamburger)))))))

(defn init []
  (.addEventListener js/document "DOMContentLoaded"
    (fn [_] (init-sidebar-for-mobile))))
