(ns lilac.hamburger)

(defn init-sidebar-for-mobile []
  (let [sidebar (.getElementById js/document "tocs")
        hamburger  (.getElementById js/document "hamburger")]

    ;
    (.addEventListener hamburger "click"
      (fn [e]
        (.stopPropagation e)
        (-> sidebar .-classList (.toggle "active"))))

    ;
    (.addEventListener js/document "click"
      (fn [e]
        (let [target (.-target e)]
          (when (and (-> sidebar .-classList (.contains "active"))
                     (or (not (.contains sidebar target))
                         (.closest target "a"))) ;
            (-> sidebar .-classList (.remove "active"))))))

    ;
    (.addEventListener js/document "keydown"
      (fn [e]
        (when (and (= (.-key e) "Escape")
                   (-> sidebar .-classList (.contains "active")))
          (-> sidebar .-classList (.remove "active"))
          (when (.contains sidebar (.-activeElement js/document))
            (.focus hamburger)))))))

(defn init []
  (.addEventListener js/document "DOMContentLoaded"
    (fn [_] (init-sidebar-for-mobile))))
