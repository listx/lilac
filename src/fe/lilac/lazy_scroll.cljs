(ns lilac.lazy-scroll
  (:require [lilac.block-controls :refer [expand-collapsed-block!]]
            [lilac.focus :refer [activate activate-element deactivate-element]]))

(defn- href->id [href]
  (.substring href 1))

(defn- get-breadcrumbs-height []
  (or (some-> js/document
              (.querySelector ".breadcrumbs")
              (.-parentElement)
              (.-offsetHeight))
      0))

(defn- visible? [elt]
  (let [rect (.getBoundingClientRect elt) ;
        bch (get-breadcrumbs-height)
        rect-top (- (.-top rect) bch)
        rect-bottom (- (.-bottom rect) bch)
        window-height (.-innerHeight js/window)
        is-visible (and (< rect-top window-height) ;
                        (> rect-bottom 0))]
    is-visible))

(defn- maybe-scroll [elt]
  (when-not (visible? elt)
    (.scrollIntoView elt)))

(defn- maybe-scroll-by-hash [_popstate-event]
  (let [href (.-hash (.-location js/window))
        id (href->id href)] ;
    (when-let [target-element (-> js/document (.getElementById id))]
      (expand-collapsed-block! target-element) ;
      (activate target-element) ;
      (maybe-scroll target-element)))) ;

(defn- has-modifier-key? [event]
  (or (.-ctrlKey event)
      (.-metaKey event)
      (.-shiftKey event)
      (.-altKey event)))

(defn- weaken-anchor-links []
  (let [links (-> js/document (.querySelectorAll "a[href^=\"#\"]"))]
    (doseq [link links]
      (.addEventListener link "click"
        (fn [event]
          (let [href (.getAttribute link "href")
                id (href->id href)
                old-href (.-hash js/location)]
            (when-let [target-element (and (not (has-modifier-key? event)) ;
                                           (-> js/document (.getElementById id)))]
              (.preventDefault event) ;
              (if (= href old-href)
                (if (.contains (.-classList target-element) "active") ;
                  (deactivate-element target-element)
                  (activate-element target-element))
                (do
                  (.pushState (.-history js/window) nil nil href) ;
                  (maybe-scroll-by-hash nil))))))))))

(defn init [] ;
  (weaken-anchor-links) ;
  (.addEventListener js/window "popstate" maybe-scroll-by-hash) ;
  (maybe-scroll-by-hash nil)) ;
