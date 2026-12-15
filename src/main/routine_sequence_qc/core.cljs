(ns routine-sequence-qc.core
  (:require [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [routine-sequence-qc.components :as c]
            [routine-sequence-qc.loaders :as loaders]
            [routine-sequence-qc.requests :as requests]
            [routine-sequence-qc.run-id :as run-id]
            [routine-sequence-qc.state :refer [db]]))

(def app-version "v3.5.0")

;; Event handlers

(defn get-selected-rows
  "Get selected rows from a selectionChanged event, as Clojure maps."
  [^js e]
  (map (fn [^js node] (js->clj (.-data node) :keywordize-keys true))
       (.getSelectedNodes (.-api e))))

(defn run-selected
  "selectionChanged handler for the runs table: load QC data for the newly
  selected run. The event also fires when a run is deselected; then there's
  nothing to load, and the QC tables are cleared."
  [e]
  (let [run-id (:run_id (first (get-selected-rows e)))]
    (when run-id
      (loaders/load-library-qc run-id)
      (loaders/load-species-abundance run-id))
    (swap! db assoc :selected-run-id run-id)))

(defn restore-run-selection
  "Select the run recorded in the db once the runs grid has rows. The grid
  forgets its selection when it remounts (in development, Reagent remounts
  the whole app on every hot reload), and this keeps the checkbox in step
  with the QC tables."
  [^js e]
  (when-let [run-id (:selected-run-id @db)]
    (some-> (.getRowNode (.-api e) run-id) (.setSelected true))))

(defn dismiss-error! [url]
  (swap! db requests/dismiss url))

;; Row data for tables

(defn index-qc-metrics
  "Add :qc_metrics to `run`: its :checked_metrics as a map keyed by metric
  name, e.g. {\"ErrorRate\" {:metric \"ErrorRate\" :value 0.5 ...}}. This
  lets grid columns refer to a metric with a field path such as
  \"qc_metrics.ErrorRate.value\"."
  [run]
  (assoc run :qc_metrics (into {}
                               (map (juxt :metric identity))
                               (get-in run [:run_qc_check :checked_metrics]))))

(defn add-multiqc-link
  [{:keys [run_id] :as run}]
  (assoc run :multiqc_link (str "data/multiqc/" run_id "_multiqc.html")))

(defn runs-row-data [db-state]
  (->> (:runs db-state)
       (map index-qc-metrics)
       (map add-multiqc-link)))

(defn current-checks
  "For each run QC metric, the check from the most recent run that has
  one, keyed by metric name. Used to show current thresholds."
  [runs]
  (->> (sort-by :run_id run-id/compare-run-ids runs)
       (mapcat #(get-in % [:run_qc_check :checked_metrics]))
       (reduce (fn [acc check] (assoc acc (:metric check) check)) {})))

(defn bases-to-megabases
  "Convert a count of bases to megabases. Missing values stay missing."
  [n]
  (when (number? n)
    (/ n 1000000)))

(defn library-qc-row-data [db-state]
  (let [run-id (:selected-run-id db-state)
        fastqc-link (fn [library-id read]
                      (str "data/fastqc/" run-id "/" library-id "_" read "_fastqc.html"))]
    (for [library (get-in db-state [:library-qc run-id])]
      (assoc library
             :total_megabases (bases-to-megabases (:total_bases library))
             :fastqc_r1_link (fastqc-link (:library_id library) "R1")
             :fastqc_r2_link (fastqc-link (:library_id library) "R2")))))

(defn fraction-to-percent
  "Missing values stay missing."
  [x]
  (when (number? x)
    (* 100 x)))

(defn species-abundance-row-data [db-state]
  (let [run-id (:selected-run-id db-state)]
    (for [library (get-in db-state [:species-abundance run-id])]
      (reduce (fn [row n]
                (assoc row (keyword (str "abundance_" n "_percent_total_reads"))
                       (fraction-to-percent (get row (keyword (str "abundance_" n "_fraction_total_reads"))))))
              (assoc library :bracken_link (str "data/bracken-species-abundances/" run-id "/"
                                                (:library_id library) "_bracken_species_abundances.tsv"))
              (range 1 6)))))

;; Loading and empty states

(defn runs-no-rows-message [db-state]
  (if (= :error (get-in db-state [:requests loaders/runs-url :status]))
    "Sequencing runs couldn't be loaded (see the message above)"
    "No sequencing runs"))

(defn qc-no-rows-message
  "What to show in an empty QC table. `what` names the data, e.g. \"library QC\"."
  [db-state what]
  (if (:selected-run-id db-state)
    (str "No " what " for this run")
    (str "Select a run to see " what)))

(defn qc-loading?
  "True while the selected run's `kind` (:library-qc or :species-abundance)
  request is in flight."
  [db-state kind]
  (when-let [run-id (:selected-run-id db-state)]
    (requests/loading? db-state {:kind kind :run-id run-id})))

;; Layout
;;
;; The page is a flex column (.app in style.css): the header and any
;; notices take the height they need and .app-body fills the rest. Inside
;; the body, resizable panels put the runs table on the left and stack the
;; library QC and species abundance tables on the right. Each panel has its
;; own error boundary, so a rendering bug in one table leaves the others
;; working.

(defn app
  "Root component."
  []
  (let [db-state @db
        run-id (:selected-run-id db-state)]
    [:div.app
     [c/header app-version]
     [c/demo-notice (get-in db-state [:demo :message])]
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "horizontal" :style {:height "100%"}}

       [c/panel {:id "runs"
                 ;; Fits the run ID, QC status and MultiQC columns; widen
                 ;; it to see the run QC metrics. Keeps its width when the
                 ;; window is resized.
                 :defaultSize "540px"
                 :minSize "250px"
                 :groupResizeBehavior "preserve-pixel-size"}
        [c/error-boundary
         [c/sequencing-runs-table {:row-data (runs-row-data db-state)
                                   :current-checks (current-checks (:runs db-state))
                                   :loading? (requests/loading? db-state {:kind :sequencing-runs})
                                   :no-rows-message (runs-no-rows-message db-state)
                                   :on-first-data-rendered restore-run-selection
                                   :on-selection-changed run-selected}]]]

       [c/resize-handle]

       [c/panel {:id "qc" :minSize "30"}
        [c/panel-group {:orientation "vertical"}
         [c/panel {:id "library-qc" :defaultSize "50" :minSize "10"}
          [c/error-boundary
           [c/library-qc-table {:row-data (library-qc-row-data db-state)
                                :run-id run-id
                                :loading? (qc-loading? db-state :library-qc)
                                :no-rows-message (qc-no-rows-message db-state "library QC")}]]]
         [c/resize-handle]
         [c/panel {:id "species-abundance" :minSize "10"}
          [c/error-boundary
           [c/species-abundance-table {:row-data (species-abundance-row-data db-state)
                                       :run-id run-id
                                       :loading? (qc-loading? db-state :species-abundance)
                                       :no-rows-message (qc-no-rows-message db-state "species abundances")}]]]]]]]]))

;; Startup

(defonce root
  (when (exists? js/document)
    (rdomc/create-root (.getElementById js/document "app"))))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in the `defonce` app state db atom."
  []
  (render))

(defn ^:export init!
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ag-grid-community/ModuleRegistry #js [ag-grid-community/AllCommunityModule])
  (loaders/load-demo-notice)
  (loaders/load-sequencing-runs)
  (render))
