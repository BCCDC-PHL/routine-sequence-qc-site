(ns routine-sequence-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `routine-sequence-qc.core` and `routine-sequence-qc.loaders`."
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [react-resizable-panels :refer [Group Panel Separator]]
            [routine-sequence-qc.run-id :as run-id]))

(def ag-grid-react (r/adapt-react-class AgGridReact))

;; Resizable layout
;;
;; Thin wrappers around react-resizable-panels. A `panel-group` lays out its
;; `panel` children in a row (:orientation "horizontal") or column
;; ("vertical"); put a `resize-handle` between panels to let users drag
;; the boundary. Panel sizes given as strings are percentages, unless they
;; end in "px".

(def panel-group (r/adapt-react-class Group))

(def ^:private panel* (r/adapt-react-class Panel))

(defn panel
  "A resizable panel. Its content is given the panel's full height so
  tables inside can size themselves with height: 100%."
  [props & children]
  (into [panel* (update props :style #(merge {:height "100%"} %))] children))

(def separator (r/adapt-react-class Separator))

(defn resize-handle []
  [separator {:className "resize-handle"}])

;; Header

(defn header
  "Page header: title and app version on the left, logo on the right.
  Styled by the .app-header rules in style.css."
  [app-version]
  [:header.app-header
   [:div.app-title
    [:h1 "Routine Sequence QC"]
    [:span.app-version app-version]]
   [:img {:src "images/logo.svg" :alt "BCCDC logo" :height "48px"}]])

(defn demo-notice
  "A notice that the site is showing demo data. Renders nothing without a
  message."
  [message]
  (when message
    [:div.demo-notice {:role "note"} message]))

;; Errors

(defn error-banner
  "Lists data files that failed to load, each with Retry and Dismiss.
  `errors` is a seq of [url request] pairs (see
  routine-sequence-qc.requests/errors). Renders nothing when there are no
  errors."
  [{:keys [errors on-dismiss]}]
  (when (seq errors)
    [:div.error-banner {:role "alert"}
     (for [[url {:keys [label message retry]}] errors]
       ^{:key url}
       [:div.error-banner-item
        [:span [:strong "Couldn't load " label ": "] message]
        [:span.error-banner-actions
         [:button {:on-click retry} "Retry"]
         [:button {:on-click #(on-dismiss url) :aria-label "Dismiss"} "×"]]])]))

(def error-boundary
  "Catches errors thrown while rendering its children, so a bug in one panel
  shows a message there instead of blanking the whole page.

  The error has to live in React state set by getDerivedStateFromError:
  React re-renders the boundary straight after that, before
  componentDidCatch runs, so anything set later is too late."
  (r/create-class
   {:display-name "ErrorBoundary"
    :get-derived-state-from-error (fn [e] #js {:error e})
    :component-did-catch (fn [_this e _info]
                           (js/console.error "Render error caught by boundary" e))
    :reagent-render
    (fn [& children]
      (let [^js this (r/current-component)
            ^js state (.-state this)
            error (when state (.-error state))]
        (if error
          [:div.panel-error
           [:p [:strong "Something went wrong displaying this panel."]]
           [:p.panel-error-detail (str (or (ex-message error) (.-message ^js error) error))]
           [:button {:on-click #(.setState this #js {:error nil})} "Try again"]]
          (into [:<>] children))))}))

;; Cells

(defn- select-contents!
  "Select all the text inside DOM element `el`."
  [el]
  (some-> (js/window.getSelection) (.selectAllChildren el)))

(defn- copy-button
  "Copies `text` to the clipboard and briefly shows a tick. Needs a secure
  context (https or localhost); clipboard failures fall back to selecting
  the text so the user can press Ctrl+C."
  [_text _select-fallback!]
  (let [copied? (r/atom false)]
    (fn [text select-fallback!]
      [:button.copy-button
       {:type "button"
        :title "Copy to clipboard"
        :aria-label (str "Copy " text)
        :on-click (fn [e]
                    (.stopPropagation e)
                    (-> (js/navigator.clipboard.writeText text)
                        (.then (fn []
                                 (reset! copied? true)
                                 (js/setTimeout #(reset! copied? false) 1500)))
                        (.catch (fn [_] (select-fallback!)))))}
       (if @copied? "✓" "⧉")])))

(defn- id-cell
  [{:keys [value copy-button?]}]
  (let [text-el (atom nil)
        select! #(some-> @text-el select-contents!)]
    [:span.id-cell
     [:span.id-cell-text {:ref #(reset! text-el %)
                          :on-double-click select!}
      value]
     (when (and copy-button? value js/navigator.clipboard)
       [copy-button value select!])]))

(defn id-cell-renderer
  "Returns a cellRenderer for ID columns. IDs like
  20251201_SH01234_0012_ASC2104829-SC3 contain a \"-\", which the browser
  treats as a word break; double-clicking these cells selects the whole ID
  instead. With `copy-button?`, a copy button appears when the row is
  hovered."
  [& {:keys [copy-button?]}]
  (fn [^js params]
    (r/as-element [id-cell {:value (.-value params)
                            :copy-button? copy-button?}])))

(defn link-cell-renderer
  "Returns a cellRenderer that shows the cell's URL as a link labelled
  `text`, opening in a new tab."
  [text]
  (fn [^js params]
    (when-let [href (.-value params)]
      (r/as-element [:a.link-button {:href href :target "_blank" :rel "noopener noreferrer"} text]))))

(defn fixed
  "A valueFormatter showing numbers with `decimals` decimal places. Values
  stay numbers in the row data, so sorting and number filters work on them.
  Missing values are shown blank."
  [decimals]
  (fn [^js params]
    (let [v (.-value params)]
      (if (number? v) (.toFixed v decimals) ""))))

(defn link-column
  "Column def for a column of links."
  [field header-name text]
  {:field field
   :headerName header-name
   :cellRenderer (link-cell-renderer text)
   :width 100
   :minWidth 90
   :sortable false
   :filter false
   :floatingFilter false})

;; Tables

(def default-col-def
  ;; :minWidth stops sizeColumnsToFit squeezing headers into unreadable
  ;; stubs in a narrow table; it scrolls sideways instead.
  {:minWidth 100
   :sortable true
   :resizable true
   :filter true
   :floatingFilter true})

(defn today-iso-date
  "Today's local date as YYYY-MM-DD, for export file names."
  []
  (let [d (js/Date.)
        pad #(.padStart (str %) 2 "0")]
    (str (.getFullYear d) "-" (pad (inc (.getMonth d))) "-" (pad (.getDate d)))))

(defn- table
  "An ag-grid table that fills its container, with an Export CSV button
  below it when `export-file-name` is given. `opts` is merged over the
  defaults shared by every table on the page.

  `loading?` shows ag-grid's loading overlay; `no-rows-message` is shown
  when there are no rows; `on-first-data-rendered` is called with the grid
  event once rows appear. Columns are fitted to the table's width unless
  `size-to-fit?` is false."
  [_props _opts]
  (let [grid-api (atom nil)
        ;; ag-grid doesn't redraw a no-rows overlay that's already showing
        ;; when overlayNoRowsTemplate changes, so the message would go stale
        ;; (e.g. after a run is deselected). This overlay component reads
        ;; the message from a ratom instead, so it updates in place.
        message (r/atom nil)
        no-rows-overlay (r/reactify-component (fn [] [:span @message]))]
    (fn [{:keys [loading? no-rows-message on-first-data-rendered export-file-name size-to-fit?]
          :or {size-to-fit? true}}
         opts]
      (reset! message (or no-rows-message "No rows"))
      (let [fit! (fn [^js e] (when size-to-fit? (.sizeColumnsToFit (.-api e))))]
        [:div.table-panel
         [:div.ag-theme-balham.table-grid
          [ag-grid-react
           (merge {:loading (boolean loading?)
                   :noRowsOverlayComponent no-rows-overlay
                   :defaultColDef default-col-def
                   :theme "legacy"
                   :pagination false
                   :enableCellTextSelection true
                   :enableBrowserTooltips true
                   :onGridReady (fn [^js e] (reset! grid-api (.-api e)))
                   :onFirstDataRendered (fn [^js e]
                                          (fit! e)
                                          (when on-first-data-rendered (on-first-data-rendered e)))
                   :onGridSizeChanged fit!}
                  opts)]]
         (when export-file-name
           [:div.table-toolbar
            [:button {:on-click #(some-> ^js @grid-api
                                         (.exportDataAsCsv #js {:fileName (export-file-name)}))}
             "Export CSV"]])]))))

;; Sequencing runs table

(def qc-status-class-rules
  "cellClassRules colouring a run QC status cell via the qc-* classes in
  style.css. Runs without a QC check (collected before run QC checks
  existed) are grey."
  (let [status (fn [^js params] (.-value params))
        passed? #(let [v (status %)] (and (string? v) (str/includes? v "PASS")))
        warned? #(= "WARN" (status %))
        failed? #(= "FAIL" (status %))]
    {"qc-pass" passed?
     "qc-warn" warned?
     "qc-fail" failed?
     "qc-undetermined" #(not (or (passed? %) (warned? %) (failed? %)))}))

(def run-qc-metrics
  "Run-level QC metrics shown in the runs table, in column order.
  `:metric` is the name used in a run's :checked_metrics."
  [{:metric "ErrorRate"
    :header-name "Error Rate"
    :description "Sequencing Error Rate\nEstimated from PhiX alignment."
    :decimals 2
    :unit "%"}
   {:metric "PercentPf"
    :header-name "% Pass Filter"
    :description "Percentage of Clusters Passed Filter\nLow-quality clusters are filtered out and do not generate reads."
    :decimals 2
    :unit "%"}
   {:metric "PercentGtQ30"
    :header-name "% Q30"
    :description "Percentage of bases with Quality Score over 30\nQ30 is ~1/1000 chance of error."
    :decimals 2
    :unit "%"}
   {:metric "PercentAligned"
    :header-name "% PhiX Aligned"
    :description "Percentage of reads aligned to PhiX\nPhiX is included as internal control on most runs."
    :decimals 2
    :unit "%"}
   {:metric "YieldTotal"
    :header-name "Yield (GBases)"
    :description "Total Run Yield, in Gigabases\nThe sum of sequence data across all samples."
    :decimals 2
    :unit " Gb"}
   {:metric "SumSampleFastqFileSizesMb"
    :header-name "Fastq Data (MB)"
    :description "Total Sample Fastq data, in Megabytes\nThe sum of sequence data across all samples."
    :decimals 0
    :unit " MB"}])

(defn threshold-text
  "Describe a checked metric's threshold, e.g. \"above 70%\". nil if the
  metric has no threshold."
  [{:keys [threshold pass_above_or_below]} unit]
  (when (some? threshold)
    (str (when pass_above_or_below (str pass_above_or_below " ")) threshold unit)))

(defn qc-metric-column-def
  "Runs table column for one of `run-qc-metrics`. The cell is highlighted
  if the metric failed QC, and its tooltip shows the threshold applied to
  that run. `current` is the most recent run's check of this metric, for
  the header tooltip."
  [{:keys [metric header-name description decimals unit]} current]
  (let [metric-field (fn [^js params field]
                       (gobj/getValueByKeys params "data" "qc_metrics" metric field))]
    {:field (str "qc_metrics." metric ".value")
     :headerName header-name
     :headerTooltip (str description
                         (when-let [t (threshold-text current unit)]
                           (str "\nCurrent threshold: " t)))
     :width 120
     :type "numericColumn"
     :filter "agNumberColumnFilter"
     :valueFormatter (fixed decimals)
     :tooltipValueGetter (fn [^js params]
                           (when-let [t (threshold-text {:threshold (metric-field params "threshold")
                                                         :pass_above_or_below (metric-field params "pass_above_or_below")}
                                                        unit)]
                             (str "Applied threshold: " t)))
     :cellClassRules {"qc-fail" #(= "FAIL" (metric-field % "pass_fail"))}}))

(defn sequencing-runs-table-column-defs
  "`current-checks` maps each metric name to the most recent run's check
  of it."
  [current-checks]
  (into [{:field "run_id"
          :headerName "Run ID"
          :width 290
          :filter "agTextColumnFilter"
          :cellRenderer (id-cell-renderer :copy-button? true)
          :comparator run-id/compare-run-ids
          :sort "desc"}
         {:field "run_qc_check.overall_qc_pass_fail"
          :headerName "QC Status"
          :headerTooltip "Overall Run QC Status"
          :width 110
          :filter "agTextColumnFilter"
          :cellClassRules qc-status-class-rules
          :tooltipValueGetter (fn [^js params]
                                (when (nil? (.-value params))
                                  "No run QC check was recorded for this run"))}
         (link-column "multiqc_link" "MultiQC" "MultiQC")]
        (map #(qc-metric-column-def % (get current-checks (:metric %))))
        run-qc-metrics))

(defn sequencing-runs-table
  "Sequencing runs table. One run may be selected at a time.
  Also takes :loading?, :no-rows-message and :on-first-data-rendered
  (see `table`).

  Columns keep their own widths rather than being fitted to the panel:
  the run ID, status and MultiQC columns fill the panel's initial width,
  and widening the panel reveals the metric columns."
  [{:keys [row-data current-checks on-selection-changed] :as props}]
  [table (assoc props
                :size-to-fit? false
                :export-file-name #(str (today-iso-date) "_illumina_sequencing_runs_routine_qc.csv"))
   {:columnDefs (sequencing-runs-table-column-defs current-checks)
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -run_id))
    :rowSelection {:mode "singleRow" :checkboxes true}
    :tooltipShowDelay 10
    :tooltipHideDelay 50
    :onSelectionChanged on-selection-changed}])

;; Library QC table

(def library-qc-column-defs
  [{:field "library_id"
    :headerName "Library ID"
    :minWidth 150
    :maxWidth 220
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer)
    :pinned "left"}
   {:field "project_id"
    :headerName "Project ID"
    :maxWidth 200
    :filter "agTextColumnFilter"}
   {:field "inferred_species_name"
    :headerName "Inferred Species"
    :tooltipField "inferred_species_name"
    :maxWidth 220
    :filter "agTextColumnFilter"}
   {:field "inferred_species_percent"
    :headerName "Species Reads (%)"
    :maxWidth 160
    :type "numericColumn"
    :filter "agNumberColumnFilter"
    :valueFormatter (fixed 2)}
   {:field "inferred_species_genome_size_mb"
    :headerName "Genome Size (Mb)"
    :maxWidth 140
    :type "numericColumn"
    :filter "agNumberColumnFilter"
    :valueFormatter (fixed 1)}
   {:field "total_megabases"
    :headerName "Total Bases (Mb)"
    :maxWidth 140
    :type "numericColumn"
    :filter "agNumberColumnFilter"
    :valueFormatter (fixed 3)}
   {:field "percent_bases_above_q30"
    :headerName "Bases Above Q30 (%)"
    :maxWidth 160
    :type "numericColumn"
    :filter "agNumberColumnFilter"
    :valueFormatter (fixed 2)}
   {:field "inferred_species_estimated_depth"
    :headerName "Est. Depth Coverage"
    :maxWidth 172
    :type "numericColumn"
    :filter "agNumberColumnFilter"
    :valueFormatter (fixed 2)}
   (link-column "fastqc_r1_link" "FastQC R1" "R1")
   (link-column "fastqc_r2_link" "FastQC R2" "R2")])

(defn library-qc-table
  "Library QC for the selected run. Also takes :loading? and
  :no-rows-message (see `table`)."
  [{:keys [row-data run-id] :as props}]
  [table (assoc props :export-file-name #(str run-id "_library_qc.csv"))
   {:columnDefs library-qc-column-defs
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -library_id))}])

;; Species abundance table

(defn- abundance-columns
  "Column group for the `n`th most abundant species."
  [n header-name]
  {:headerName header-name
   :children [{:field (str "abundance_" n "_name")
               :headerName "Species Name"
               :tooltipField (str "abundance_" n "_name")
               :maxWidth 180
               :filter "agTextColumnFilter"}
              {:field (str "abundance_" n "_percent_total_reads")
               :headerName "Abundance (%)"
               :maxWidth 120
               :type "numericColumn"
               :filter "agNumberColumnFilter"
               :valueFormatter (fixed 2)}]})

(def species-abundance-column-defs
  [{:field "library_id"
    :headerName "Library ID"
    :minWidth 150
    :maxWidth 220
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer)
    :pinned "left"}
   (link-column "bracken_link" "Bracken" "Bracken")
   {:field "project_id"
    :headerName "Project ID"
    :maxWidth 200
    :filter "agTextColumnFilter"}
   (abundance-columns 1 "Most Abundant Species")
   (abundance-columns 2 "2nd Most Abundant Species")
   (abundance-columns 3 "3rd Most Abundant Species")
   (abundance-columns 4 "4th Most Abundant Species")
   (abundance-columns 5 "5th Most Abundant Species")])

(defn species-abundance-table
  "Species abundances for the selected run. Also takes :loading? and
  :no-rows-message (see `table`)."
  [{:keys [row-data run-id] :as props}]
  [table (assoc props :export-file-name #(str run-id "_species_abundance.csv"))
   {:columnDefs species-abundance-column-defs
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -library_id))}])
