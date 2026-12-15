(ns routine-sequence-qc.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [routine-sequence-qc.components :as c]
            [routine-sequence-qc.core :as core]
            [routine-sequence-qc.loaders :as loaders]))

(def error-rate-check
  {:metric "ErrorRate" :value 0.5 :threshold 2.0 :pass_above_or_below "below" :pass_fail "PASS"})

(deftest index-qc-metrics-test
  (testing "checked metrics are keyed by metric name"
    (is (= {"ErrorRate" error-rate-check}
           (:qc_metrics (core/index-qc-metrics {:run_id "R1" :run_qc_check {:checked_metrics [error-rate-check]}})))))
  (testing "runs without a QC check get an empty map"
    (is (= {} (:qc_metrics (core/index-qc-metrics {:run_id "R1" :run_qc_check {:checked_metrics [] :overall_qc_pass_fail nil}}))))
    (is (= {} (:qc_metrics (core/index-qc-metrics {:run_id "R1"}))))))

(deftest current-checks-test
  (let [old {:run_id "210611_M00999_0604_000000000-AAAAA"
             :run_qc_check {:checked_metrics [(assoc error-rate-check :threshold 3.0)
                                              {:metric "YieldTotal" :threshold 1.0}]}}
        ;; i100 IDs start with an 8-digit date; this one is the newest run.
        new {:run_id "20250101_SH00999_0001_ASC0000000-SC1"
             :run_qc_check {:checked_metrics [error-rate-check]}}
        unchecked {:run_id "251201_M00999_0700_000000000-BBBBB"
                   :run_qc_check {:checked_metrics []}}]
    (testing "each metric's check comes from the newest run that has one"
      (is (= {"ErrorRate" error-rate-check
              "YieldTotal" {:metric "YieldTotal" :threshold 1.0}}
             (core/current-checks [new old unchecked]))))))

(deftest row-data-test
  (let [db-state {:selected-run-id "R1"
                  :library-qc {"R1" [{:library_id "L1" :total_bases 2500000}
                                     {:library_id "L2"}]}
                  :species-abundance {"R1" [{:library_id "L1"
                                             :abundance_1_name "Escherichia coli"
                                             :abundance_1_fraction_total_reads 0.9}]}}]
    (testing "library QC values stay numbers; missing values stay missing"
      (let [[l1 l2] (core/library-qc-row-data db-state)]
        (is (= 2.5 (:total_megabases l1)))
        (is (nil? (:total_megabases l2)))
        (is (= "data/fastqc/R1/L1_R1_fastqc.html" (:fastqc_r1_link l1)))))
    (testing "abundances are converted to percentages"
      (let [[l1] (core/species-abundance-row-data db-state)]
        (is (= 90 (:abundance_1_percent_total_reads l1)))
        (is (nil? (:abundance_2_percent_total_reads l1)))
        (is (= "data/bracken-species-abundances/R1/L1_bracken_species_abundances.tsv" (:bracken_link l1)))))
    (testing "no run selected means no rows"
      (is (empty? (core/library-qc-row-data (dissoc db-state :selected-run-id)))))))

(deftest messages-test
  (is (= "Select a run to see library QC" (core/qc-no-rows-message {} "library QC")))
  (is (= "No library QC for this run" (core/qc-no-rows-message {:selected-run-id "R1"} "library QC")))
  (is (= "No sequencing runs" (core/runs-no-rows-message {})))
  (is (re-find #"couldn't be loaded"
               (core/runs-no-rows-message {:requests {loaders/runs-url {:status :error}}}))))

(deftest loaders-validation-test
  (is (loaders/sequencing-runs? [{:run_id "R1"}]))
  (is (not (loaders/sequencing-runs? "<!DOCTYPE html>")))
  (is (not (loaders/sequencing-runs? [{:other 1}])))
  (is (loaders/records? []))
  (is (not (loaders/records? {:a 1}))))

(deftest threshold-text-test
  (is (= "below 2%" (c/threshold-text {:threshold 2 :pass_above_or_below "below"} "%")))
  (is (= "1 Gb" (c/threshold-text {:threshold 1} " Gb")))
  (is (nil? (c/threshold-text {} "%"))))

(deftest qc-status-class-rules-test
  (let [classes (fn [value]
                  (set (for [[class pred] c/qc-status-class-rules
                             :when (pred #js {:value value})]
                         class)))]
    (is (= #{"qc-pass"} (classes "PASS")))
    (is (= #{"qc-pass"} (classes "PASS_WITH_WARNINGS")))
    (is (= #{"qc-warn"} (classes "WARN")))
    (is (= #{"qc-fail"} (classes "FAIL")))
    (is (= #{"qc-undetermined"} (classes nil)))))
