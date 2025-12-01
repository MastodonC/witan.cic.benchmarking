(ns benchmarking.template
  #:nextjournal.clerk{:visibility           {:code :hide, :result :hide}
                      :page-size            nil
                      :auto-expand-results? true
                      :budget               nil}
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.tools.build.api :as build]
   [fastmath.core :as m]
   [nextjournal.clerk :as clerk]
   [nextjournal.clerk-slideshow :as slideshow]
   [tablecloth.api :as tc]
   [tech.v3.dataset.reductions :as dsr]
   [tech.v3.datatype.functional :as dfn]
   [witan.cic.benchmarking.regional-neighbours :as rn]
   [witan.cic.benchmarking.statistical-neighbours :as sn]
   [witan.population.england :as pop])
  (:import
   (java.time LocalDateTime)
   (java.time.format DateTimeFormatter)))

(def la-name "Cumberland")
(def statistical-neighbours-pred (sn/neighbours-name-pred la-name))

(def out-dir "doc/")

(def background-population-by-age
  (pop/->dataset
   {:ctyuanm-f (into #{la-name} statistical-neighbours-pred)
    :min-age   0
    :max-age   18
    :min-year  2011
    :max-year  2025}))

(def mc-logo-url "https://www.mastodonc.com/wp-content/themes/MastodonC-2018/dist/images/logo_mastodonc.png")

(defn mc-logo []
  (clerk/html
   {::clerk/width :full}
   [:div.fixed.bottom-0.right-12 [:a {:href "https://www.mastodonc.com/"} [:img {:src mc-logo-url}]]]))

(defn watermark []
  (clerk/html
   {::clerk/width :full}
   [:div.fixed.bottom-0.left-12 [:p.font-sans.italic la-name]]))

(def background-population-total
  (-> background-population-by-age
      (tc/group-by [:ctyua23cd :ctyua23nm :year])
      (tc/aggregate {:population #(dfn/sum (:population %))})))

(defn output-ns [ns]
  (let [ns-str (str ns)
        pathified-namepace (str/replace ns-str #"\.|-" {"." "/" "-" "_"})
        in-path (str "notebooks/" pathified-namepace ".clj")
        out-path (str out-dir
                      "cic-"
                      (-> la-name
                          (str/replace #"\.|-| |,"
                                       {"." "/"
                                        "-" "_"
                                        "," "_"
                                        " " "_"})
                          (str ".html")))
        index-out (str out-dir "index.html")]
    (clerk/build! {:paths    [in-path]
                   :ssr true
                   :bundle   true
                   :out-path out-dir})
    [(.renameTo (io/file index-out) (io/file out-path)) index-out out-path]))

(comment
;;; Output NS
  (output-ns *ns*)

  )

(clerk/add-viewers! [slideshow/viewer])


(defn neighbour-comparison-boxplot
  [{:keys [neighbour-data la-name title y-field y-title x-field x-title max-y]
    :or {x-field :calendar-year
         x-title "Year"}}]
  (let [la-plans (-> neighbour-data
                     (tc/select-rows #(#{la-name} (:la_name %))))
        box-data
        (transduce
         identity
         (fn
           ([] {})
           ([acc]
            (into []
                  (map (fn [[k v]]
                         {:x k
                          :y (:y v)
                          :text (:text v)
                          :name k
                          :marker {:color "orange"}
                          :boxpoints "all"
                          :pointpos -1.8
                          :jitter 0.3
                          :type "box"}))
                  acc))
           ([acc x]
            (-> acc
                (update-in [(x-field x) :y] conj (y-field x))
                (update-in [(x-field x) :text] conj (:la_name x)))))
         (-> neighbour-data
             (tc/drop-rows #(#{la-name} (:la_name %)))
             (tc/rows :as-maps)))]
    {:data (conj
            box-data
            {:x (into [] (la-plans x-field))
             :y (into [] (la-plans y-field))
             :text (into [] (la-plans :la_name))
             :name la-name
             :marker {:color "blue" :size 14 :symbol "star-diamond"}
             :mode "markers"
             :type "scatter"})
     :layout {:title {:text title}
              :scattermode "group"
              :scattergap 0.7
              :xaxis {:dtick 1 :title x-title}
              :yaxis {:rangemode "tozero" :title y-title :range (when max-y [0 max-y])}
              :height 600
              :width 1400
              :showlegend false}
     :config {:displayModeBar false
              :displayLogo false}}))

(def cla-number-and-rate
  (-> "data/children-looked-after-in-england-including-adoptions_2024/data/cla_number_and_rate_per_10k_children.csv"
      io/resource
      io/file
      (tc/dataset {:key-fn keyword
                   :parser-fn {:time_period [:int32 :relaxed?]
                               :number [:int32 :relaxed?]}})))

(def children-looked-after
  (-> cla-number-and-rate
      (tc/select-rows #(= "Children looked after at 31 March each year" (:population_count %)))))

(def children-ceasing
  (-> cla-number-and-rate
      (tc/select-rows #(= "Children ceasing to be looked after each year" (:population_count %)))))

(def children-starting
  (-> cla-number-and-rate
      (tc/select-rows #(= "Children starting to be looked after each year" (:population_count %)))))

^::clerk/no-cache
(def build-string
  (format "Built from commit %s on %s"
          (build/git-process {:git-args "rev-parse --short HEAD"})
          (DateTimeFormatter/.format DateTimeFormatter/ISO_LOCAL_DATE (LocalDateTime/now))))

(
;;; Deck
 )
{::clerk/visibility {:result :show}}

(clerk/row
 {::clerk/width :full}
 (clerk/html
;;; Title Page
  {::clerk/width :full}
  [:div.max-w-screen-2xl.font-sans
   [:h1.text-6xl.font-extrabold.mb-12
    (format "Benchmarking results for %s" la-name)]
   [:p.text-4xl.font-bold.italic "Presented by Mastodon C"]
   [:p build-string]
   [:p.text-3xl.mt-12 "Use ⬅️➡️ keys to navigate and ESC to see an overview."]]))

;; ---
;;; ## Statistical Nearest Neighbours
(clerk/row
 {::clerk/width :full}
 (clerk/table
  (-> (sn/neighbours la-name)
      (tc/select-columns [:sn :sn_name :sn_prox])
      (tc/rename-columns {:sn_name "Neighbour Name"
                          :sn "Neighbour Rank"
                          :sn_prox "Statistical Proximity"}))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Looked After vs Statistical Neighbours
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-looked-after
                        (tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-looked-after
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Looked After"})))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Looked After vs National
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-looked-after
                        #_(tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-looked-after
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Looked After"})))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Starting to be Looked After vs Statistical Neighbours
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-starting
                        (tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-starting
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Starting"})))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Starting to be Looked After vs National
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-starting
                        #_(tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-starting
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Starting"})))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Ceasing to be Looked After vs Statistical Neighbours
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-ceasing
                        (tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-ceasing
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Ceasing"})))))

(watermark)
(mc-logo)

;; ---
;;; ## Children Ceasing to be Looked After vs National
(clerk/row
 {::clerk/width :full}
 (clerk/plotly
  (neighbour-comparison-boxplot
   {:neighbour-data (-> children-ceasing
                        #_(tc/select-rows #((conj statistical-neighbours-pred la-name) (:la_name %))))
    :la-name la-name
    :title "Statistical Neighbours Children Looked After"
    :x-field :time_period
    :x-title "Year"
    :y-field :rate_per_10000
    :y-title "Children per 10k"}))
 (clerk/col
  (clerk/md "### Number of Children")
  (clerk/table
   (-> children-ceasing
       (tc/select-rows #(= la-name (:la_name %)))
       (tc/select-columns [:time_period :number])
       (tc/order-by [:time_period])
       (tc/rename-columns {:time_period "Year" :number "Children Ceasing"})))))

(watermark)
(mc-logo)
