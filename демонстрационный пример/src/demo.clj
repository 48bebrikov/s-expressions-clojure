(ns demo
    (:require [tree-data.core :as tree]
      [tree-data.query :as query]
      [tree-data.schema :as schema]
      [tree-data.html-transform :as html]))

(def source-file "data/zoo.smc")
(def updated-file "data/zoo-updated.smc")
(def html-file "data/zoo.html")

;; Схема для проверки zoo.smc
(def zoo-schema
  (schema/create-schema
    {:root "zoo"
     :elements
     {"zoo" {:attributes {"id" {:type :non-empty-string :required true}
                          "name" {:type :non-empty-string :required true}}
             :children [:sequence "name" "description" "mammals" "birds" "reptiles"]}
      "name" {:value :non-empty-string}
      "description" {:value :non-empty-string}
      "mammals" {:attributes {"id" {:type :non-empty-string :required true}
                              "title" {:type :non-empty-string :required true}}
                 :children [:sequence {:element "animal" :min 1 :max :unbounded}]}
      "birds" {:attributes {"id" {:type :non-empty-string :required true}
                            "title" {:type :non-empty-string :required true}}
               :children [:sequence {:element "animal" :min 1 :max :unbounded}]}
      "reptiles" {:attributes {"id" {:type :non-empty-string :required true}
                               "title" {:type :non-empty-string :required true}}
                  :children [:sequence {:element "animal" :min 1 :max :unbounded}]}
      "animal" {:attributes {"id" {:type :non-empty-string :required true}
                             "scientific-name" {:type :non-empty-string :required true}}
                :children [:all "name" "description" "characteristics" "subspecies"]}
      "characteristics" {:children [:all "diet" "habitat" "weight" "lifespan" "conservation-status"]}
      "diet" {:value :non-empty-string}
      "habitat" {:value :non-empty-string}
      "weight" {:value :non-empty-string}
      "lifespan" {:value :non-empty-string}
      "conservation-status" {:value :non-empty-string}
      "subspecies" {:children [:sequence {:element "subspecies-item" :min 1 :max :unbounded}]}
      "subspecies-item" {:attributes {"id" {:type :non-empty-string :required true}}
                         :children [:all "name" "range"]}
      "range" {:value :non-empty-string}}}))

;; Правила преобразования в HTML
(def zoo-html-template
  (html/create-template
    [{:match "/zoo" :tag "main"
      :attributes {:copy false :set {"class" "zoo-catalog"}}}
     {:match "/zoo/name" :tag "h1" :attributes {:copy false}}
     {:match "//mammals" :tag "section"
      :attributes {:rename {"title" "aria-label"} :set {"class" "animal-group mammals"}}}
     {:match "//birds" :tag "section"
      :attributes {:rename {"title" "aria-label"} :set {"class" "animal-group birds"}}}
     {:match "//reptiles" :tag "section"
      :attributes {:rename {"title" "aria-label"} :set {"class" "animal-group reptiles"}}}
     {:match "//animal" :tag "article"
      :attributes {:rename {"scientific-name" "data-scientific-name"}
                   :set {"class" "animal"}}}
     {:match "//animal/name" :tag "h2" :attributes {:copy false}}
     {:match "//subspecies-item" :tag "li" :attributes {:rename {"id" "data-id"}}}
     {:match "//subspecies-item/name" :tag "strong" :attributes {:copy false}}
     {:match "//description" :tag "p" :attributes {:copy false}}
     {:match "//characteristics" :tag "div"
      :attributes {:copy false :set {"class" "characteristics"}}}
     {:match "//diet" :tag "div" :attributes {:set {"class" "diet"}}}
     {:match "//habitat" :tag "div" :attributes {:set {"class" "habitat"}}}
     {:match "//weight" :tag "div" :attributes {:set {"class" "weight"}}}
     {:match "//lifespan" :tag "div" :attributes {:set {"class" "lifespan"}}}
     {:match "//conservation-status" :tag "div"
      :attributes {:set {"class" "conservation-status"}}}
     {:match "//subspecies" :tag "ul" :attributes {:copy false}}
     {:match "//range" :tag "span" :attributes {:copy false :set {"style" "margin-left: 8px;"}}}]))

(defn check! [label result]
      (println (if result "[OK]" "[FAIL]") label)
      (when-not result
                (throw (ex-info (str "Проверка не пройдена: " label) {}))))

(defn -main [& _]
      ;; Загрузка существующего документа
      (let [doc (tree/load-tree source-file)
            root (:root doc)
            tiger-path ["mammals" ["animal" 1]]
            tiger-description-path (conj tiger-path "description")]

           (println "\nМодуль CORE")
           (check! "корневой узел корректен" (tree/node? root))
           (check! "корень называется zoo" (= "zoo" (tree/node-name root)))
           (check! "в дереве найдены узлы" (pos? (count (tree/traverse-tree doc))))
           (check! "поиск находит тигра" (some? (tree/find-node doc tiger-path)))
           (let [sample (tree/create-node "test" {"kind" "demo"} ["value"])]
                (check! "создание узла и геттеры"
                        (and (tree/node? sample)
                             (= "test" (tree/node-name sample))
                             (= {"kind" "demo"} (tree/node-attributes sample))
                             (= ["value"] (tree/node-content sample)))))

           ;; Добавление и удаление
           (let [with-test (tree/add-child doc [] (tree/create-node "temporary" {} []))
                 without-test (tree/remove-node with-test ["temporary"])]
                (check! "добавление и удаление дочернего узла"
                        (and (some? (tree/find-node with-test ["temporary"]))
                             (nil? (tree/find-node without-test ["temporary"])))) )

           ;; Изменение дерева
           (let [edited (-> doc
                            (tree/update-content tiger-description-path
                                                 ["A large predatory cat. Description verified."])
                            (tree/update-attributes []
                                                    (assoc (tree/node-attributes root)
                                                           "name" "World Zoo - Verified")))]
                (println "\nМодуль QUERY")
                (let [animal-query (query/parse-query "/zoo//animal")
                      animals (query/select-nodes edited animal-query)
                      tigers (query/select-nodes edited "//animal[@id='tiger']")
                      queried (query/update-nodes
                                edited "//description"
                                #(update % 2 (fn [content]
                                                 (mapv (fn [value]
                                                           (if (string? value) (str value " (checked)") value))
                                                       content))))]
                     (check! "парсинг и выборка животных" (= 8 (count animals)))
                     (check! "поиск по атрибуту //animal[@id='tiger']" (= 1 (count tigers)))
                     (check! "массовое обновление description"
                             (every? #(re-find #"\(checked\)" (first (tree/node-content %)))
                                     (query/select-nodes queried "//description")))

                     (println "\nМодуль SCHEMA")
                     (let [validation (schema/validate queried zoo-schema)
                           broken-doc (-> queried
                                          (tree/update-attributes [] {"name" "World Zoo - Broken"})
                                          (tree/remove-node (conj tiger-path "name")))
                           invalid-validation (schema/validate broken-doc zoo-schema)]
                          (check! "документ соответствует схеме" (:valid? validation))
                          (when-not (:valid? validation)
                                    (println (schema/format-errors validation)))
                          (check! "некорректный документ отклоняется схемой"
                                  (not (:valid? invalid-validation)))
                          (println "Пример отчёта об ошибках валидации:")
                          (println (schema/format-errors invalid-validation))

                          (println "\nМодуль HTML-TRANSFORM и сохранение")
                          (tree/save-tree queried updated-file)
                          (check! "изменённый документ сохранён" (.exists (java.io.File. updated-file)))
                          (let [reloaded (tree/load-tree updated-file)
                                html-path (html/transform-to-html reloaded zoo-html-template html-file)]
                               (check! "HTML-файл создан" (.exists (java.io.File. html-file)))
                               (println "SMC:" updated-file)
                               (println "HTML:" html-path)
                               (println "\nВсе проверки завершены")))))))
