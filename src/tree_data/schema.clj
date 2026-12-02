(ns tree-data.schema
  "Представление схем и валидация документов SMC."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [tree-data.core :as tree])
  (:import (java.util.regex Pattern PatternSyntaxException)))

(defrecord Schema [root types elements raw])

(def ^:private int-string-pattern #"^[+-]?\d+$")
(def ^:private number-string-pattern #"^[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?$")

(def ^:private builtin-type-names
  #{:any :primitive :string :non-empty-string
    :int :integer :float :number :boolean
    :nil :object :array})

(def ^:private composite-type-tags
  #{:enum :regex :or})

;; Вспомогательные функции нормализации и компиляции схемы
(defn- sanitize-for-edn
  "Заменяет скомпилированные Pattern на строковые шаблоны для сохранения в EDN."
  [value]
  (cond
    (instance? Pattern value) (.pattern ^Pattern value)
    (map? value)    (into {} (map (fn [[k v]] [(sanitize-for-edn k) (sanitize-for-edn v)])) value)
    (vector? value) (mapv sanitize-for-edn value)
    (set? value)    (into #{} (map sanitize-for-edn) value)
    :else           value))

(defn- compile-regex
  [pattern context]
  (cond
    (instance? Pattern pattern) pattern
    (string? pattern)
    (try
      (Pattern/compile pattern)
      (catch PatternSyntaxException e
        (throw (ex-info "Некорректное регулярное выражение в схеме."
                        (assoc context :pattern pattern)
                        e))))
    :else
    (throw (ex-info "Шаблон регулярного выражения должен быть строкой или Pattern."
                    (assoc context :pattern pattern)))))

(defn- ensure-allowed-keys!
  [m allowed-keys message context]
  (when-not (every? allowed-keys (keys m))
    (throw (ex-info message context))))

(defn- ensure-boolean!
  [value field context]
  (when-not (boolean? value)
    (throw (ex-info (str "Параметр " field " должен быть boolean.")
                    (assoc context field value)))))

(defn- forbid-in-attr!
  [in-attr? type-label spec context]
  (when in-attr?
    (throw (ex-info (str "Тип " type-label " недопустим для строкового атрибута.")
                    (assoc context :type spec)))))

(defn- validate-non-neg-int!
  [value field context]
  (when-not (and (integer? value) (not (neg? value)))
    (throw (ex-info (str "Параметр " field " должен быть целым неотрицательным числом.")
                    (assoc context field value)))))

(defn- validate-bounds!
  ([min-val max-val context]
   (validate-bounds! min-val max-val :min :max context))
  ([min-val max-val min-key max-key context]
   (validate-non-neg-int! min-val min-key context)
   (when-not (or (= :unbounded max-val)
                 (and (integer? max-val) (not (neg? max-val))))
     (throw (ex-info (str "Параметр " max-key " должен быть целым неотрицательным числом или :unbounded.")
                     (assoc context max-key max-val))))
   (when (and (integer? max-val) (> min-val max-val))
     (throw (ex-info (str "Параметр " min-key " не может превышать " max-key ".")
                     (assoc context min-key min-val max-key max-val))))))

(declare compile-type compile-field-entry)

(defn- compile-enum
  [values in-attr? context]
  (when-not (and (or (vector? values) (seq? values) (set? values))
                 (seq values))
    (throw (ex-info "Перечисление :enum должно содержать хотя бы одно допустимое значение."
                    (assoc context :values values))))
  (let [items (vec values)]
    (when-not (every? tree/primitive? items)
      (throw (ex-info "Значения :enum должны быть примитивными типами SMC."
                      (assoc context :values items))))
    (when (and in-attr? (not (every? string? items)))
      (throw (ex-info "Значения :enum для атрибута должны быть строками."
                      (assoc context :values items))))
    {:kind :enum
     :values items
     :value-set (set items)}))

(defn- compile-string-facets
  [spec default-min-len context]
  (ensure-allowed-keys! spec #{:type :min-length :max-length :pattern}
                        "Неизвестные параметры строкового типа."
                        (assoc context :spec spec))
  (let [min-len (get spec :min-length default-min-len)
        max-len (:max-length spec)
        pattern (when (contains? spec :pattern)
                  (compile-regex (:pattern spec) context))]
    (when (some? min-len)
      (validate-non-neg-int! min-len :min-length context))
    (when (some? max-len)
      (validate-non-neg-int! max-len :max-length context))
    (when (and (some? min-len) (some? max-len) (> min-len max-len))
      (throw (ex-info "Параметр :min-length не может превышать :max-length."
                      (assoc context :min-length min-len :max-length max-len))))
    (cond-> {:kind :string}
      (some? min-len) (assoc :min-length min-len)
      (some? max-len) (assoc :max-length max-len)
      (some? pattern) (assoc :pattern pattern :pattern-str (.pattern ^Pattern pattern)))))

(defn- compile-numeric-facets
  [kind spec context]
  (ensure-allowed-keys! spec #{:type :min :max}
                        "Неизвестные параметры числового типа."
                        (assoc context :spec spec))
  (let [min-val (:min spec)
        max-val (:max spec)]
    (when (and (some? min-val) (not (number? min-val)))
      (throw (ex-info "Нижняя граница :min числового типа должна быть числом."
                      (assoc context :min min-val))))
    (when (and (some? max-val) (not (number? max-val)))
      (throw (ex-info "Верхняя граница :max числового типа должна быть числом."
                      (assoc context :max max-val))))
    (when (and (= :int kind)
               (or (and (some? min-val) (not (integer? min-val)))
                   (and (some? max-val) (not (integer? max-val)))))
      (throw (ex-info "Границы :min и :max для целочисленного типа должны быть целыми числами."
                      (assoc context :min min-val :max max-val))))
    (when (and (some? min-val) (some? max-val) (> min-val max-val))
      (throw (ex-info "Нижняя граница :min не может превышать верхнюю границу :max."
                      (assoc context :min min-val :max max-val))))
    (cond-> {:kind kind}
      (some? min-val) (assoc :min min-val)
      (some? max-val) (assoc :max max-val))))

(defn- compile-array-type
  [raw-types visiting spec context]
  (ensure-allowed-keys! spec #{:type :of :min-items :max-items}
                        "Неизвестные параметры типа :array."
                        (assoc context :spec spec))
  (let [min-items (get spec :min-items 0)
        max-items (get spec :max-items :unbounded)
        item-spec (get spec :of :any)]
    (validate-bounds! min-items max-items :min-items :max-items context)
    {:kind :array
     :of (compile-type raw-types visiting false item-spec context)
     :min-items min-items
     :max-items max-items}))

(defn- compile-object-type
  [raw-types visiting spec context]
  (ensure-allowed-keys! spec #{:type :fields :allow-extra-fields}
                        "Неизвестные параметры типа :object."
                        (assoc context :spec spec))
  (let [has-fields? (contains? spec :fields)
        raw-fields  (get spec :fields {})
        extra?      (get spec :allow-extra-fields (not has-fields?))]
    (when-not (and (map? raw-fields) (every? string? (keys raw-fields)))
      (throw (ex-info "Поле :fields типа :object должно быть отображением со строковыми ключами."
                      (assoc context :fields raw-fields))))
    (ensure-boolean! extra? :allow-extra-fields context)
    {:kind :object
     :fields (into {}
                   (map (fn [[fname fspec]]
                          [fname (compile-field-entry raw-types visiting false fspec false
                                                      (assoc context :field fname))]))
                   raw-fields)
     :allow-extra-fields extra?}))

(defn- compile-keyword-type
  [raw-types visiting in-attr? spec context]
  (case spec
    :any              {:kind :any}
    :primitive        {:kind :primitive}
    :string           {:kind :string}
    :non-empty-string {:kind :string :min-length 1}
    (:int :integer)   {:kind :int}
    :float            {:kind :float}
    :number           {:kind :number}
    :boolean          {:kind :boolean}

    :nil
    (do
      (forbid-in-attr! in-attr? :nil spec context)
      {:kind :nil})

    :object
    (do
      (forbid-in-attr! in-attr? :object spec context)
      {:kind :object :fields {} :allow-extra-fields true})

    :array
    (do
      (forbid-in-attr! in-attr? :array spec context)
      {:kind :array :of {:kind :any} :min-items 0 :max-items :unbounded})

    (do
      (when (contains? visiting spec)
        (throw (ex-info "Обнаружено циклическое определение пользовательского типа."
                        (assoc context :type spec :cycle (conj (vec visiting) spec)))))
      (when-not (contains? raw-types spec)
        (throw (ex-info (str "Неизвестный тип данных: " spec ".")
                        (assoc context :type spec))))
      (compile-type raw-types (conj visiting spec) in-attr?
                    (get raw-types spec) (assoc context :custom-type spec)))))

(defn- compile-vector-type
  [raw-types visiting in-attr? spec context]
  (case (first spec)
    :enum
    (compile-enum (subvec spec 1) in-attr? context)

    :regex
    (do
      (when-not (= 2 (count spec))
        (throw (ex-info "Описание [:regex шаблон] должно содержать ровно один шаблон."
                        (assoc context :type spec))))
      (let [p (compile-regex (second spec) context)]
        {:kind :string :pattern p :pattern-str (.pattern ^Pattern p)}))

    :or
    (let [branches (subvec spec 1)]
      (when (empty? branches)
        (throw (ex-info "Объединение типов [:or ...] должно содержать хотя бы один тип."
                        (assoc context :type spec))))
      {:kind :or
       :branches (mapv #(compile-type raw-types visiting in-attr? % context) branches)})

    :array
    (do
      (forbid-in-attr! in-attr? :array spec context)
      (when-not (= 2 (count spec))
        (throw (ex-info "Описание [:array тип] должно содержать ровно один тип элементов."
                        (assoc context :type spec))))
      {:kind :array
       :of (compile-type raw-types visiting false (second spec) context)
       :min-items 0
       :max-items :unbounded})

    (throw (ex-info "Некорректное векторное описание типа."
                    (assoc context :type spec)))))

(defn- compile-map-type
  [raw-types visiting in-attr? spec context]
  (when-not (contains? spec :type)
    (throw (ex-info "Отображение описания типа должно содержать ключ :type."
                    (assoc context :type spec))))
  (let [t (:type spec)]
    (cond
      (= :string t)           (compile-string-facets spec nil context)
      (= :non-empty-string t) (compile-string-facets spec 1 context)
      (#{:int :integer} t)    (compile-numeric-facets :int spec context)
      (= :float t)            (compile-numeric-facets :float spec context)
      (= :number t)           (compile-numeric-facets :number spec context)

      (= :enum t)
      (do
        (ensure-allowed-keys! spec #{:type :values}
                              "Неизвестные параметры типа :enum."
                              (assoc context :spec spec))
        (compile-enum (:values spec) in-attr? context))

      (= :regex t)
      (do
        (when-not (and (every? #{:type :pattern} (keys spec))
                       (contains? spec :pattern))
          (throw (ex-info "Тип :regex должен содержать параметр :pattern без лишних ключей."
                          (assoc context :spec spec))))
        (let [p (compile-regex (:pattern spec) context)]
          {:kind :string :pattern p :pattern-str (.pattern ^Pattern p)}))

      (= :or t)
      (do
        (when-not (and (every? #{:type :types} (keys spec))
                       (vector? (:types spec))
                       (seq (:types spec)))
          (throw (ex-info "Тип :or должен содержать непустой вектор :types."
                          (assoc context :spec spec))))
        {:kind :or
         :branches (mapv #(compile-type raw-types visiting in-attr? % context) (:types spec))})

      (= :array t)
      (do
        (forbid-in-attr! in-attr? :array spec context)
        (compile-array-type raw-types visiting spec context))

      (= :object t)
      (do
        (forbid-in-attr! in-attr? :object spec context)
        (compile-object-type raw-types visiting spec context))

      (= #{:type} (set (keys spec)))
      (compile-type raw-types visiting in-attr? t context)

      :else
      (throw (ex-info "Некорректное описание типа."
                      (assoc context :type spec))))))

(defn- compile-type
  "Проверяет и компилирует описание типа значения или атрибута."
  [raw-types visiting in-attr? spec context]
  (cond
    (keyword? spec) (compile-keyword-type raw-types visiting in-attr? spec context)
    (vector? spec)  (compile-vector-type raw-types visiting in-attr? spec context)
    (map? spec)     (compile-map-type raw-types visiting in-attr? spec context)
    :else
    (throw (ex-info "Описание типа должно быть ключевым словом, вектором или отображением."
                    (assoc context :type spec)))))

(defn- compile-field-entry
  "Компилирует описание атрибута, поля объекта или одиночного :value с флагом :required."
  [raw-types visiting in-attr? spec default-required? context]
  (cond
    (or (keyword? spec) (vector? spec))
    {:required default-required?
     :type (compile-type raw-types visiting in-attr? spec context)}

    (map? spec)
    (let [req       (get spec :required default-required?)
          rest-spec (dissoc spec :required)]
      (ensure-boolean! req :required context)
      {:required req
       :type (cond
               (empty? rest-spec)
               (compile-type raw-types visiting in-attr? (if in-attr? :string :any) context)

               (and (= #{:type} (set (keys rest-spec)))
                    (or (keyword? (:type rest-spec))
                        (vector? (:type rest-spec))
                        (map? (:type rest-spec))))
               (compile-type raw-types visiting in-attr? (:type rest-spec) context)

               :else
               (compile-type raw-types visiting in-attr? rest-spec context))})

    :else
    (throw (ex-info "Некорректная спецификация поля или атрибута."
                    (assoc context :spec spec)))))

(def ^:private numeric-type-names
  #{:int :integer :float :number})

(defn- values-items-wrapper?
  "Определяет обёртку списка значений {:type ... :min-items ... :max-items ...} для :values."
  [vs]
  (and (map? vs)
       (every? #{:type :min-items :max-items} (keys vs))
       (or (contains? vs :min-items)
           (contains? vs :max-items))))

(defn- values-list-wrapper?
  "Определяет обёртку списка значений {:type ... :min ... :max ...} для :values.
   Для встроенных числовых типов (:int, :integer, :float, :number) ключи :min и :max
   относятся к числовым ограничениям типа, если только :max не равен :unbounded."
  [vs]
  (and (map? vs)
       (every? #{:type :min :max} (keys vs))
       (or (contains? vs :min)
           (contains? vs :max)
           (not (contains? vs :type)))
       (or (not (contains? numeric-type-names (:type vs)))
           (= :unbounded (:max vs)))))

(defn- compile-values-spec
  [raw-types elem-spec context]
  (let [has-value?  (contains? elem-spec :value)
        has-values? (contains? elem-spec :values)
        mixed?      (get elem-spec :mixed false)]
    (ensure-boolean! mixed? :mixed context)
    (when (and has-value? has-values?)
      (throw (ex-info "Нельзя одновременно указывать :value и :values в описании элемента."
                      context)))
    (when (and mixed? has-value?)
      (throw (ex-info "Нельзя одновременно указывать :mixed true и :value."
                      context)))
    (cond
      has-value?
      (let [{:keys [required type]}
            (compile-field-entry raw-types #{} false (:value elem-spec) true
                                 (assoc context :part :value))]
        {:mode :list
         :type type
         :min (if required 1 0)
         :max 1})

      has-values?
      (let [vs   (:values elem-spec)
            vctx (assoc context :part :values)]
        (cond
          (and (vector? vs) (= :tuple (first vs)))
          {:mode :tuple
           :types (mapv #(compile-type raw-types #{} false % vctx) (subvec vs 1))}

          (values-items-wrapper? vs)
          (let [min-v  (get vs :min-items 0)
                max-v  (get vs :max-items :unbounded)
                t-spec (get vs :type :any)]
            (validate-bounds! min-v max-v :min-items :max-items vctx)
            {:mode :list
             :type (compile-type raw-types #{} false t-spec vctx)
             :min min-v
             :max max-v})

          (values-list-wrapper? vs)
          (let [min-v  (get vs :min 0)
                max-v  (get vs :max :unbounded)
                t-spec (get vs :type :any)]
            (validate-bounds! min-v max-v vctx)
            {:mode :list
             :type (compile-type raw-types #{} false t-spec vctx)
             :min min-v
             :max max-v})

          :else
          {:mode :list
           :type (compile-type raw-types #{} false vs vctx)
           :min 0
           :max :unbounded}))

      mixed?
      {:mode :list
       :type {:kind :string}
       :min 0
       :max :unbounded}

      :else
      {:mode :none})))

(declare compile-element-spec)

(defn- parse-group-args
  "Отделяет необязательную карту параметров {:min :max} группы от её элементов."
  [form group-tag context]
  (let [tail (subvec form 1)
        has-opts? (and (seq tail)
                       (map? (first tail))
                       (not (contains? (first tail) :element)))
        opts (if has-opts? (first tail) {})
        items (if has-opts? (subvec tail 1) tail)]
    (ensure-allowed-keys! opts #{:min :max}
                          (str "Неизвестные параметры группы " group-tag ".")
                          (assoc context :options opts))
    (when (empty? items)
      (throw (ex-info (str "Группа " group-tag " должна содержать хотя бы один элемент.")
                      (assoc context :children form))))
    (let [min-v (get opts :min 1)
          max-v (get opts :max 1)]
      (validate-bounds! min-v max-v (assoc context :group group-tag))
      [min-v max-v items])))

(defn- compile-element-particle
  [raw-types declared-elements id-gen spec allow-wildcard? context]
  (let [norm (cond
               (string? spec) {:element spec}
               (= :* spec)    {:element :*}
               (map? spec)    spec
               :else (throw (ex-info "Некорректное описание дочернего элемента."
                                     (assoc context :particle spec))))]
    (ensure-allowed-keys! norm #{:element :min :max :schema}
                          "Неизвестные параметры частицы дочернего элемента."
                          (assoc context :particle norm))
    (let [target (:element norm)
          min-v (get norm :min 1)
          max-v (get norm :max 1)
          inline-raw (:schema norm)]
      (when-not (or (and (string? target) (not (empty? target)))
                    (and allow-wildcard? (= :* target)))
        (throw (ex-info (if (= :* target)
                          "Подстановочный элемент :* недопустим внутри группы :all."
                          "Поле :element должно быть непустой строкой или :*.")
                        (assoc context :particle norm))))
      (when (and (= :* target) (some? inline-raw))
        (throw (ex-info "Для подстановочного элемента :* нельзя задавать локальную :schema."
                        (assoc context :particle norm))))
      (when (and (string? target)
                 (nil? inline-raw)
                 (not (contains? declared-elements target)))
        (throw (ex-info (str "Дочерний элемент \"" target "\" не описан в :elements схемы.")
                        (assoc context :element target))))
      (validate-bounds! min-v max-v (assoc context :particle norm))
      {:id (vswap! id-gen inc)
       :kind :element
       :element target
       :min min-v
       :max max-v
       :schema (when (some? inline-raw)
                 (compile-element-spec raw-types declared-elements id-gen
                                       target inline-raw
                                       (assoc context :inline-element target)))})))

(defn- compile-ordered-particle
  [raw-types declared-elements id-gen spec context]
  (cond
    (or (string? spec) (= :* spec) (map? spec))
    (compile-element-particle raw-types declared-elements id-gen spec true context)

    (vector? spec)
    (let [tag (first spec)]
      (case tag
        (:sequence :choice)
        (let [[min-v max-v items] (parse-group-args spec tag context)]
          {:id (vswap! id-gen inc)
           :kind tag
           :min min-v
           :max max-v
           :items (mapv #(compile-ordered-particle raw-types declared-elements id-gen % context)
                        items)})

        :all
        (throw (ex-info "Группа :all может располагаться только на верхнем уровне :children."
                        (assoc context :children spec)))

        (throw (ex-info "Неизвестный композитор в :children. Ожидается :sequence, :choice или :all."
                        (assoc context :children spec)))))

    :else
    (throw (ex-info "Некорректное описание модели дочерних элементов."
                    (assoc context :children spec)))))

(defn- collect-model-metadata
  "Собирает множество допустимых имён элементов, наличие :* и однозначные локальные схемы."
  [node]
  (case (:kind node)
    :empty
    {:allowed-names #{} :wildcard? false :inline-by-name {}}

    :element
    (let [target (:element node)]
      {:allowed-names (if (= :* target) #{} #{target})
       :wildcard? (= :* target)
       :inline-by-name (if (and (string? target) (:schema node))
                         {target [(:schema node)]}
                         {})})

    (:sequence :choice :all)
    (reduce (fn [acc item]
              (let [sub (collect-model-metadata item)]
                {:allowed-names (into (:allowed-names acc) (:allowed-names sub))
                 :wildcard? (or (:wildcard? acc) (:wildcard? sub))
                 :inline-by-name (merge-with into (:inline-by-name acc) (:inline-by-name sub))}))
            {:allowed-names #{} :wildcard? false :inline-by-name {}}
            (:items node))))

(defn- compile-children-spec
  [raw-types declared-elements id-gen children-spec context]
  (let [model
        (cond
          (or (nil? children-spec)
              (= :empty children-spec)
              (= [] children-spec))
          {:id (vswap! id-gen inc) :kind :empty}

          (and (vector? children-spec) (= :all (first children-spec)))
          (let [[min-v max-v items] (parse-group-args children-spec :all context)
                _ (when (or (= :unbounded max-v) (> max-v 1))
                    (throw (ex-info "Для группы :all параметр :max не может превышать 1."
                                    (assoc context :max max-v))))
                compiled-items
                (mapv #(compile-element-particle raw-types declared-elements id-gen % false context)
                      items)
                names (mapv :element compiled-items)]
            (when (not= (count names) (count (distinct names)))
              (throw (ex-info "В группе :all имена дочерних элементов не должны повторяться."
                              (assoc context :elements names))))
            {:id (vswap! id-gen inc)
             :kind :all
             :min min-v
             :max max-v
             :items compiled-items
             :by-name (into {} (map (juxt :element identity)) compiled-items)})

          :else
          (compile-ordered-particle raw-types declared-elements id-gen children-spec context))]
    (merge model (collect-model-metadata model))))

(defn- compile-element-spec
  [raw-types declared-elements id-gen elem-name spec context]
  (when-not (map? spec)
    (throw (ex-info (str "Описание элемента \"" elem-name "\" должно быть отображением.")
                    (assoc context :element elem-name :spec spec))))
  (ensure-allowed-keys! spec
                        #{:attributes :allow-extra-attributes :value :values :mixed :children :any-content}
                        (str "Неизвестные параметры в описании элемента \"" elem-name "\".")
                        (assoc context :element elem-name :spec spec))
  (let [any-content? (get spec :any-content false)
        extra-attrs? (get spec :allow-extra-attributes false)
        raw-attrs    (get spec :attributes {})]
    (ensure-boolean! any-content? :any-content context)
    (ensure-boolean! extra-attrs? :allow-extra-attributes context)
    (when (and any-content?
               (some #(contains? spec %) [:value :values :mixed :children]))
      (throw (ex-info "Параметр :any-content true нельзя совмещать с :value, :values, :mixed или :children."
                      (assoc context :element elem-name))))
    (when-not (and (map? raw-attrs) (every? string? (keys raw-attrs)))
      (throw (ex-info (str "Поле :attributes элемента \"" elem-name "\" должно быть отображением со строковыми ключами.")
                      (assoc context :element elem-name :attributes raw-attrs))))
    {:name elem-name
     :attributes (into {}
                       (map (fn [[aname aspec]]
                              [aname (compile-field-entry raw-types #{} true aspec false
                                                          (assoc context :element elem-name :attribute aname))]))
                       raw-attrs)
     :allow-extra-attributes extra-attrs?
     :any-content any-content?
     :values (if any-content?
               {:mode :any}
               (compile-values-spec raw-types spec (assoc context :element elem-name)))
     :children (if any-content?
                 {:kind :any}
                 (compile-children-spec raw-types declared-elements id-gen
                                        (:children spec)
                                        (assoc context :element elem-name)))}))

(defn- compile-root-spec
  [root-spec declared-elements]
  (cond
    (or (nil? root-spec) (= :* root-spec))
    nil

    (string? root-spec)
    (do
      (when-not (contains? declared-elements root-spec)
        (throw (ex-info (str "Корневой элемент \"" root-spec "\" не описан в :elements схемы.")
                        {:root root-spec})))
      #{root-spec})

    (and (or (vector? root-spec) (set? root-spec))
         (seq root-spec)
         (every? string? root-spec))
    (let [roots (set root-spec)]
      (doseq [r roots]
        (when-not (contains? declared-elements r)
          (throw (ex-info (str "Корневой элемент \"" r "\" не описан в :elements схемы.")
                          {:root r}))))
      roots)

    :else
    (throw (ex-info "Поле :root схемы должно быть именем элемента, коллекцией имён или :*."
                    {:root root-spec}))))

(defn create-schema
  "Проверяет и компилирует описание схемы документа SMC.

   Принимает:
   spec — отображение схемы с ключами:
          :elements — обязательное отображение {имя-элемента описание-элемента};
          :root     — необязательное имя допустимого корневого элемента (строка, коллекция имён или :*);
          :types    — необязательное отображение пользовательских типов {ключевое-слово описание-типа}.

   Возвращает:
   Скомпилированную запись Schema.

   Выбрасывает ExceptionInfo, если описание схемы содержит ошибки."
  [spec]
  (if (instance? Schema spec)
    spec
    (do
      (when-not (map? spec)
        (throw (ex-info "Схема должна быть отображением." {:schema spec})))
      (ensure-allowed-keys! spec #{:root :types :elements}
                            "Схема содержит неизвестные ключи верхнего уровня."
                            {:schema spec})
      (let [raw-elements (:elements spec)
            raw-types    (get spec :types {})]
        (when-not (and (map? raw-elements)
                       (seq raw-elements)
                       (every? #(and (string? %) (not (empty? %))) (keys raw-elements)))
          (throw (ex-info "Поле :elements схемы должно быть непустым отображением с непустыми строковыми ключами."
                          {:elements raw-elements})))
        (when-not (and (map? raw-types)
                       (every? keyword? (keys raw-types)))
          (throw (ex-info "Поле :types схемы должно быть отображением с ключами-keywords."
                          {:types raw-types})))
        (doseq [tname (keys raw-types)]
          (when (or (contains? builtin-type-names tname)
                    (contains? composite-type-tags tname))
            (throw (ex-info (str "Нельзя переопределять встроенный тип " tname ".")
                            {:type tname}))))
        (let [compiled-types
              (into {}
                    (map (fn [[tname tspec]]
                           [tname (compile-type raw-types #{tname} false tspec {:custom-type tname})]))
                    raw-types)
              declared-names (set (keys raw-elements))
              compiled-root  (compile-root-spec (:root spec) declared-names)
              id-gen         (volatile! 0)
              ;; В compile-element-spec передаётся raw-types, чтобы проверять ограничения
              ;; пользовательских типов с учётом контекста (атрибут vs значение содержимого).
              compiled-elems (into {}
                                   (map (fn [[ename espec]]
                                          [ename (compile-element-spec raw-types declared-names id-gen
                                                                       ename espec {})]))
                                   raw-elements)]
          (->Schema compiled-root compiled-types compiled-elems (sanitize-for-edn spec)))))))

;; Чтение и запись схем в формате EDN

(defn- valid-schema-file-extension?
  [file-path]
  (and (string? file-path)
       (str/ends-with? file-path ".edn")))

(defn save-schema
  "Сохраняет схему в файл формата EDN.

   Принимает:
   schema    — запись Schema или отображение схемы;
   file-path — путь к файлу с расширением .edn.

   Возвращает:
   Путь к сохранённому файлу."
  [schema file-path]
  (let [compiled (create-schema schema)]
    (when-not (valid-schema-file-extension? file-path)
      (throw (ex-info "Файл схемы должен иметь расширение .edn."
                      {:file-path file-path})))
    (spit file-path (pr-str (:raw compiled)))
    file-path))

(defn load-schema
  "Загружает и компилирует схему из файла формата EDN без выполнения кода.

   Принимает:
   file-path — путь к файлу схемы с расширением .edn.

   Возвращает:
   Скомпилированную запись Schema."
  [file-path]
  (when-not (valid-schema-file-extension? file-path)
    (throw (ex-info "Файл схемы должен иметь расширение .edn."
                    {:file-path file-path})))
  (create-schema (edn/read-string (slurp file-path))))

(defn- validation-error
  ([code path location message]
   {:code code :path path :location location :message message})
  ([code path location message extra]
   (merge extra {:code code :path path :location location :message message})))

(defn- describe-type
  [type-spec]
  (case (:kind type-spec)
    :any       "произвольное значение (:any)"
    :primitive "примитивное значение (:primitive)"
    :string    "строка (:string)"
    :int       "целое число (:int)"
    :float     "вещественное число (:float)"
    :number    "число (:number)"
    :boolean   "логическое значение (:boolean)"
    :nil       "пустое значение (:nil)"
    :object    "объект (:object)"
    :array     "массив (:array)"
    :enum      (str "одно из значений " (pr-str (:values type-spec)))
    :or        (str "один из вариантов ("
                    (str/join " | " (map describe-type (:branches type-spec)))
                    ")")))

(defn- parse-int-string
  [^String s]
  (when (re-matches int-string-pattern s)
    (bigint (BigInteger. s))))

(defn- parse-number-string
  [^String s]
  (when (re-matches number-string-pattern s)
    (try
      (BigDecimal. s)
      (catch NumberFormatException _ nil))))

(defn- check-string-constraints
  [^String value type-spec]
  (let [len (.length value)
        min-len (:min-length type-spec)
        max-len (:max-length type-spec)
        pattern (:pattern type-spec)]
    (cond
      (and (some? min-len) (< len min-len))
      (str "длина строки (" len ") меньше минимальной (" min-len ")")

      (and (some? max-len) (> len max-len))
      (str "длина строки (" len ") превышает максимальную (" max-len ")")

      (and (some? pattern) (not (re-matches pattern value)))
      (str "строка не соответствует шаблону " (pr-str (:pattern-str type-spec)))

      :else nil)))

(defn- check-number-constraints
  [num-val type-spec]
  (let [min-val (:min type-spec)
        max-val (:max type-spec)]
    (cond
      (and (some? min-val) (< num-val min-val))
      (str "число (" num-val ") меньше минимально допустимого (" min-val ")")

      (and (some? max-val) (> num-val max-val))
      (str "число (" num-val ") превышает максимально допустимое (" max-val ")")

      :else nil)))

(defn- validate-attribute-value
  "Возвращает строку причины несоответствия строкового атрибута типу или nil при успехе."
  [^String value type-spec]
  (case (:kind type-spec)
    (:any :primitive)
    nil

    :string
    (check-string-constraints value type-spec)

    :int
    (if-let [parsed (parse-int-string value)]
      (check-number-constraints parsed type-spec)
      "ожидается целое число (:int)")

    :float
    (if-let [parsed (and (re-matches number-string-pattern value)
                         (let [d (Double/parseDouble value)]
                           (when (Double/isFinite d)
                             (BigDecimal. value))))]
      (check-number-constraints parsed type-spec)
      (str "ожидается " (describe-type type-spec)))

    :number
    (if-let [parsed (parse-number-string value)]
      (check-number-constraints parsed type-spec)
      (str "ожидается " (describe-type type-spec)))

    :boolean
    (when-not (or (= "true" value) (= "false" value))
      "ожидается логическое значение \"true\" или \"false\"")

    :enum
    (when-not (contains? (:value-set type-spec) value)
      (str "ожидается " (describe-type type-spec)))

    :or
    (let [reasons (keep #(validate-attribute-value value %) (:branches type-spec))]
      (when (= (count reasons) (count (:branches type-spec)))
        (str "ожидается " (describe-type type-spec))))))

(declare validate-content-value)

(defn- value-type-error
  [node-path value-loc elem-name value reason]
  [(validation-error
     :invalid-value-type
     node-path
     value-loc
     (str "Некорректное значение в элементе \"" elem-name "\" (" value-loc "): "
          reason ", получено " (pr-str value) ".")
     {:element elem-name :actual value})])

(defn- validate-array-value
  [value type-spec node-path value-loc elem-name]
  (if-not (tree/array? value)
    (value-type-error node-path value-loc elem-name value "ожидается массив (:array)")
    (let [items (vec value)
          cnt   (count items)
          min-i (:min-items type-spec)
          max-i (:max-items type-spec)
          count-errs
          (cond
            (< cnt min-i)
            [(validation-error
               :invalid-value-type
               node-path
               value-loc
               (str "Недостаточно элементов в массиве (" value-loc "): ожидается не менее "
                    min-i ", найдено " cnt ".")
               {:element elem-name :expected-min min-i :actual-count cnt})]

            (and (not= :unbounded max-i) (> cnt max-i))
            [(validation-error
               :invalid-value-type
               node-path
               value-loc
               (str "Слишком много элементов в массиве (" value-loc "): ожидается не более "
                    max-i ", найдено " cnt ".")
               {:element elem-name :expected-max max-i :actual-count cnt})]

            :else [])]
      (into count-errs
            (mapcat (fn [idx item]
                      (validate-content-value item (:of type-spec) node-path
                                              (str value-loc "[" (inc idx) "]")
                                              elem-name))
                    (range cnt)
                    items)))))

(defn- validate-object-value
  [value type-spec node-path value-loc elem-name]
  (if-not (tree/object? value)
    (value-type-error node-path value-loc elem-name value "ожидается объект (:object)")
    (let [fields (:fields type-spec)
          extra? (:allow-extra-fields type-spec)
          missing-errs
          (into []
                (keep (fn [[fname fspec]]
                        (when (and (:required fspec) (not (contains? value fname)))
                          (validation-error
                            :invalid-value-type
                            node-path
                            (str value-loc "/" fname)
                            (str "Отсутствует обязательное поле объекта \"" fname "\" ("
                                 value-loc "/" fname ").")
                            {:element elem-name :field fname}))))
                fields)
          extra-errs
          (if extra?
            []
            (into []
                  (keep (fn [k]
                          (when-not (contains? fields k)
                            (validation-error
                              :invalid-value-type
                              node-path
                              (str value-loc "/" k)
                              (str "Недопустимое поле объекта \"" k "\" ("
                                   value-loc "/" k ").")
                              {:element elem-name :field k}))))
                  (keys value)))
          field-val-errs
          (into []
                (mapcat (fn [[k v]]
                          (if-let [fspec (get fields k)]
                            (validate-content-value v (:type fspec) node-path
                                                    (str value-loc "/" k)
                                                    elem-name)
                            [])))
                value)]
      (-> missing-errs
          (into extra-errs)
          (into field-val-errs)))))

(defn- validate-content-value
  "Проверяет значение содержимого узла на соответствие типу. Возвращает вектор ошибок."
  [value type-spec node-path value-loc elem-name]
  (letfn [(type-err [reason]
            (value-type-error node-path value-loc elem-name value reason))
          (check-constrained [pred check-fn expected-msg]
            (if (pred value)
              (if-let [reason (check-fn value type-spec)]
                (type-err reason)
                [])
              (type-err expected-msg)))]
    (case (:kind type-spec)
      :any       []
      :primitive (if (tree/primitive? value) [] (type-err (str "ожидается " (describe-type type-spec))))
      :string    (check-constrained string?  check-string-constraints "ожидается строка (:string)")
      :int       (check-constrained integer? check-number-constraints "ожидается целое число (:int)")
      :float     (check-constrained float?   check-number-constraints "ожидается вещественное число (:float)")
      :number    (check-constrained number?  check-number-constraints "ожидается число (:number)")
      :boolean   (if (boolean? value) [] (type-err "ожидается логическое значение (:boolean)"))
      :nil       (if (nil? value)     [] (type-err "ожидается nil (:nil)"))
      :enum      (if (contains? (:value-set type-spec) value)
                   []
                   (type-err (str "ожидается " (describe-type type-spec))))
      :or        (if (some #(empty? (validate-content-value value % node-path value-loc elem-name))
                           (:branches type-spec))
                   []
                   (type-err (str "ожидается " (describe-type type-spec))))
      :array     (validate-array-value  value type-spec node-path value-loc elem-name)
      :object    (validate-object-value value type-spec node-path value-loc elem-name))))

;; Сопоставление количества и порядка дочерних элементов
(defn- add-bound
  [a b]
  (if (or (= :unbounded a) (= :unbounded b))
    :unbounded
    (+ a b)))

(defn- mul-bound
  [m bound]
  (cond
    (or (= 0 m) (= 0 bound))             0
    (or (= :unbounded m) (= :unbounded bound)) :unbounded
    :else                                (* m bound)))

(defn- min-element-occurrences
  "Вычисляет минимально обязательное число вхождений элемента elem-name в модели."
  [model elem-name]
  (case (:kind model)
    :empty 0
    :element
    (if (= elem-name (:element model))
      (:min model)
      0)
    :sequence
    (* (:min model)
       (reduce + 0 (map #(min-element-occurrences % elem-name) (:items model))))
    :choice
    (* (:min model)
       (reduce min (map #(min-element-occurrences % elem-name) (:items model))))))

(defn- max-subset-occurrences
  "Вычисляет максимально допустимое число дочерних элементов из множества present-names."
  [model present-names]
  (case (:kind model)
    :empty 0
    :element
    (if (or (= :* (:element model))
            (contains? present-names (:element model)))
      (:max model)
      0)
    :sequence
    (mul-bound (:max model)
               (reduce (fn [acc item]
                         (add-bound acc (max-subset-occurrences item present-names)))
                       0
                       (:items model)))
    :choice
    (mul-bound (:max model)
               (reduce (fn [acc item]
                         (let [sub (max-subset-occurrences item present-names)]
                           (if (or (= :unbounded acc) (= :unbounded sub))
                             :unbounded
                             (max acc sub))))
                       0
                       (:items model)))))

(defn- max-element-occurrences
  "Вычисляет максимально допустимое число вхождений элемента elem-name в модели."
  [model elem-name]
  (max-subset-occurrences model #{elem-name}))

(defn- compose-states
  "Объединяет текущие состояния {pos schemas} с переходами, полученными через step-fn."
  [states step-fn]
  (reduce-kv (fn [next-states cur-pos schemas]
               (reduce-kv (fn [acc end-pos more-schemas]
                            (if (contains? acc end-pos)
                              acc
                              (assoc acc end-pos (into schemas more-schemas))))
                          next-states
                          (step-fn cur-pos)))
             {}
             states))

(defn- match-ordered-model
  "Сопоставляет вектор дочерних узлов с моделью (:element, :sequence, :choice).
   Возвращает {:matched? boolean, :schemas [...] или диагностику несоответствия}."
  [model children]
  (let [n (count children)
        memo (volatile! {})
        expected-at (volatile! {})]
    (letfn [(record-expected! [pos target]
              (vswap! expected-at update pos (fnil conj #{}) target))

            (step-once [node pos]
              (case (:kind node)
                :choice
                (reduce (fn [acc branch]
                          (merge acc (match-node branch pos)))
                        {}
                        (:items node))

                :sequence
                (reduce (fn [states item]
                          (if (empty? states)
                            (reduced {})
                            (compose-states states #(match-node item %))))
                        {pos []}
                        (:items node))))

            (advance-states [states node]
              (compose-states states #(step-once node %)))

            (match-element-run [node start-pos]
              (let [target (:element node)
                    min-v (:min node)
                    max-v (:max node)
                    limit (if (= :unbounded max-v)
                            (- n start-pos)
                            (min max-v (- n start-pos)))
                    matched-len
                    (loop [k 0]
                      (if (< k limit)
                        (do
                          (record-expected! (+ start-pos k) target)
                          (if (or (= :* target)
                                  (= target (:name (nth children (+ start-pos k)))))
                            (recur (inc k))
                            k))
                        k))]
                (when (and (< matched-len min-v)
                           (= (+ start-pos matched-len) n))
                  (record-expected! n target))
                (if (< matched-len min-v)
                  {}
                  (into {}
                        (map (fn [k]
                               [(+ start-pos k)
                                (vec (repeat k (:schema node)))]))
                        (range min-v (inc matched-len))))))

            (match-group-repetitions [node start-pos]
              (let [min-v (:min node)
                    max-v (:max node)
                    states-at-min
                    (loop [c 0 states {start-pos []}]
                      (if (or (= c min-v) (empty? states))
                        (if (= c min-v) states {})
                        (recur (inc c) (advance-states states node))))]
                (cond
                  (empty? states-at-min)
                  {}

                  (= :unbounded max-v)
                  (loop [result states-at-min
                         frontier states-at-min]
                    (if (empty? frontier)
                      result
                      (let [stepped (advance-states frontier node)
                            fresh (into {}
                                        (remove (fn [[pos _]] (contains? result pos)))
                                        stepped)]
                        (recur (merge result fresh) fresh))))

                  :else
                  (loop [c min-v
                         states states-at-min
                         result states-at-min]
                    (if (or (= c max-v) (empty? states))
                      result
                      (let [next-states (advance-states states node)]
                        (recur (inc c)
                               next-states
                               (merge next-states result))))))))

            (match-node [node start-pos]
              (let [cache-key [(:id node) start-pos]]
                (if-let [cached (find @memo cache-key)]
                  (val cached)
                  (let [res (if (= :element (:kind node))
                              (match-element-run node start-pos)
                              (match-group-repetitions node start-pos))]
                    (vswap! memo assoc cache-key res)
                    res))))]
      (if (= :empty (:kind model))
        (if (zero? n)
          {:matched? true :schemas []}
          {:matched? false :matched-ends #{0} :expected-at {}})
        (let [outcomes (match-node model 0)]
          (if (contains? outcomes n)
            {:matched? true :schemas (get outcomes n)}
            {:matched? false
             :matched-ends (set (keys outcomes))
             :expected-at @expected-at}))))))

(defn- format-expected-targets
  [targets]
  (let [labels (map #(if (= :* %) "любой элемент (:*)" (str "\"" % "\""))
                    (sort-by str targets))]
    (if (= 1 (count labels))
      (first labels)
      (str "один из [" (str/join ", " labels) "]"))))

(defn- diagnose-ordered-mismatch
  [parent-name parent-path parent-loc model allowed-children mismatch]
  (let [m (count allowed-children)
        {:keys [matched-ends expected-at]} mismatch
        max-expected-pos (reduce max -1 (keys expected-at))
        max-end-pos      (reduce max -1 matched-ends)
        fail-pos         (min m (max 0 max-expected-pos max-end-pos))
        expected-set     (get expected-at fail-pos #{})]
    (if (= fail-pos m)
      [(validation-error
         :invalid-element-count
         parent-path
         parent-loc
         (str "Недостаточно дочерних элементов в узле \"" parent-name "\" (" parent-loc ")"
              (when (seq expected-set)
                (str ": ожидается " (format-expected-targets expected-set)))
              ".")
         {:element parent-name
          :expected (vec (sort-by str expected-set))})]
      (let [offending     (nth allowed-children fail-pos)
            actual-name   (:name offending)
            child-path    (:path offending)
            child-loc     (:location offending)
            freqs         (frequencies (map :name allowed-children))
            present-names (set (keys freqs))
            actual-total  (get freqs actual-name 0)
            max-allowed   (max-element-occurrences model actual-name)
            max-subset    (max-subset-occurrences model present-names)
            count-deficit?
            (and (seq expected-set)
                 (every? (fn [target]
                           (and (string? target)
                                (< (get freqs target 0)
                                   (min-element-occurrences model target))))
                         expected-set))
            count-exceeded?
            (or (and (not= :unbounded max-allowed) (> actual-total max-allowed))
                (and (not= :unbounded max-subset) (> m max-subset)))]
        (cond
          count-deficit?
          [(validation-error
             :invalid-element-count
             parent-path
             parent-loc
             (str "Недостаточно дочерних элементов в узле \"" parent-name "\" (" parent-loc
                  "): ожидается " (format-expected-targets expected-set)
                  ", встречен \"" actual-name "\".")
             {:element parent-name
              :expected (vec (sort-by str expected-set))
              :actual actual-name})]

          count-exceeded?
          [(validation-error
             :invalid-element-count
             child-path
             child-loc
             (str "Превышено допустимое количество дочерних элементов в узле \""
                  parent-name "\" (" child-loc "): лишний элемент \"" actual-name "\".")
             {:element parent-name
              :child actual-name})]

          :else
          [(validation-error
             :invalid-element-order
             child-path
             child-loc
             (str "Нарушен порядок дочерних элементов в узле \"" parent-name "\" ("
                  child-loc "): ожидается "
                  (if (seq expected-set)
                    (format-expected-targets expected-set)
                    "завершение содержимого")
                  ", встречен \"" actual-name "\".")
             {:element parent-name
              :expected (vec (sort-by str expected-set))
              :actual actual-name})])))))

(defn- resolve-fallback-child-schema
  [schema model child-name]
  (let [inlines (get (:inline-by-name model) child-name)]
    (if (= 1 (count inlines))
      (first inlines)
      (get (:elements schema) child-name))))

(defn- disallowed-child-error
  [declared parent-name entry empty-parent?]
  (let [cname (:name entry)
        loc   (:location entry)]
    (if (contains? declared cname)
      (validation-error
        :unexpected-element
        (:path entry)
        loc
        (if empty-parent?
          (str "Элемент \"" parent-name "\" не допускает дочерних элементов, но встречен \""
               cname "\" (" loc ").")
          (str "Недопустимый дочерний элемент \"" cname "\" внутри \""
               parent-name "\" (" loc ")."))
        {:element parent-name :child cname})
      (validation-error
        :unknown-element
        (:path entry)
        loc
        (str "Неизвестный элемент \"" cname "\" (" loc "): элемент не описан в схеме.")
        {:element cname}))))

(defn- collect-declared-child-tasks
  [declared child-entries]
  (into []
        (keep (fn [entry]
                (when-let [cspec (get declared (:name entry))]
                  (assoc entry :elem-spec cspec))))
        child-entries))

(defn- validate-all-children
  [declared parent-name model node-path node-loc child-entries]
  (if (and (empty? child-entries) (zero? (:min model)))
    [[] []]
    (let [by-name (:by-name model)
          disallowed-errs
          (into []
                (keep (fn [entry]
                        (when-not (contains? by-name (:name entry))
                          (disallowed-child-error declared parent-name entry false))))
                child-entries)
          freqs (frequencies (map :name child-entries))
          count-errs
          (into []
                (mapcat (fn [particle]
                          (let [ename (:element particle)
                                cnt   (get freqs ename 0)
                                min-v (:min particle)
                                max-v (:max particle)]
                            (cond
                              (< cnt min-v)
                              [(validation-error
                                 :invalid-element-count
                                 node-path
                                 node-loc
                                 (str "Недостаточно дочерних элементов \"" ename "\" в узле \""
                                      parent-name "\" (" node-loc "): ожидается не менее "
                                      min-v ", найдено " cnt ".")
                                 {:element parent-name :child ename :expected-min min-v :actual-count cnt})]

                              (and (not= :unbounded max-v) (> cnt max-v))
                              [(validation-error
                                 :invalid-element-count
                                 node-path
                                 node-loc
                                 (str "Превышено допустимое количество дочерних элементов \"" ename
                                      "\" в узле \"" parent-name "\" (" node-loc "): ожидается не более "
                                      max-v ", найдено " cnt ".")
                                 {:element parent-name :child ename :expected-max max-v :actual-count cnt})]

                              :else []))))
                (:items model))
          tasks
          (into []
                (keep (fn [entry]
                        (let [cname    (:name entry)
                              particle (get by-name cname)
                              cspec    (or (:schema particle) (get declared cname))]
                          (when cspec
                            (assoc entry :elem-spec cspec)))))
                child-entries)]
      [(into disallowed-errs count-errs) tasks])))

(defn- validate-ordered-children
  [schema parent-name model node-path node-loc child-entries]
  (let [declared      (:elements schema)
        allowed-names (:allowed-names model)
        wildcard?     (:wildcard? model)
        disallowed-errs
        (if wildcard?
          []
          (into []
                (keep (fn [entry]
                        (when-not (contains? allowed-names (:name entry))
                          (disallowed-child-error declared parent-name entry false))))
                child-entries))
        allowed-children
        (if wildcard?
          child-entries
          (filterv #(contains? allowed-names (:name %)) child-entries))
        match-res (match-ordered-model model allowed-children)]
    (if (:matched? match-res)
      (let [allowed-tasks
            (into []
                  (keep (fn [[entry inline-spec]]
                          (when-let [cspec (or inline-spec (get declared (:name entry)))]
                            (assoc entry :elem-spec cspec))))
                  (map vector allowed-children (:schemas match-res)))
            disallowed-tasks
            (if wildcard?
              []
              (collect-declared-child-tasks declared
                                            (remove #(contains? allowed-names (:name %)) child-entries)))]
        [disallowed-errs (into allowed-tasks disallowed-tasks)])
      (let [order-or-count-errs
            (diagnose-ordered-mismatch parent-name node-path node-loc
                                       model allowed-children match-res)
            tasks
            (into []
                  (keep (fn [entry]
                          (when-let [cspec (resolve-fallback-child-schema schema model (:name entry))]
                            (assoc entry :elem-spec cspec))))
                  child-entries)]
        [(into disallowed-errs order-or-count-errs) tasks]))))

(defn- validate-children-model
  "Проверяет список дочерних узлов и возвращает [ошибки дочерние-задачи]."
  [schema elem-spec node-path node-loc child-entries]
  (let [parent-name (:name elem-spec)
        model       (:children elem-spec)
        declared    (:elements schema)]
    (case (:kind model)
      :any   [[] (collect-declared-child-tasks declared child-entries)]
      :empty [(mapv #(disallowed-child-error declared parent-name % true) child-entries)
              (collect-declared-child-tasks declared child-entries)]
      :all   (validate-all-children declared parent-name model node-path node-loc child-entries)
      (validate-ordered-children schema parent-name model node-path node-loc child-entries))))

;; Проверка структуры и содержимого узла
(defn- node-candidate?
  "Проверяет, похож ли элемент содержимого на узел [имя map ...], но с нарушенной формой."
  [item]
  (and (vector? item)
       (= 3 (count item))
       (string? (first item))
       (map? (second item))))

(defn- explain-invalid-node-shell
  [value]
  (cond
    (not (and (vector? value) (= 3 (count value))))
    "узел должен быть вектором из трёх элементов [имя атрибуты содержимое]"

    (not (string? (first value)))
    "имя узла должно быть строкой"

    (not (tree/attributes? (second value)))
    "атрибуты узла должны быть отображением со строковыми ключами и значениями"

    (not (vector? (nth value 2)))
    "содержимое узла должно быть вектором"

    :else nil))

(defn- expects-array-value?
  [values-spec]
  (letfn [(type-allows-array? [tspec]
            (case (:kind tspec)
              (:any :array) true
              :or (boolean (some type-allows-array? (:branches tspec)))
              false))]
    (case (:mode values-spec)
      :any   true
      :none  false
      :list  (type-allows-array? (:type values-spec))
      :tuple (boolean (some type-allows-array? (:types values-spec))))))

(defn- validate-node-attributes
  [elem-spec attrs node-path node-loc]
  (let [ename (:name elem-spec)
        declared-attrs (:attributes elem-spec)
        extra? (:allow-extra-attributes elem-spec)
        missing-errs
        (into []
              (keep (fn [[aname aspec]]
                      (when (and (:required aspec) (not (contains? attrs aname)))
                        (let [aloc (str node-loc "/@" aname)]
                          (validation-error
                            :missing-attribute
                            node-path
                            aloc
                            (str "Отсутствует обязательный атрибут \"" aname
                                 "\" у элемента \"" ename "\" (" aloc ").")
                            {:element ename :attribute aname})))))
              declared-attrs)
        present-errs
        (into []
              (keep (fn [[aname aval]]
                      (let [aloc (str node-loc "/@" aname)]
                        (if-let [aspec (get declared-attrs aname)]
                          (when-let [reason (validate-attribute-value aval (:type aspec))]
                            (validation-error
                              :invalid-attribute-value
                              node-path
                              aloc
                              (str "Некорректное значение атрибута \"" aname "\" = "
                                   (pr-str aval) " у элемента \"" ename "\" (" aloc "): "
                                   reason ".")
                              {:element ename :attribute aname :actual aval}))
                          (when-not extra?
                            (validation-error
                              :unexpected-attribute
                              node-path
                              aloc
                              (str "Недопустимый атрибут \"" aname "\" у элемента \""
                                   ename "\" (" aloc ").")
                              {:element ename :attribute aname}))))))
              attrs)]
    (into missing-errs present-errs)))

(defn- validate-node-values
  [elem-spec values node-path node-loc]
  (let [ename (:name elem-spec)
        vspec (:values elem-spec)
        cnt   (count values)]
    (case (:mode vspec)
      :any
      []

      :none
      (into []
            (map-indexed
              (fn [idx val]
                (let [vloc (str node-loc "/value[" (inc idx) "]")]
                  (validation-error
                    :unexpected-value
                    node-path
                    vloc
                    (str "Недопустимое значение " (pr-str val) " в содержимом элемента \""
                         ename "\" (" vloc "): элемент не допускает значений содержимого.")
                    {:element ename :actual val}))))
            values)

      :tuple
      (let [types (:types vspec)
            expected-cnt (count types)
            count-errs
            (if (not= cnt expected-cnt)
              [(validation-error
                 :invalid-value-count
                 node-path
                 node-loc
                 (str "Некорректное количество значений в элементе \"" ename "\" (" node-loc
                      "): ожидается ровно " expected-cnt ", найдено " cnt ".")
                 {:element ename :expected-count expected-cnt :actual-count cnt})]
              [])
            type-errs
            (into []
                  (mapcat (fn [idx val tspec]
                            (validate-content-value val tspec node-path
                                                    (str node-loc "/value[" (inc idx) "]")
                                                    ename))
                          (range (min cnt expected-cnt))
                          values
                          types))]
        (into count-errs type-errs))

      :list
      (let [min-v (:min vspec)
            max-v (:max vspec)
            count-errs
            (cond
              (< cnt min-v)
              [(validation-error
                 :invalid-value-count
                 node-path
                 node-loc
                 (str "Недостаточно значений в содержимом элемента \"" ename "\" (" node-loc
                      "): ожидается не менее " min-v ", найдено " cnt ".")
                 {:element ename :expected-min min-v :actual-count cnt})]

              (and (not= :unbounded max-v) (> cnt max-v))
              [(validation-error
                 :invalid-value-count
                 node-path
                 node-loc
                 (str "Слишком много значений в содержимом элемента \"" ename "\" (" node-loc
                      "): ожидается не более " max-v ", найдено " cnt ".")
                 {:element ename :expected-max max-v :actual-count cnt})]

              :else [])
            type-errs
            (into []
                  (mapcat (fn [idx val]
                            (validate-content-value val (:type vspec) node-path
                                                    (str node-loc "/value[" (inc idx) "]")
                                                    ename))
                          (range cnt)
                          values))]
        (into count-errs type-errs)))))

(defn- split-and-check-content
  "Разделяет содержимое узла на значения и дочерние узлы, фиксируя нарушения формата SMC."
  [content elem-spec node-path node-loc]
  (let [raw-children (filter tree/node-shape? content)
        name-totals  (frequencies (map tree/node-name raw-children))
        allow-array? (expects-array-value? (:values elem-spec))]
    (loop [items content
           seen-counts {}
           val-idx 0
           values []
           children []
           struct-errs []]
      (if-let [s (seq items)]
        (let [item (first s)
              more (rest s)]
          (cond
            (tree/node-shape? item)
            (let [cname (tree/node-name item)
                  ord   (inc (get seen-counts cname 0))
                  total (get name-totals cname 1)
                  step  (if (> total 1) [cname ord] cname)
                  cloc  (str node-loc "/" cname (when (> total 1) (str "[" ord "]")))]
              (recur more
                     (assoc seen-counts cname ord)
                     val-idx
                     values
                     (conj children {:node item
                                     :name cname
                                     :path (conj node-path step)
                                     :location cloc})
                     struct-errs))

            (and (node-candidate? item) (not allow-array?))
            (let [cname (first item)
                  cloc  (str node-loc "/" cname)
                  reason (or (explain-invalid-node-shell item)
                             "нарушена структура узла")]
              (recur more
                     seen-counts
                     val-idx
                     values
                     children
                     (conj struct-errs
                           (validation-error
                             :invalid-node-structure
                             node-path
                             cloc
                             (str "Некорректная структура дочернего узла \"" cname "\" ("
                                  cloc "): " reason ".")
                             {:element cname}))))

            (not (tree/content-value? item))
            (let [nidx (inc val-idx)
                  vloc (str node-loc "/value[" nidx "]")]
              (recur more
                     seen-counts
                     nidx
                     values
                     children
                     (conj struct-errs
                           (validation-error
                             :invalid-node-structure
                             node-path
                             vloc
                             (str "Недопустимое значение в содержимом узла \"" (:name elem-spec)
                                  "\" (" vloc "): значение не соответствует формату SMC.")
                             {:element (:name elem-spec) :actual item}))))

            :else
            (recur more
                   seen-counts
                   (inc val-idx)
                   (conj values item)
                   children
                   struct-errs)))
        {:values values
         :children children
         :structure-errors struct-errs}))))

(defn- validate-single-node
  [schema frame]
  (let [{:keys [node elem-spec path location]} frame
        attrs (tree/node-attributes node)
        attr-errs (validate-node-attributes elem-spec attrs path location)
        {:keys [values children structure-errors]}
        (split-and-check-content (tree/node-content node) elem-spec path location)
        val-errs (validate-node-values elem-spec values path location)
        [child-errs child-tasks]
        (validate-children-model schema elem-spec path location children)]
    [(-> attr-errs
         (into structure-errors)
         (into val-errs)
         (into child-errs))
     child-tasks]))

(defn- validate-document-envelope
  "Проверяет оболочку документа {:root узел} и форму корневого узла.
   Возвращает вектор ошибок (пустой при успехе)."
  [doc]
  (cond
    (not (map? doc))
    [(validation-error
       :invalid-document
       []
       "/"
       "Некорректная структура документа (/): документ должен быть отображением вида {:root узел}.")]

    (not (contains? doc :root))
    [(validation-error
       :invalid-document
       []
       "/"
       "Некорректная структура документа (/): отсутствует ключ :root.")]

    (not= #{:root} (set (keys doc)))
    [(validation-error
       :invalid-document
       []
       "/"
       "Некорректная структура документа (/): допускается только ключ :root.")]

    :else
    (if-let [shell-reason (explain-invalid-node-shell (:root doc))]
      [(validation-error
         :invalid-node-structure
         []
         "/"
         (str "Некорректная структура корневого узла (/): " shell-reason "."))]
      [])))

(defn- validate-root-node
  "Проверяет корневой элемент и запускает итеративный обход дерева."
  [compiled root]
  (let [root-name      (tree/node-name root)
        root-loc       (str "/" root-name)
        allowed-roots  (:root compiled)
        root-errs      (if (and (some? allowed-roots)
                                (not (contains? allowed-roots root-name)))
                         [(validation-error
                            :invalid-root
                            []
                            root-loc
                            (str "Недопустимый корневой элемент \"" root-name "\" (" root-loc
                                 "): ожидается " (format-expected-targets allowed-roots) ".")
                            {:expected (vec (sort allowed-roots)) :actual root-name})]
                         [])
        root-elem-spec (get (:elements compiled) root-name)]
    (if (nil? root-elem-spec)
      {:valid? false
       :errors (conj root-errs
                     (validation-error
                       :unknown-element
                       []
                       root-loc
                       (str "Неизвестный корневой элемент \"" root-name "\" (" root-loc
                            "): элемент не описан в схеме.")
                       {:element root-name}))}
      (loop [stack [{:node root
                     :elem-spec root-elem-spec
                     :path []
                     :location root-loc}]
             errors root-errs]
        (if (empty? stack)
          {:valid? (empty? errors)
           :errors errors}
          (let [frame (peek stack)
                [node-errs child-tasks] (validate-single-node compiled frame)]
            (recur (into (pop stack) (rseq child-tasks))
                   (into errors node-errs))))))))

;; Публичный интерфейс валидации
(defn validate
  "Проверяет документ SMC на соответствие схеме.

   Принимает:
   doc    — документ SMC в формате {:root узел};
   schema — запись Schema (результат create-schema / load-schema) или отображение схемы.

   Возвращает:
   Отображение {:valid? boolean, :errors [...]}.
   Каждая ошибка содержит поля:
     :code     — код характера ошибки;
     :path     — путь к узлу в формате tree-data.core/find-node ([] для корня);
     :location — строковый адрес места ошибки;
     :message  — подробное текстовое сообщение на русском языке.

   Выбрасывает ExceptionInfo только если некорректна сама схема."
  [doc schema]
  (let [compiled      (create-schema schema)
        envelope-errs (validate-document-envelope doc)]
    (if (seq envelope-errs)
      {:valid? false :errors envelope-errs}
      (validate-root-node compiled (:root doc)))))

(defn valid?
  "Проверяет, соответствует ли документ SMC заданной схеме.

   Принимает:
   doc    — документ SMC в формате {:root узел};
   schema — запись Schema или отображение схемы.

   Возвращает:
   true, если документ корректен; иначе false."
  [doc schema]
  (:valid? (validate doc schema)))

(defn format-errors
  "Форматирует ошибки валидации в человекочитаемую строку.

   Принимает:
   result-or-errors — результат вызова validate либо последовательность ошибок.

   Возвращает:
   Строку с перечнем ошибок или сообщение о корректности документа."
  [result-or-errors]
  (let [errors (if (map? result-or-errors)
                 (:errors result-or-errors)
                 result-or-errors)]
    (if (empty? errors)
      "Документ соответствует схеме."
      (str/join "\n"
                (map-indexed (fn [idx err]
                               (str (inc idx) ". [" (name (:code err)) "] " (:message err)))
                             errors)))))
