(ns top.kzre.krro.ui.core.spec.stylesheet
  "样式表 EDN 描述规范。"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.string :as str])
  (:import (java.io File PushbackReader)
           (java.net URI)
           (java.nio.file Paths)))

;; ── 基础类型（不变） ──────────────────────────────────
(s/def ::selector (s/or :str string? :kw keyword?))

(s/def ::style-value
  (s/or :str string?
        :num number?
        :kw  keyword?
        :vec (s/coll-of ::style-value :kind vector?)))

(s/def ::import string?)
(s/def ::styles (s/map-of keyword? ::style-value))
(s/def ::bindings (s/map-of keyword? any?))

(s/def ::rules
  (s/and vector?
         (s/cat :selector ::selector
                :styles   ::styles
                :children (s/* ::rules))))

(s/def ::stylesheet-item
  (s/or :bindings ::bindings
        :rules    ::rules
        :import   ::import))

(s/def ::stylesheet (s/coll-of ::stylesheet-item :kind vector?))

;; ── 资源位置（统一使用 java.net.URI） ─────────────────────
(defn- canonical-uri
  "把 URI 归一化为可比较、可去重的形式：

   - scheme 小写
   - opaque URI（如 classpath:foo）转层级 URI
   - path 强制带前导 /，并消除 . 和 .. 段
   - 丢弃 authority / query / fragment
     （file://localhost/x 与 file:///x 归一）"
  [^URI uri]
  (let [scheme (some-> (.getScheme uri) str/lower-case)
        raw    (if (.isOpaque uri)
                 (.getSchemeSpecificPart uri)
                 (or (.getPath (.normalize uri)) ""))
        path   (str "/" (str/replace raw #"^/+" ""))]
    (URI. scheme nil path nil nil)))

(defn ->uri
  "把顶层路径字符串解析为规范 java.net.URI。

   - \"classpath://a/b.edn\"、\"classpath:/a/b.edn\"、\"classpath:a/b.edn\"
     都归一为 classpath:/a/b.edn
   - \"file:///a/b.edn\" 保留 file scheme，path 归一
   - 其他按文件系统路径（相对 CWD）转为绝对 file URI"
  [^String s]
  (canonical-uri
    (cond
      (str/starts-with? s "classpath:")
      (let [rest-str (subs s (count "classpath:"))
            p        (str/replace rest-str #"^/+" "")]
        (URI. "classpath" nil (str "/" p) nil nil))

      (str/starts-with? s "file:")
      (URI/create s)

      :else
      (.toUri (Paths/get s (make-array String 0))))))

(defn- resolve-uri
  "在 base 下解析 import 引用 ref（字符串）。

   - ref 带 classpath:/file: scheme → 视为绝对引用，->uri 归一
   - 否则视为相对 base 的路径，用 URI.resolve 解析后归一"
  [^URI base ^String ref]
  (cond
    (or (str/starts-with? ref "classpath:")
        (str/starts-with? ref "file:"))
    (->uri ref)

    (nil? base)
    (throw (ex-info "Cannot resolve relative URI without base"
                    {:ref ref}))

    :else
    (canonical-uri (.resolve base ref))))

(defn- uri->resource
  [^URI uri]
  (case (.getScheme uri)
    "file"
    (File. uri)

    "classpath"
    (let [path (.getPath uri)                               ; 已带前导 /
          path (subs path 1)]
      (or (io/resource path)
          (throw (ex-info "Classpath resource not found" {:uri (str uri)}))))

    (throw (ex-info "Unsupported URI scheme"
                    {:uri (str uri) :scheme (.getScheme uri)}))))

;; ── 加载 ──────────────────────────────────

(defn load-stylesheet-edn
  "加载 EDN 资源。location 可为字符串或 java.net.URI。
   内部一律归一到 canonical URI，保证 loaded / in-progress 的 key 一致。"
  [location]
  (let [uri (canonical-uri (if (instance? URI location)
                             location
                             (->uri (str location))))
        res (uri->resource uri)
        forms (with-open [rdr (PushbackReader. (io/reader res))]
                (let [eof  (Object.)
                      step (fn step [acc]
                             (let [form (edn/read {:eof eof} rdr)]
                               (if (identical? form eof)
                                 acc
                                 (recur (conj acc form)))))]
                  (step [])))]
    (case (count forms)
      0 (throw (ex-info "Empty stylesheet file" {:uri (str uri)}))
      1 (first forms)
      (do
        (when-not (every? vector? forms)
          (throw (ex-info "Multiple forms in stylesheet must all be vectors"
                          {:uri (str uri) :form-count (count forms)})))
        (vec (mapcat identity forms))))))

;; ── import 展开 ──────────────────────────────────

(defn- expand-imports*
  [items base-uri loaded in-progress]
  (reduce
    (fn [[acc loaded] item]
      (if (string? item)
        (let [import-uri (resolve-uri base-uri item)]   ; 已 canonical
          (cond
            (contains? in-progress import-uri)
            (throw (ex-info "Cyclic import detected"
                            {:uri (str import-uri)}))

            (contains? loaded import-uri)
            [acc loaded]

            :else
            (let [imported (load-stylesheet-edn import-uri)]
              (when-not (vector? imported)
                (throw (ex-info "Imported stylesheet must be a vector"
                                {:uri (str import-uri) :value imported})))
              (let [[expanded loaded']
                    (expand-imports* imported
                                     import-uri
                                     loaded
                                     (conj in-progress import-uri))]
                [(into acc expanded) (conj loaded' import-uri)]))))
        [(conj acc item) loaded]))
    [[] loaded]
    items))

(defn expand-imports
  "递归展开样式表中的 import 项。

   单 arity：返回展开后的纯数据 vector（不含字符串 import）。

   双 arity：opts 支持
     :base-uri    — 解析相对 import 的 base URI（默认 nil，相对 CWD）
     :loaded      — 已展开 URI 集合（跨多次调用去重，默认 #{}）
     :in-progress — 已进入但未完成的 URI 集合（循环检测，默认 #{}）
   返回 [expanded-items loaded-uris]。"
  ([items]
   (first (expand-imports* items nil #{} #{})))
  ([items {:keys [base-uri loaded in-progress]
           :or {loaded #{} in-progress #{}}}]
   (expand-imports* items base-uri loaded in-progress)))

;; ── 解析（保持不变） ──────────────────────────────────

(defn- parse-rule
  "将 Hiccup 风格的规则向量（[selector styles & children]）解析为内部 map。"
  [[selector styles & children]]
  {:selector (name selector)
   :styles   styles
   :children (mapv parse-rule children)})

(defn parse-stylesheet
  "解析展开后的样式表列表，返回 {:bindings, :rules}。

   入口处用 ::stylesheet spec 校验整个输入；非法输入抛出带
   :explain（s/explain-data 结果）的 ex-info。
   若输入中仍残留 import 字符串，则提示先调用 expand-imports。"
  [items]
  (when-not (sequential? items)
    (throw (ex-info "Stylesheet must be a sequential collection"
                    {:value items})))
  (let [items (vec items)]
    (when-not (s/valid? ::stylesheet items)
      (throw (ex-info "Invalid stylesheet"
                      {:explain (s/explain-data ::stylesheet items)})))
    (loop [bindings  {}
           rules     []
           idx       0
           remaining items]
      (if (empty? remaining)
        {:bindings bindings :rules rules}
        (let [item (first remaining)]
          (cond
            (map? item)
            (recur (merge bindings item) rules (inc idx) (rest remaining))

            (vector? item)
            (recur bindings (conj rules (parse-rule item)) (inc idx) (rest remaining))

            (string? item)
            (throw (ex-info "Unexpanded import; call expand-imports first"
                            {:index idx :import item}))

            :else
            (throw (ex-info "Invalid stylesheet item"
                            {:index idx :item item}))))))))

;; ── 变量解析（保持不变） ──────────────────────────────────

(defn resolve-values
  "递归将样式值中的关键字变量替换为 bindings 中的实际值。

   绑定值本身若仍为关键字（即变量指向变量），会继续递归解析；
   若形成循环引用则抛出 ex-info。

   默认宽松：未绑定的 keyword 原样保留（视为字面量）。
   传入 {:strict? true} 时，未绑定的 keyword 会抛出 ex-info。
   显式绑定为 nil 的关键字在严格模式下不会报错。"
  ([bindings value] (resolve-values bindings value {}))
  ([bindings value {:keys [strict?] :as opts}]
   (cond
     (map? value)
     (into {} (map (fn [[k v]] [k (resolve-values bindings v opts)]) value))

     (vector? value)
     (mapv #(resolve-values bindings % opts) value)

     (set? value)
     (into #{} (map #(resolve-values bindings % opts)) value)

     (keyword? value)
     (if (contains? bindings value)
       (let [bound (get bindings value)]
         (if (keyword? bound)
           ;; 变量指向另一个变量：递归解析，同时检测循环
           (let [seen (or (:seen opts) #{})]
             (when (contains? seen value)
               (throw (ex-info "Cyclic variable reference"
                               {:var   value
                                :chain (conj seen value)})))
             (resolve-values bindings bound
                             (update opts :seen (fnil conj #{}) value)))
           ;; 普通绑定值直接返回（nil 也走这里）
           bound))
       (if strict?
         (throw (ex-info "Unresolved variable"
                         {:var value :known (set (keys bindings))}))
         value))

     :else value)))