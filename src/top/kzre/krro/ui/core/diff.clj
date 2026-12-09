(ns top.kzre.krro.ui.core.diff
  "平台无关的虚拟 DOM 增量更新引擎。"
  (:require
    [top.kzre.krro.ui.core.component :as component]
    [top.kzre.krro.ui.core.protocol :as proto]
    [top.kzre.krro.ui.core.vnode :as vnode]))

;; ═══════════════════════════════════ 辅助函数（不变） ═══

(defn- effective-key [vnode]
  (or (proto/node-key vnode) (proto/node-id vnode)))

(defn- identity-key
  "vnode 的稳定身份键。

   组件渲染结果上带有 :component-key（原始组件 vnode 的 effective-key），
   优先使用它——这样组件的外层匹配由组件自身的 key/id 决定，
   而不是被渲染根节点的 key/id 干扰。
   非组件节点（:component-key 为 nil）回退到 effective-key。

   注：edn->vnode 总是给节点分配非 nil 的 id，因此组件 vnode 的
   effective-key 不可能为 nil，这里用 or 是安全的。"
  [vnode]
  (or (:component-key vnode) (effective-key vnode)))

(defn- invoke-mounted [vnode context]
  (when-let [on-mount (:on-mount (proto/node-hooks vnode))]
    (on-mount vnode context)))

(defn- invoke-updated [element vnode old-vnode]
  (when-let [on-update (:on-update (proto/node-hooks vnode))]
    (on-update element old-vnode vnode)))

(defn- invoke-unmounted [vnode]
  (when-let [on-unmount (:on-unmount (proto/node-hooks vnode))]
    (on-unmount vnode)))

(defn- update-properties
  [factory element old-props new-props context]
  (when (not= old-props new-props)
    (proto/update-properties factory element old-props new-props context)))

;; ═══════════════════════════════════ 核心补丁 ═════════

(declare patch-children)

(defn- resolve-instances
  "返回 [unnamed-instances named-instances].
  差别是 unnamed 会随着匹配消耗个数，named 只要 name 对上就会匹配上.
  不会进行消耗."
  [comp-vnode]
  (let [[unnamed named]
        (reduce
          (fn [[unnamed-acc named-acc]
               child-node]
            (if (= :instance (proto/node-type child-node))
              (if-let [inst-name (:name (proto/node-props child-node))]
                [unnamed-acc (assoc named-acc inst-name child-node)]
                [(conj unnamed-acc child-node) named-acc])
              [unnamed-acc named-acc]))
          [[] {}]
          (proto/node-children comp-vnode))]
    (if (or (seq unnamed)
            (seq named))
      [unnamed named]
      nil)))

(defn- merge-injected-props
  "template 提供默认属性，instance 覆盖；:name 是匹配键，不进入最终节点。"
  [template-props instance-props]
  (-> (merge template-props instance-props)
      (dissoc :name)))

(defn- inject-instance
  "用 instance 替换 template 占位，合并属性（instance 优先）。"
  [template-node instance]
  (assoc instance
    :props (merge-injected-props (proto/node-props template-node)
                                 (proto/node-props instance))))

(defn- template-inject
  "把模板实例注入组件模板中。

  语义（与 CSS template instance / shadow slot 一致）：
   - `<template name=\"x\">` 使用 named 中名称为 `x` 的实例替换；
     named 实例是非消耗性的，可被多处模板复用。
   - `<template>`（无 name）按出现顺序依次使用 unnamed 实例替换；
     unnamed 实例是消耗性的，一个实例只填充一个位置。
   - 无匹配实例时，展开 template 的 fallback 子节点（若存在），
     否则移除该 template 占位（返回 nil，交由上层 remove nil? 处理）。"
  [rendered-vnode [unnamed named]]
  (let [remaining (atom (vec unnamed))          ; unnamed 是消耗性队列
        inject
        (fn inject [node]
          (if (= :template (proto/node-type node))
            (let [nm       (:name (proto/node-props node))
                  fallback (fn []
                             (let [children (seq (proto/node-children node))]
                               (when children
                                 (assoc node :children
                                             (mapv inject children)))))]
              (if nm
                ;; named：不消耗，直接取，多处可共享同一实例
                (if-let [inst (get named nm)]
                  (inject-instance node inst)
                  (fallback))
                ;; unnamed：按顺序消耗一个
                (if (seq @remaining)
                  (let [inst (first @remaining)]
                    (swap! remaining subvec 1)
                    (inject-instance node inst))
                  (fallback))))
            ;; 非 template：递归处理子节点
            (let [children (proto/node-children node)]
              (if (seq children)
                (assoc node :children (mapv inject children))
                node))))]
    (inject rendered-vnode)))

(defn- resolve-template
  "template标签解析"
  [rendered-vnode comp-vnode]
  ;; 有序的找出所有模板标记，得递归才行
  (if-let [insts (resolve-instances comp-vnode)]
    ;; 存在实例注入
    (template-inject rendered-vnode insts)
    rendered-vnode))

(defn- resolve-component
  "解析组件。返回组件渲染结果（带 :render-fn/:component/:component-key），
   非组件 vnode 原样返回。

   短路：如果 new-vnode 已经是渲染结果（带 :render-fn），直接返回，
   避免 diff! 与 patch-internal 双重调用时重复渲染。"
  [old-vnode new-vnode context component-mounted-hooks-atom]
  (if (:render-fn new-vnode)
    new-vnode
    (let [node-type (proto/node-type new-vnode)]
      (if-let [{:keys [factory]} (component/get-component node-type)]
        (if (and old-vnode new-vnode
                 ;; 存在旧的渲染
                 (:render-fn old-vnode)
                 ;; 组件类型相同
                 (= (:component old-vnode)
                    (proto/node-type new-vnode))
                 ;; 组件身份相同：旧侧是上次渲染结果，用 identity-key 取组件身份；
                 ;; 新侧是原始组件 vnode，用 effective-key。
                 (= (identity-key old-vnode)
                    (effective-key new-vnode)))
          ;; ── 复用：闭包状态、钩子、element 全部继承自旧 vnode ──
          (let [{:keys [render-fn]}  old-vnode
                props   (proto/node-props new-vnode)]
            (-> (render-fn old-vnode props)
                (merge (select-keys
                         old-vnode
                         [:element
                          :render-fn
                          :component]))))
          ;; ── 新建：调用工厂，创建状态和钩子 ──
          (let [node-id    (proto/node-id new-vnode)
                init-props (proto/node-props new-vnode)
                ;; 组件身份 = 原始组件 vnode 的 effective-key（key 优先，其次 id 路径），
                ;; 闭包捕获后每次渲染都钉在渲染结果上，供外层跨位置匹配使用。
                comp-key   (effective-key new-vnode)
                {:keys [render on-mount on-unmount]} (factory init-props)
                render-fn
                (fn [old-node props]
                  (let [rendered-node (-> (render props context)
                                          (vnode/edn->vnode node-id)
                                          ;; 模板解析
                                          (resolve-template new-vnode))

                        ;; 递归解析组件，如果组件的根套着另外一个组件
                        node' (resolve-component
                                old-node rendered-node context
                                component-mounted-hooks-atom)]
                    (when on-unmount
                      (proto/set-hook! node' :on-unmount on-unmount))
                    ;; 把组件身份钉在渲染结果上；嵌套时外层覆盖内层，外层身份优先
                    (assoc node' :component-key comp-key)))

                vnode (render-fn old-vnode init-props)]
            ;; 不保证组件间，嵌套组件 on-mount 的顺序
            (when on-mount
              (swap! component-mounted-hooks-atom
                     conj {:on-mount on-mount
                           ;; 用展开前的vnode
                           :vnode old-vnode}))
            (assoc vnode :render-fn render-fn
                         :component node-type)))
        ;; 不是组件
        new-vnode))))


(defn- patch-internal
  [factory renderer context parent-el old-vnode new-vnode component-mounted-hooks-atom]
  (let [new-vnode (resolve-component old-vnode new-vnode context component-mounted-hooks-atom)
        old-type (proto/node-type old-vnode)
        new-type (proto/node-type new-vnode)
        ;; 旧侧可能是上次的渲染结果，新侧是本次渲染结果，统一用 identity-key
        old-key  (identity-key old-vnode)
        new-key  (identity-key new-vnode)
        same-key? (if (and (nil? old-key) (nil? new-key))
                    true
                    (= old-key new-key))]
    (if (or (not= old-type new-type)
            (not same-key?)
            (nil? (proto/node-element old-vnode)))
      ;; 替换
      (let [old-el (proto/node-element old-vnode)
            new-el (proto/create-element factory new-vnode context)]
        ;; 直接使用协议替换，不再需要 replace-child 辅助函数
        (proto/replace-child renderer parent-el old-el new-el)
        (proto/destroy-element factory old-vnode context)
        (let [new-node (assoc new-vnode :element new-el)]
          (invoke-mounted new-node context)
          (let [updated-children (patch-children factory renderer context new-el
                                                 [] (proto/node-children new-node)
                                                 component-mounted-hooks-atom)]
            (assoc new-node :children updated-children))))
      ;; 复用
      (let [element (proto/node-element old-vnode)
            new-node (assoc new-vnode
                       :id (proto/node-id old-vnode)
                       :element element)]
        (update-properties factory element old-vnode new-node context)
        (invoke-updated element old-vnode new-node)
        (let [updated-children (patch-children factory renderer context element
                                               (proto/node-children old-vnode)
                                               (proto/node-children new-node)
                                               component-mounted-hooks-atom)]
          (assoc new-node :children updated-children))))))

;; ═══════════════════════════════════ patch-children 返回新子节点向量 ═════

(defn- patch-children
  [factory renderer context parent-el old-children new-children component-mounted-hooks-atom]
  (let [old-children (vec (remove nil? old-children))
        new-children (vec (remove nil? new-children))
        ;; 旧侧可能是渲染结果（组件带 :component-key），用 identity-key 建索引，
        ;; 与下方对 new-child 的 identity-key 查询保持同一语义，实现跨位置复用。
        old-key-map (reduce (fn [m c]
                              (if-let [k (identity-key c)]
                                (assoc m k c)
                                m))
                            {} old-children)
        old-index (atom 0)
        old-list (atom old-children)
        key-map (atom old-key-map)
        new-list (volatile! (transient []))]
    ;; 第一遍：创建/更新/删除，不移动
    (doseq [new-idx (range (count new-children))]
      (let [new-child (nth new-children new-idx)
            ;; new-child 是原始 vnode：组件的 identity-key 即其 effective-key（组件 key/id）
            new-key (identity-key new-child)
            matched (when new-key (get @key-map new-key))]
        (if matched
          (let [current-pos (.indexOf @old-list matched)]
            (swap! old-list #(vec (concat (subvec % 0 current-pos) (subvec % (inc current-pos)))))
            (swap! key-map dissoc new-key)
            (when (< current-pos @old-index) (swap! old-index dec))
            (vswap! new-list conj! (patch-internal factory renderer context parent-el matched new-child
                                                   component-mounted-hooks-atom)))
          (if (< @old-index (count @old-list))
            (let [old-child (nth @old-list @old-index)]
              (swap! old-index inc)
              (when-let [k (identity-key old-child)]
                (swap! key-map dissoc k))
              (vswap! new-list conj! (patch-internal factory renderer context parent-el old-child new-child
                                                     component-mounted-hooks-atom)))
            (let [new-el (proto/create-element factory new-child context)]
              ;; 追加新节点（后续排序）
              (proto/append-child renderer parent-el new-el)
              (let [new-child (assoc new-child :element new-el)]
                (invoke-mounted new-child context)
                (let [updated (assoc new-child :children
                                               (patch-children factory renderer context new-el
                                                               [] (proto/node-children new-child)
                                                               component-mounted-hooks-atom))]
                  (vswap! new-list conj! updated))))))))
    ;; 删除剩余的旧节点
    (doseq [i (range @old-index (count @old-list))]
      (let [old-child (nth @old-list i)
            old-el (proto/node-element old-child)]
        (when old-el
          (invoke-unmounted old-child)
          (proto/remove-child renderer parent-el old-el)
          (proto/destroy-element factory old-child context))))
    ;; 第二遍：统一排序（根据 final-list 的顺序移动每个节点到正确位置）
    (let [final-list (persistent! @new-list)]
      (doseq [i (range (count final-list))]
        (when-let [el (proto/node-element (nth final-list i))]
          (proto/move-child renderer parent-el el i)))
      final-list)))

;; ═══════════════════════════════════ 入口 diff! ═════════
(defn diff-vnode
  [factory renderer context root-element
   old-vnode new-vnode
   component-mounted-hooks-atom]
  (if (nil? old-vnode)
    ;; 首次渲染
    (let [new-el (proto/create-element factory new-vnode context)
          new-vnode (assoc new-vnode :element new-el)]
      (proto/append-child renderer root-element new-el)
      (invoke-mounted new-vnode context)
      (let [children (patch-children factory renderer context new-el
                                     [] (proto/node-children new-vnode)
                                     component-mounted-hooks-atom)]
        (assoc new-vnode :children children)))
    ;; 增量更新
    (if (= (proto/node-type old-vnode) (proto/node-type new-vnode))
      (let [result (patch-internal factory renderer context root-element
                                   old-vnode new-vnode
                                   component-mounted-hooks-atom)]
        result)
      ;; 根节点类型不同，完全替换
      (let [new-el (proto/create-element factory new-vnode context)
            old-el (proto/node-element old-vnode)]
        (when old-el
          (proto/remove-child renderer root-element old-el))
        (proto/append-child renderer root-element new-el)
        (let [new-vnode (assoc new-vnode :element new-el)]
          (invoke-mounted new-vnode context)
          (let [children (patch-children factory renderer context new-el
                                         [] (proto/node-children new-vnode)
                                         component-mounted-hooks-atom)]
            (assoc new-vnode :children children)))))))

(defn- invoke-component-mounted [component-mounted-hooks context]
  (doseq [{:keys [vnode on-mount]} component-mounted-hooks]
    (on-mount vnode context)))

(defn diff!
  [factory renderer context root-element old-vnode new-vnode]
  (let [component-mounted-hooks-atom (atom #{})
        resolved-vnode (resolve-component old-vnode new-vnode context component-mounted-hooks-atom)
        diffed-vnode (diff-vnode factory renderer context
                                 root-element
                                 old-vnode resolved-vnode
                                 component-mounted-hooks-atom)]
    (invoke-component-mounted @component-mounted-hooks-atom context)
    diffed-vnode))