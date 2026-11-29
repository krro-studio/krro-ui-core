(ns top.kzre.krro.ui.core.core
  "krro-ui-core 公共入口。使用 :as 别名简化重导出，一次引入即可使用所有稳定符号。"
  (:refer-clojure :exclude [ref])
  (:require [top.kzre.krro.core.util.re-export :refer [re-export]]
            [top.kzre.krro.ui.core.bind]
            [top.kzre.krro.ui.core.component]
            [top.kzre.krro.ui.core.diff]
            [top.kzre.krro.ui.core.spec.element]
            [top.kzre.krro.ui.core.protocol :as proto]
            [top.kzre.krro.ui.core.vnode]))

(re-export
  [top.kzre.krro.ui.core.spec.element
   :refer [ref]])

;; ── 协议 ─────────────────────────────────────────────
(def ^:deprecated IVNode proto/IVNode)
(def ^:deprecated IElementFactory proto/IElementFactory)
(def ^:deprecated IRenderer proto/INodePatcher)

;; ── 虚拟节点 ─────────────────────────────────────────
(re-export [top.kzre.krro.ui.core.vnode
            :refer [make-vnode edn->vnode event project-binding frame-param-binding]])

(re-export [top.kzre.krro.ui.core.diff
            :refer [diff!]])

(re-export [top.kzre.krro.ui.core.component
            :refer [reg-component]])