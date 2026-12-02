(ns top.kzre.krro.ui.core.spec.popup
  "弹出的浮层， windows 级别的上下文数据"
  (:require
   [top.kzre.krro.core.context :as context]))

;; 弹出层管理协议
(defprotocol IPopupManager
  (open [_ params] "打开popup, 返回不透明句柄")
  (close [_ handle params] "关闭popup")
  (close-all [_ params] "关闭所有popup")
  (open? [_ handle params] "查询窗口打开状态"))

;; 具体ui的实现层覆盖实现
(def ^:dynamic *popup-manager-factory* nil)

(defn install! [factory]
  (alter-var-root #'*popup-manager-factory* (constantly factory)))

(def ^:private popup-manager-key* ::popup-manager)

(defn- ensure-popup-manager
  [win]
  (context/ensure-param!
    win popup-manager-key*
    (fn [] (*popup-manager-factory* win))))

(defn open! [win params]
  (open (ensure-popup-manager win) params))

(defn close! [win handle params]
  (close (ensure-popup-manager win) handle params))

(defn close-all! [win params]
  (close-all (ensure-popup-manager win) params))

(defn popup-open? [win handle params]
  (open? (ensure-popup-manager win) handle params))