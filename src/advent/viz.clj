(ns advent.viz
  (:require [clojure.math :as math]
            [clojure.set :as set]
            [clojure.string :as str])
  (:import (com.googlecode.lanterna TextCharacter SGR TextColor TextColor$Factory TerminalPosition)
           (com.googlecode.lanterna.graphics TextGraphics)
           (com.googlecode.lanterna.input KeyStroke)
           (com.googlecode.lanterna.screen Screen Screen$RefreshType TerminalScreen VirtualScreen)
           (com.googlecode.lanterna.terminal DefaultTerminalFactory Terminal)
           (com.googlecode.lanterna.terminal.ansi TelnetTerminalServer TelnetTerminal)))

(set! *warn-on-reflection* true)
(defonce !state (atom nil))
(def ^:dynamic ^Screen *screen* nil)
(def ^:dynamic ^Terminal *terminal* nil)
(def ^:dynamic ^Terminal *terminal* nil)
(def ^:dynamic *charmap* nil)
(def ^:dynamic *buf-size* nil)

;;; Colors

(defn color ^TextColor [id]
  (TextColor$Factory/fromString (name id)))

(def default-color (color :default))

(defn parse-rgb [s]
  [(Integer/parseInt (subs s 1 3) 16)
   (Integer/parseInt (subs s 3 5) 16)
   (Integer/parseInt (subs s 5 7) 16)])

(defn rgb-mix
  ([a b] (rgb-mix a b 0.5))
  ([a b frac]
   (let [frac (max 0 (min 1 frac))
         [r1 g1 b1] (parse-rgb a)
         [r2 g2 b2] (parse-rgb b)]
     ;; linear mix
     (format "#%02x%02x%02x"
             (math/round (+ r1 (* frac (- r2 r1))))
             (math/round (+ g1 (* frac (- g2 g1))))
             (math/round (+ b1 (* frac (- b2 b1))))))))

(defn rgb-scale [a b n]
  (map #(rgb-mix a b (/ % n)) (range n)))

(def ->sgr (into {}
                 (map (juxt (comp keyword str/lower-case str) identity))
                 (SGR/values)))

(defn style-array ^SGR/1 [modifiers]
  (into-array SGR (map ->sgr modifiers)))

(def ^SGR/1 empty-style (style-array nil))
(def ^SGR/1 reversed-style (style-array [:reverse]))

;;; Drawing functions

(defn flush-terminal
  ([]
   (when-let [buf (:buf @*charmap*)]
     (flush-terminal buf)
     (swap! *charmap* dissoc :buf)))
  ([charmap]
   (.resetColorAndSGR *terminal*)
   ;; TODO: initial paint maybe has the wrong size?
   (let [y-max (.getRows (.getTerminalSize *terminal*))
         x-max (.getColumns (.getTerminalSize *terminal*))]
     (loop [[current-fg current-bg current-style] [:default :default []]
            [[[y x] [ch fg bg style]] & more] charmap]
       (when y
         (when (and (<= 0 x x-max) (<= 0 y y-max))
           (.setCursorPosition *terminal* x y)
           (when (not= current-fg fg)
             (.setForegroundColor *terminal* (color fg)))
           (when (not= current-bg bg)
             (.setBackgroundColor *terminal* (color bg)))
           (when (not= style current-style)
             (run! #(.disableSGR *terminal* (->sgr %)) (set/difference current-style style))
             (run! #(.enableSGR *terminal* (->sgr %)) (set/difference style current-style)))
           (.putCharacter *terminal* ch))
         (recur [fg bg style] more))))))

(defn draw-screen
  [x y txt fg bg style]
  (let [text-chars (TextCharacter/fromString
                    ^String txt
                    (color fg)
                    (color bg)
                    (if style (style-array style) empty-style))]
    (doseq [[i ch] (map-indexed vector text-chars)]
      (.setCharacter *screen* (+ x i) y ch))))

(defn draw-terminal
  [x y txt fg bg style]
  (if (zero? *buf-size*)
    (do
      (.setCursorPosition *terminal* x y)
      (.resetColorAndSGR *terminal*)
      (when (and fg (not= fg :default))
        (.setForegroundColor *terminal* (color fg)))
      (when (and bg (not= bg :default))
        (.setBackgroundColor *terminal* (color bg)))
      (run! #(.enableSGR *terminal* (->sgr %)) style)
      (.putString *terminal* txt))
    (swap! *charmap* update :buf
           (fn [buf]
             (let [buf' (into (or buf (sorted-map))
                              (map-indexed (fn [idx ch]
                                             [[y (+ idx x)]
                                              [ch fg bg (set style)]]))
                              txt)]
               (if (<= (count buf') *buf-size*)
                 buf'
                 (do
                   (flush-terminal buf')
                   nil)))))))

(defn draw
  "Draws a string with optional :fg color, bg color, and :style seq."
  [x y txt & {:keys [fg bg style] :or {fg :default bg :default}}]
  (let [txt (str txt)]
    (swap! *charmap*
           into
           (map-indexed (fn [idx ch] [[y (+ idx x)] [ch fg bg (set style)]]))
           txt)
    (if *screen*
      (draw-screen x y txt fg bg style)
      (draw-terminal x y txt fg bg style))))

(def top-half-box \u2580)
(def bottom-half-box \u2584)

(defn draw-px
  "Draws a 'pixel' with a color. Pixels are represented with the half box
  character, so they are close to square. Odd `y` values draw the bottom half
  of the box (foreground color), while even square draw the top half
  (background color)."
  [px-x px-y px-color]
  (let [x px-x
        bottom? (odd? px-y)
        y (int (/ px-y 2))
        ;; figure out the existing colors
        [old-ch old-fg old-bg] (@*charmap* [y x] [nil :default :default nil])
        colors (if (= top-half-box old-ch)
                 [old-fg old-bg]
                 [old-bg old-fg])
        ;; swap in the new color
        [top-color bottom-color] (assoc colors (if bottom? 1 0) px-color)]
    (if (and bottom? (= :default top-color))
      ;; if we want to paint the bottom half *without* the top half, we need to
      ;; use the bottom box character
      (draw x y bottom-half-box :fg bottom-color :bg top-color)
      ;; Otherwise we use a top box
      (draw x y top-half-box :fg top-color :bg bottom-color))))

(defn draw-px-2
  [px-x px-y px-color]
  (draw (* 2 px-x)
        px-y
        "  "
        :fg :default
        :bg px-color))

(defn refresh! []
  (if *screen*
    (.refresh *screen*)
    (do
      (flush-terminal)
      (.flush *terminal*))))

(defn full-refresh! []
  (if *screen*
    (.refresh *screen* (Screen$RefreshType/valueOf "COMPLETE"))
    (do
      (.resetColorAndSGR *terminal*)
      (.clearScreen *terminal*)
      (flush-terminal (sort (dissoc @*charmap* :buf)))
      (.flush *terminal*))))

(defn clear []
  (if *screen*
    (do (.clear *screen*)
        (reset! *charmap* {}))
    (if (< (count @*charmap*) 1000)
      (swap! *charmap*
             #(let [new-chars (for [[y x] (keys (dissoc % :buf))]
                                [[y x] [\space :default :default]])]
                {:buf (into (sorted-map) new-chars)}))
      (do
        (reset! *charmap* {})
        (.resetColorAndSGR *terminal*)
        (.clearScreen *terminal*)))))

(defmacro with-state [& body]
  `(when @!state
     (binding [~'*screen* (:screen @!state)
               ~'*terminal* (:terminal @!state)
               ~'*charmap* (:charmap @!state)
               ~'*buf-size* (:buf-size @!state)]
       ~@body)))

(defn draw-frame
  [f]
  (with-state
    (f)
    (refresh!)))

;;; State

(defn ctrl-c? [^KeyStroke k]
  (and (.isCtrlDown k)
       (= \c (.getCharacter k))))

(defn stop! []
  (when-let [{:keys [server terminal screen event-thread]} @!state]
    (Thread/.interrupt event-thread)
    (if screen
      (Screen/.stopScreen screen)
      (Terminal/.exitPrivateMode terminal))
    (when server
      (TelnetTerminal/.close terminal)
      (TelnetTerminalServer/.close server))
    (reset! !state nil)))

(defn event-loop [^Terminal terminal ^VirtualScreen screen]
  (letfn [(scroll [x y]
            (println :scroll x y)
            (when-not (:pos @!state)
              (swap! !state assoc :pos (TerminalPosition. 0 0)))
            (->> (swap! !state update :pos #(TerminalPosition/.withRelative % x y))
                 (:pos)
                 (.setViewportTopLeft screen))
            (.refresh screen))
          (quit []
            (stop!)
            (when-not (:repl? @!state)
              (System/exit 0)))]
    (while (not (Thread/.isInterrupted (Thread/currentThread)))
      (let [k (.readInput terminal)]
        (cond
          (ctrl-c? k)
          (do (println "Received Ctrl-C: stopping terminal and server")
              (quit))
          (not (or (.isAltDown k) (.isShiftDown k) (.isCtrlDown k)))
          ;; TODO: scroll virtual screen? this seems to not work that well?
          (case (.getCharacter k)
            \h (scroll -1 0)
            \j (scroll 0 1)
            \k (scroll 0 -1)
            \l (scroll 1 0)
            \q (quit)
            \r (with-state (full-refresh!))
            nil))))))

(defn start!
  [& {:keys [port repl? use-screen? buf-size]
      :or {port 1234
           repl? (empty? *command-line-args*)
           use-screen? false
           buf-size 500}}]
  (when-not @!state
    (when repl?
      (println "Waiting for connection on port" port))
    (let [server (when repl?
                   (TelnetTerminalServer. port))
          terminal (if repl?
                     (.acceptConnection server)
                     (.createTerminal (DefaultTerminalFactory.)))
          screen (when use-screen?
                   (TerminalScreen. terminal))
          event-thread (doto (Thread. #(event-loop terminal screen))
                         (.start))]
      (when repl?
        (println "... client connected"))
      (if use-screen?
        (do
          (Screen/.setCursorPosition screen nil) ; hide
          (Screen/.startScreen screen))
        (do
          (Terminal/.enterPrivateMode terminal)
          (Terminal/.setCursorVisible terminal false)
          (Terminal/.addResizeListener terminal
                                       (proxy [com.googlecode.lanterna.terminal.TerminalResizeListener] []
                                         (onResized [_ _]
                                           (with-state (full-refresh!)))))))
      (reset! !state {:repl? repl?
                      :server server
                      :terminal terminal
                      :screen screen
                      :event-thread event-thread
                      :charmap (atom {})
                      :buf-size buf-size}))))

(defn join-event-thread []
  (when-let [{:keys [event-thread]} @!state]
    (Thread/.join event-thread)))

(defmacro run-viz [& [opts & body]]
  (let [opts (when (map? opts) opts)
        body (cond->> body
               (not (map? opts)) (cons opts))]
    `(try
       (start!)
       (draw-frame (fn [] (clear) ~@body))
       (when-not (:repl? @!state)
         (join-event-thread))
       (finally
         (when-not (:repl? @!state)
           (stop!))))))

(comment

  ;; run
  (start!)
  (stop!)
  ;; and then in another terminal
  ;; telnet localhost 1234

  ;; then start drawing!
  (draw-frame #(draw 0 0 "hello world!"))
  (draw-frame #(draw 20 5 "hello world!"))
  (draw-frame #(draw 10 10 "hello world!"))
  (.refresh (:screen @!state) (Screen$RefreshType/valueOf "COMPLETE"))
  (draw-frame #(clear)))

;; clojure -X advent.viz/demo
(defn demo [_args]
  (run-viz
   (doseq [x (range 100)
           y (range 100)]
     (draw-px x y :green))
   (doseq [[y style] (map-indexed vector (keys ->sgr))]
     (draw 10 (+ (* 2 y) 10)
           (str "hello! (" style ")")
           :style #{style}))))
