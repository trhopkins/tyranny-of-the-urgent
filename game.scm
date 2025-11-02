;;; Copyright (C) 2025 Travis Reid Hopkins <trh.foss@protonmail.com>
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;;    http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.

(use-modules (dom canvas)
             (dom document)
             (dom element)
             (dom event)
             (dom image)
             (dom media)
             (dom window)
             (hoot ffi)
             (hoot hashtables)
             (ice-9 match)
             (math)
             (math rect)
             (math vector)
             (srfi srfi-9))

;;; TYPES

(define-record-type <ball>
  (make-ball velocity hitbox)
  ball?
  (velocity ball-velocity)
  (hitbox ball-hitbox))

(define-record-type <level>
  (make-level state ball)
  level?
  (state level-state set-level-state!) ; play, pause
  (ball level-ball))

;;; ASSETS

(define image:ball (make-image "assets/images/ball.png"))

;;; CONSTANTS

(define game-width 640.0)
(define game-height 480.0)
(define ball-width 22.0)
(define ball-height 22.0)

(define (make-level-1)
  (make-level
   'play
   (make-ball (vec2 5.0 2.5)
	      (make-rect (/ game-width 2.0)
			 (/ game-height 2.0)
			 ball-height
			 ball-width))))

(define *level* (make-level-1))

(define *paused-level* *level*)

;;; GAME STATE

(define (play! level)
  (set-level-state! level 'play))

(define (pause! level)
  (set! *paused-level* level)
  (set-level-state! level 'pause))

(define (reflect-ball! ball dir)
  (let ((v (ball-velocity ball)))
    (when (eq? dir 'x) (set-vec2-x! v (- (vec2-x v))))
    (when (eq? dir 'y) (set-vec2-y! v (- (vec2-y v))))))

(define (collide-ball! ball hitbox)
  (let ((b-hb (ball-hitbox ball))) ; save some typing
    (and (rect-intersects? b-hb hitbox)
	 (let ((overlap (rect-clip b-hb hitbox)))
           ;; Resolve collision by adjusting the ball's position the
           ;; minimum amount along the X or Y axis.
           (if (< (rect-width overlap) (rect-height overlap))
               (begin
                 (reflect-ball! ball 'x)
                 (if (= (rect-x b-hb) (rect-x overlap))
                     (set-rect-x! b-hb (+ (rect-x b-hb) (rect-width overlap)))
                     (set-rect-x! b-hb (- (rect-x b-hb) (rect-width overlap)))))
               (begin
                 (reflect-ball! ball 'y)
                 (if (= (rect-y b-hb) (rect-y overlap))
                     (set-rect-y! b-hb (+ (rect-y b-hb) (rect-height overlap)))
                     (set-rect-y! b-hb (- (rect-y b-hb) (rect-height overlap))))))))))

(define dt (/ 1000.0 60.0)) ; refresh rate of 60Hz
(define (update)
  (match (level-state *level*)
    ('play
     ;; get ball info
     (let* ((b (level-ball *level*))
	    (b-vel (ball-velocity b))
	    (b-hb (ball-hitbox b)))
       
       ;; move ball
       (set-rect-x! b-hb (+ (rect-x b-hb) (vec2-x b-vel)))
       (set-rect-y! b-hb (+ (rect-y b-hb) (vec2-y b-vel)))

       ;; wall/ball collision
       (cond
	((< (rect-x b-hb) 0.0)		; left wall
	 (set-rect-x! b-hb 0.0)
	 (reflect-ball! b 'x))

	((> (+ (rect-x b-hb) (rect-width b-hb)) game-width) ; right wall
	 (set-rect-x! b-hb (- game-width (rect-width b-hb)))
	 (reflect-ball! b 'x))

	((< (rect-y b-hb) 0.0)		; ceiling
	 (set-rect-y! b-hb 0.0)
	 (reflect-ball! b 'y))

	((> (+ (rect-y b-hb) (rect-height b-hb)) game-height) ; floor
	 (set-rect-y! b-hb (- game-height (rect-height b-hb)))
	 (reflect-ball! b 'y)))))
    (_ #t))
  (timeout update-callback dt))
(define update-callback (procedure->external update))

;;; RENDERING

(define (draw prev-time)
  (let ((b (level-ball *level*)))
    (match (level-state *level*)
      ('play
       (set-fill-color! context "#ffffff")
       (fill-rect context 0 0 game-width game-height)
       (draw-image context image:ball
		   0.0 0.0
		   ball-width ball-height
		   (rect-x (ball-hitbox b)) (rect-y (ball-hitbox b))
		   ball-width ball-height))
      ('pause
       (set-fill-color! context "#000000")
       (set-font! context "bold 24px monospace")
       (set-text-align! context "center")
       (fill-text context "PAUSED" (/ game-width 2.0) (/ game-height 2.0)))
      (_ #t)))
  (request-animation-frame draw-callback))
(define draw-callback (procedure->external draw))

;;; INPUT

;; https://developer.mozilla.org/en-US/docs/Web/API/UI_Events/Keyboard_event_key_values
(define key:left "ArrowLeft")
(define key:right "ArrowRight")
(define key:up "ArrowUp")
(define key:down "ArrowDown")
(define key:escape "Escape")

(define (on-key-down event)
  (let ((key (keyboard-event-code event))
	(v (ball-velocity (level-ball *level*))))
    (match (level-state *level*)
      ('play
       (cond
	((string=? key key:left)
	 (set-vec2-x! v (- (abs (vec2-x v)))))
	((string=? key key:right)
	 (set-vec2-x! v (abs (vec2-x v))))
	((string=? key key:up)
	 (set-vec2-y! v (- (abs (vec2-y v)))))
	((string=? key key:down)
	 (set-vec2-y! v (abs (vec2-y v))))
	((string=? key key:escape)
	 (pause! *level*))))
      ('pause
       (cond
	((string=? key key:escape)
	 (play! *paused-level*))))
      (_ #t))))

(define (on-key-up event) ; currently unused
  (let ((key (keyboard-event-code event)))
    (match (level-state *level*)
      (_ #t))))

;;; CANVAS

(define canvas (get-element-by-id "canvas"))
(define context (get-context canvas "2d"))
(set-element-width! canvas (inexact->exact game-width))
(set-element-height! canvas (inexact->exact game-height))

;;; EVENT LOOP

(add-event-listener! (current-document) "keydown"
		     (procedure->external on-key-down))
(add-event-listener! (current-document) "keyup"
		     (procedure->external on-key-up))
(request-animation-frame draw-callback)
(timeout update-callback dt)
