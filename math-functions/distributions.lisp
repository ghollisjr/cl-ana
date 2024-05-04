;;;; cl-ana is a Common Lisp data analysis library.
;;;; Copyright 2013, 2014 Gary Hollis
;;;;
;;;; This file is part of cl-ana.
;;;;
;;;; cl-ana is free software: you can redistribute it and/or modify it
;;;; under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; cl-ana is distributed in the hope that it will be useful, but
;;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;;; General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with cl-ana.  If not, see <http://www.gnu.org/licenses/>.
;;;;
;;;; You may contact Gary Hollis (me!) via email at
;;;; ghollisjr@gmail.com

(in-package :cl-ana.math-functions)

(defmath erf (x)
  (:documentation "the error function")
  (:method ((x number))
    (gsll:erf (->double-float x))))

(defmath normal-pdf (x)
  (:documentation "Standard normal probability density function")
  (:method ((x number))
    (/ (exp (/ (- (* x x))
               2))
       (sqrt (* 2
                pi)))))

(defmath normal-cdf (x)
  (:documentation "Standard normal cumulative density function")
  (:method ((x number))
    (gsll:gaussian-p (->double-float x) 1d0)))

(defmath normal-cdf-inv (x)
  (:documentation "Inverse of normal CDF")
  (:method ((x number))
    (gsll:gaussian-pinv (->double-float x) 1d0)))

(defmath uniform-cdf (x lo hi)
  (:documentation "CDF of uniform distribution between lo and hi.")
  (:method ((x number) (lo number) (hi number))
    (cond
      ((< x lo)
       0)
      ((> x hi)
       1)
      (t
       (/ (- x lo)
          (- hi lo))))))
(defmath uniform-cdf-inv (x lo hi)
  (:documentation "Inverse CDF of uniform distribution between lo and hi.  Assumes x
is between 0 and 1.")
  (:method ((x number) (lo number) (hi number))
    (+ lo
       (* x (- hi lo)))))

(defmath binomial-pdf (n p x)
  (:documentation "Binomial probability function.  Technically not a distribution function, but using -pdf ending for consistancy.")
  (:method ((n number) (p number) (x number))
    (* (binomial n x)
       (expt p x)
       (expt (- 1d0 p) (- n x)))))

(defmath binomial-pdf-inv (n p prob)
  (:documentation "Inverse probability function for binomial distribution.  Returns 2 x values (possibly same) that give the closest result.")
  (:method ((n number) (p number) (prob number))
    (values
     (let ((result nil)
           (mindiff nil))
       (loop
         for i to (floor n 2)
         for diff = (abs (- (binomial-pdf n p i)
                            prob))
         when (or (not result)
                  (< diff mindiff))
           do
              (setf result i)
              (setf mindiff diff)
         finally (return result)))
     (let ((result nil)
           (mindiff nil))
       (loop
         for i from (ceiling n 2) to n
         for diff = (abs (- (binomial-pdf n p i)
                            prob))
         when (or (not result)
                  (< diff mindiff))
           do (setf result i)
              (setf mindiff diff)
         finally (return result))))))

(defmath binomial-cdf (n p x)
  (:documentation "Cumulative binomial probability function.  Sum includes x
term. Technically not a distribution function, but using -cdf ending
for consistency.")
  (:method ((n number) (p number) (x number))
    (loop
      for i to x
      sum (binomial-pdf n p i))))

(defmath binomial-cdf-inv (n p prob)
  (:documentation "Inverse cumulative probability function for binomial distribution.
Returns x value that gives the closest result.")
  (:method ((n number) (p number) (prob number))
    (let ((result nil)
           (mindiff nil))
       (loop
         for i to n
         for diff = (abs (- (print (binomial-cdf n p i))
                            prob))
         when (or (not result)
                  (< diff mindiff))
           do
              (setf result i)
              (setf mindiff diff)
         finally (return result)))))
