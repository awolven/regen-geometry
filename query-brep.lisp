
;;;; query-brep.lisp

(defpackage :brep-query
  (:use :cl :3dm)
  (:import-from :c++-abi #:v)
  (:import-from :3dm.d #:vec4 #:vec3 #:vec2)
  (:export
   ;; Enumeration
   #:faces
   #:edges
   #:vertices
   #:wires
   #:shells
   #:solids
   #:map-entities
   #:map-shapes

   ;; Filtering
   #:where
   #:all-of
   #:any-of
   #:none-of

   ;; Geometry predicates
   #:planar
   #:cylindrical
   #:spherical
   #:conical
   #:toroidal
   #:linear
   #:circular
   #:elliptical

   ;; Orientation predicates
   #:normal-parallel-to
   #:normal-perpendicular-to
   #:normal-points-toward

   ;; Measures
   #:centroid-projection
   #:area
   #:len
   #:volume
   #:radius

   ;; Measure predicates
   #:greater-than
   #:less-than
   #:approximately-equal

   ;; Collection-relative selection
   #:select-min
   #:select-max
   #:exactly-one

   ;; Set operations
   #:unite
   #:intersect
   #:subtract

   ;; Topological relationships
   #:adjacent-to
   #:ancestor-faces

   ;; Directions
   #:+x-axis+
   #:+y-axis+
   #:+z-axis+))

(in-package :brep-query)


;;; ============================================================
;;; Operator infrastructure
;;; ============================================================

(defclass query-operator
    (sb-mop:funcallable-standard-object)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass predicate-operator (query-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass measure-operator (query-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defgeneric evaluate-operator
    (operator operand &rest arguments))


(defmethod initialize-instance :after
    ((operator query-operator) &key)
  (sb-mop:set-funcallable-instance-function
   operator
   (lambda (operand &rest arguments)
     (apply #'evaluate-operator
            operator operand arguments))))


;;; An inapplicable predicate is false.

(defmethod evaluate-operator
    ((operator predicate-operator)
     operand &rest arguments)
  (declare (ignore operand arguments))
  nil)


;;; An inapplicable measure is an error.

(defmethod evaluate-operator
    ((operator measure-operator)
     operand &rest arguments)
  (declare (ignore arguments))
  (error "Measure ~S is not applicable to ~S."
         operator operand))


;;; ============================================================
;;; OCCT interface
;;; ============================================================

(defparameter +x-axis+
  (vec3 1 0 0)
  #+NIL
  (make-instance 'oc::gp_dir :this-xv 1d0 :this-yv 0d0 :this-zv 0d0))

(defparameter +y-axis+
  (vec3 0 1 0)
  #+NIL
  (make-instance 'oc::gp_dir :this-xv 0d0 :this-yv 1d0 :this-zv 0d0))

(defparameter +z-axis+
  (vec3 0 0 1)
  #+NIL
  (make-instance 'oc::gp_dir :this-xv 0d0 :this-yv 0d0 :this-zv 1d0))


(defun shape-type (shape)
  (v (this::shape-type-0 shape)))


(defun same-shape-p (a b)
  (this::is-same-1 a b))


(defun surface-adaptor (face)
  (make-instance 'oc::b-rep-adaptor_surface :f face :r t))


(defun curve-adaptor (edge)
  (make-instance 'oc::b-rep-adaptor_curve :e edge))


(defun make-shape-map ()
  (make-instance 'oc::n-collection_indexed-map<topo-ds_shape/top-tools_shape-map-hasher>))


;;; ============================================================
;;; Topology enumeration
;;; ============================================================

(defun map-entities (shape-map)
  (loop for i from 1 to (this::extent-0 shape-map)
        collect
        (rgn-geo::canonicalize-shape
         (this::find-key-1 shape-map i))))


(defun map-shapes (shape topology-type)
  (let ((shape-map (make-shape-map)))
    (top-exp::map-shapes-3
     shape topology-type shape-map)
    shape-map))


(defun unique-shapes (entities)
  (remove-duplicates entities
                     :test #'same-shape-p
                     :from-end t))


(defgeneric enumerate-shapes (source topology-type))


(defmethod enumerate-shapes ((source list) topology-type)
  (unique-shapes
   (loop for shape in source
         append
         (enumerate-shapes shape topology-type))))


(defmethod enumerate-shapes ((source oc::topo-ds_shape) topology-type)
  (if (eq (shape-type source) (v topology-type))
      (list (rgn-geo::canonicalize-shape source))
      (map-entities
       (map-shapes source topology-type))))


(defmethod enumerate-shapes
    ((source oc::n-collection_indexed-map<topo-ds_shape/top-tools_shape-map-hasher>)
     topology-type)
  (let ((type (v topology-type)))
    (remove-if-not
     (lambda (shape)
       (eq (shape-type shape) type))
     (map-entities source))))


(defun faces (source)
  (enumerate-shapes source oc::+top-abs_face+))


(defun edges (source)
  (enumerate-shapes source oc::+top-abs_edge+))


(defun vertices (source)
  (enumerate-shapes source oc::+top-abs_vertex+))


(defun wires (source)
  (enumerate-shapes source oc::+top-abs_wire+))


(defun shells (source)
  (enumerate-shapes source oc::+top-abs_shell+))


(defun solids (source)
  (enumerate-shapes source oc::+top-abs_solid+))

(defun compounds (source)
  (enumerate-shapes source oc::+top-abs_compound+))

(defun compsolids (source)
  (enumerate-shapes source oc::+top-abs_compsolid+))


;;; ============================================================
;;; Filtering
;;; ============================================================

(defun where (entities predicate)
  (remove-if-not predicate entities))


;;; ============================================================
;;; Compound predicates
;;; ============================================================

(defclass compound-predicate-operator
    (predicate-operator)
  ((operators
    :initarg :operators
    :reader operators))
  (:metaclass sb-mop:funcallable-standard-class))


(defclass all-of-operator
    (compound-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass any-of-operator
    (compound-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass none-of-operator
    (compound-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defun all-of (&rest predicates)
  (make-instance 'all-of-operator
                 :operators predicates))


(defun any-of (&rest predicates)
  (make-instance 'any-of-operator
                 :operators predicates))


(defun none-of (&rest predicates)
  (make-instance 'none-of-operator
                 :operators predicates))


(defmethod evaluate-operator
    ((operator all-of-operator)
     operand &rest arguments)
  (every
   (lambda (predicate)
     (apply predicate operand arguments))
   (operators operator)))


(defmethod evaluate-operator
    ((operator any-of-operator)
     operand &rest arguments)
  (some
   (lambda (predicate)
     (apply predicate operand arguments))
   (operators operator)))


(defmethod evaluate-operator
    ((operator none-of-operator)
     operand &rest arguments)
  (not
   (some
    (lambda (predicate)
      (apply predicate operand arguments))
    (operators operator))))


;;; ============================================================
;;; Analytic surface predicates
;;; ============================================================

(defclass surface-type-operator (predicate-operator)
  ((surface-type
    :initarg :surface-type
    :reader operator-surface-type))
  (:metaclass sb-mop:funcallable-standard-class))


(defmethod evaluate-operator
    ((operator surface-type-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (eq (v (this::get-type-0
          (surface-adaptor face)))
      (operator-surface-type operator)))


(defun surface-type-predicate (type)
  (make-instance 'surface-type-operator
                 :surface-type type))


(defun planar ()
  (surface-type-predicate
   #.(v oc::+geom-abs_plane+)))


(defun cylindrical ()
  (surface-type-predicate
   #.(v oc::+geom-abs_cylinder+)))


(defun spherical ()
  (surface-type-predicate
   #.(v oc::+geom-abs_sphere+)))


(defun conical ()
  (surface-type-predicate
   #.(v oc::+geom-abs_cone+)))


(defun toroidal ()
  (surface-type-predicate
   #.(v oc::+geom-abs_torus+)))


;;; ============================================================
;;; Analytic curve predicates
;;; ============================================================

(defclass curve-type-operator (predicate-operator)
  ((curve-type
    :initarg :curve-type
    :reader operator-curve-type))
  (:metaclass sb-mop:funcallable-standard-class))


(defmethod evaluate-operator
    ((operator curve-type-operator)
     (edge rgn-geo::topods-edge)
     &rest arguments)
  (declare (ignore arguments))
  (eq (v (this::get-type-0
          (curve-adaptor edge)))
      (operator-curve-type operator)))


(defun curve-type-predicate (type)
  (make-instance 'curve-type-operator
                 :curve-type type))


(defun linear ()
  (curve-type-predicate
   #.(v oc::+geom-abs_line+)))


(defun circular ()
  (curve-type-predicate
   #.(v oc::+geom-abs_circle+)))


(defun elliptical ()
  (curve-type-predicate
   #.(v oc::+geom-abs_ellipse+)))


;;; ============================================================
;;; Planar normals
;;; ============================================================

(defgeneric planar-normal (shape))


(defmethod planar-normal (shape)
  nil)


(defmethod planar-normal
    ((face rgn-geo::topods-face))
  (let ((adaptor (surface-adaptor face)))
    (when (eq (v (this::get-type-0 adaptor))
              #.(v oc::+geom-abs_plane+))
      (let* ((plane (this::plane-0 adaptor))
             (axis (this::axis-0 plane))
             (direction (this::direction-0 axis)))
        ;; Construct an independent direction rather than
        ;; return a reference into a temporary gp_Pln.
        (vec3
         (this::x-0 direction)
         (this::y-0 direction)
         (this::z-0 direction))))))


(defgeneric oriented-planar-normal (shape))


(defmethod oriented-planar-normal (shape)
  nil)


(defmethod oriented-planar-normal
    ((face rgn-geo::topods-face))
  (let ((normal (planar-normal face)))
    (when normal
      (case (v (this::orientation-0 face))
        (#.(v oc::+top-abs_forward+)
         normal)
        (#.(v oc::+top-abs_reversed+)
	 (v- normal))
        (otherwise
         (error "Cannot determine oriented normal of ~S."
                face))))))


;;; ============================================================
;;; Direction predicates
;;; ============================================================

(defun directions-parallel-p (a b angular-tolerance)
  (<= (vlength (vc a b))
      (* (vlength a)
         (vlength b)
         (sin angular-tolerance))))

(defun directions-perpendicular-p (a b angular-tolerance)
  (<= (abs (v. a b))
      (* (vlength a)
         (vlength b)
         (sin angular-tolerance))))

(defun directions-aligned-p (a b angular-tolerance)
  (and (plusp (v. a b))
       (directions-parallel-p a b angular-tolerance)))

(defclass direction-predicate-operator
    (predicate-operator)
  ((direction
    :initarg :direction
    :reader operator-direction)
   (angular-tolerance
    :initarg :angular-tolerance
    :initform 1d-7
    :reader angular-tolerance))
  (:metaclass sb-mop:funcallable-standard-class))

(defmethod initialize-instance :after
    ((operator direction-predicate-operator) &key)
  (unless (plusp (vlength (operator-direction operator)))
    (error "Direction must be nonzero."))
  (unless (<= 0 (angular-tolerance operator) (/ pi 2))
    (error "Invalid angular tolerance: ~S."
           (angular-tolerance operator))))


(defclass normal-parallel-to-operator
    (direction-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass normal-perpendicular-to-operator
    (direction-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass normal-points-toward-operator
    (direction-predicate-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defun normal-parallel-to
    (direction &key (angular-tolerance 1d-7))
  (make-instance 'normal-parallel-to-operator
                 :direction direction
                 :angular-tolerance angular-tolerance))


(defun normal-perpendicular-to
    (direction &key (angular-tolerance 1d-7))
  (make-instance 'normal-perpendicular-to-operator
                 :direction direction
                 :angular-tolerance angular-tolerance))


(defun normal-points-toward
    (direction &key (angular-tolerance 1d-7))
  (make-instance 'normal-points-toward-operator
                 :direction direction
                 :angular-tolerance angular-tolerance))


(defmethod evaluate-operator
    ((operator normal-parallel-to-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (let ((normal (planar-normal face)))
    (and normal
         (directions-parallel-p
          normal
          (operator-direction operator)
          (angular-tolerance operator)))))


(defmethod evaluate-operator
    ((operator normal-perpendicular-to-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (let ((normal (planar-normal face)))
    (and normal
         (directions-perpendicular-p
          normal
          (operator-direction operator)
          (angular-tolerance operator)))))


(defmethod evaluate-operator
    ((operator normal-points-toward-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (let ((normal (oriented-planar-normal face)))
    (and normal
         (directions-aligned-p
          normal
          (operator-direction operator)
          (angular-tolerance operator)))))


;;; ============================================================
;;; Geometric properties
;;; ============================================================

(defun linear-properties (shape)
  (let ((properties (make-instance 'oc::g-prop_g-props)))
    (b-rep-g-prop::linear-properties-4
     shape properties nil nil)
    properties))


(defun surface-properties (shape)
  (let ((properties (make-instance 'oc::g-prop_g-props)))
    (b-rep-g-prop::surface-properties-4
     shape properties nil nil)
    properties))


(defun volume-properties (shape)
  (let ((properties (make-instance 'oc::g-prop_g-props)))
    (b-rep-g-prop::volume-properties-5
     shape properties nil nil nil)
    properties))


;;; ============================================================
;;; Centroid protocol
;;; ============================================================

(defgeneric centroid-of (shape))


(defmethod centroid-of ((vertex rgn-geo::topods-vertex))
  (b-rep_tool::pnt-1 vertex))


(defmethod centroid-of ((edge rgn-geo::topods-edge))
  (this::centre-of-mass-0 (linear-properties edge)))


(defmethod centroid-of ((wire rgn-geo::topods-wire))
  (this::centre-of-mass-0 (linear-properties wire)))


(defmethod centroid-of ((face rgn-geo::topods-face))
  (this::centre-of-mass-0 (surface-properties face)))


(defmethod centroid-of ((shell rgn-geo::topods-shell))
  (this::centre-of-mass-0 (surface-properties shell)))


(defmethod centroid-of ((solid rgn-geo::topods-solid))
  (this::centre-of-mass-0 (volume-properties solid)))


(defmethod point-projection ((point oc::gp_Pnt) (direction oc::gp_Dir))
  (+ (* (this::x-0 point) (this::x-0 direction))
     (* (this::y-0 point) (this::y-0 direction))
     (* (this::z-0 point) (this::z-0 direction))))

(3dm-def::defkindmethod point-projection ((point :vec3) (direction :vec3))
  (v. point direction))

(3dm-def::defkindmethod point-projection ((point :vec3) (direction oc::gp_Dir))
  (+ (* (vx point) (this::x-0 direction))
     (* (vy point) (this::y-0 direction))
     (* (vz point) (this::z-0 direction))))

(3dm-def::defkindmethod point-projection ((point oc::gp_Pnt) (direction :vec3))
  (+ (* (this::x-0 point) (vx direction))
     (* (this::y-0 point) (vy direction))
     (* (this::z-0 point) (vz direction))))


;;; ============================================================
;;; Measure operators
;;; ============================================================

(defclass centroid-projection-operator (measure-operator)
  ((direction
    :initarg :direction
    :reader operator-direction))
  (:metaclass sb-mop:funcallable-standard-class))


(defclass area-operator (measure-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass length-operator (measure-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass volume-operator (measure-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass radius-operator (measure-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defun centroid-projection (direction)
  (make-instance 'centroid-projection-operator
                 :direction direction))


(defun area ()
  (make-instance 'area-operator))


(defun len ()
  (make-instance 'length-operator))


(defun volume ()
  (make-instance 'volume-operator))


(defun radius ()
  (make-instance 'radius-operator))


;;; Centroid projection

(defmethod evaluate-operator
    ((operator centroid-projection-operator)
     (shape oc::topo-ds_shape)
     &rest arguments)
  (declare (ignore arguments))
  (point-projection
   (centroid-of shape)
   (operator-direction operator)))


;;; Area

(defmethod evaluate-operator
    ((operator area-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (this::mass-0 (surface-properties face)))


(defmethod evaluate-operator
    ((operator area-operator)
     (shell rgn-geo::topods-shell)
     &rest arguments)
  (declare (ignore arguments))
  (this::mass-0 (surface-properties shell)))


;;; Length

(defmethod evaluate-operator
    ((operator length-operator)
     (edge rgn-geo::topods-edge)
     &rest arguments)
  (declare (ignore arguments))
  (this::mass-0 (linear-properties edge)))


(defmethod evaluate-operator
    ((operator length-operator)
     (wire rgn-geo::topods-wire)
     &rest arguments)
  (declare (ignore arguments))
  (this::mass-0 (linear-properties wire)))


;;; Volume

(defmethod evaluate-operator
    ((operator volume-operator)
     (solid rgn-geo::topods-solid)
     &rest arguments)
  (declare (ignore arguments))
  (this::mass-0 (volume-properties solid)))


;;; Radius

(defmethod evaluate-operator
    ((operator radius-operator)
     (edge rgn-geo::topods-edge)
     &rest arguments)
  (declare (ignore arguments))
  (let ((adaptor (curve-adaptor edge)))
    (unless (eq (v (this::get-type-0 adaptor))  #.(v oc::+geom-abs_circle+))
      (error "Edge has no constant radius: ~S." edge))
    (this::radius-0 (this::circle-0 adaptor))))


(defmethod evaluate-operator
    ((operator radius-operator)
     (face rgn-geo::topods-face)
     &rest arguments)
  (declare (ignore arguments))
  (let ((adaptor (surface-adaptor face)))
    (case (v (this::get-type-0 adaptor))
      (#.(v oc::+geom-abs_sphere+)
       (this::radius-0 (this::sphere-0 adaptor)))
      (#.(v oc::+geom-abs_cylinder+)
       (this::radius-0 (this::cylinder-0 adaptor)))
      (otherwise
       (error "Face has no constant radius: ~S." face)))))


;;; ============================================================
;;; Measure comparison predicates
;;; ============================================================

(defclass measure-comparison-operator
    (predicate-operator)
  ((measure
    :initarg :measure
    :reader operator-measure)
   (value
    :initarg :value
    :reader comparison-value))
  (:metaclass sb-mop:funcallable-standard-class))


(defclass greater-than-operator
    (measure-comparison-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass less-than-operator
    (measure-comparison-operator)
  ()
  (:metaclass sb-mop:funcallable-standard-class))


(defclass approximately-equal-operator
    (measure-comparison-operator)
  ((tolerance
    :initarg :tolerance
    :reader comparison-tolerance))
  (:metaclass sb-mop:funcallable-standard-class))


(defun greater-than (measure value)
  (make-instance 'greater-than-operator
                 :measure measure
                 :value value))


(defun less-than (measure value)
  (make-instance 'less-than-operator
                 :measure measure
                 :value value))


(defun approximately-equal (measure value tolerance)
  (check-type tolerance (real 0))
  (make-instance 'approximately-equal-operator
                 :measure measure
                 :value value
                 :tolerance tolerance))


(defmethod evaluate-operator
    ((operator greater-than-operator)
     operand &rest arguments)
  (>
   (apply (operator-measure operator)
          operand arguments)
   (comparison-value operator)))


(defmethod evaluate-operator
    ((operator less-than-operator)
     operand &rest arguments)
  (<
   (apply (operator-measure operator)
          operand arguments)
   (comparison-value operator)))


(defmethod evaluate-operator
    ((operator approximately-equal-operator)
     operand &rest arguments)
  (<=
   (abs
    (- (apply (operator-measure operator)
              operand arguments)
       (comparison-value operator)))
   (comparison-tolerance operator)))


;;; ============================================================
;;; Collection-relative selection
;;; ============================================================

(defun select-extremum
    (entities measure comparison tolerance)
  (check-type tolerance (real 0))
  (let ((measured
          (mapcar
           (lambda (entity)
             (cons entity
                   (funcall measure entity)))
           entities)))
    (when measured
      (let ((extremum
              (reduce
               (lambda (a b)
                 (if (funcall comparison a b)
                     a b))
               measured
               :key #'cdr)))
        (loop for (entity . value) in measured
              when (<= (abs (- value extremum))
                       tolerance)
                collect entity)))))


(defun select-min
    (entities measure &key (tolerance 0))
  (select-extremum entities measure #'< tolerance))


(defun select-max
    (entities measure &key (tolerance 0))
  (select-extremum entities measure #'> tolerance))


;;; ============================================================
;;; Cardinality
;;; ============================================================

(define-condition query-cardinality-error (error)
  ((expected
    :initarg :expected
    :reader expected-cardinality)
   (actual
    :initarg :actual
    :reader actual-cardinality)
   (entities
    :initarg :entities
    :reader query-error-entities))
  (:report
   (lambda (condition stream)
     (format stream
             "Expected ~D entities, but found ~D."
             (expected-cardinality condition)
             (actual-cardinality condition)))))

(defun exactly-one (entities)
  (when (or (null entities) (cdr entities))
    (error 'query-cardinality-error
           :expected 1
           :actual (length entities)
           :entities entities))
  (car entities))

;;; ============================================================
;;; Set operations
;;; ============================================================

(defun unite (&rest collections)
  (unique-shapes
   (apply #'append collections)))


(defun intersect (a b)
  (unique-shapes
   (remove-if-not
    (lambda (entity)
      (member entity b :test #'same-shape-p))
    a)))


(defun subtract (a b)
  (unique-shapes
   (remove-if
    (lambda (entity)
      (member entity b :test #'same-shape-p))
    a)))


;;; ============================================================
;;; Adjacency protocol
;;; ============================================================

(defgeneric adjacent-p (a b))


(defmethod adjacent-p (a b)
  nil)


(defmethod adjacent-p
    ((a rgn-geo::topods-face)
     (b rgn-geo::topods-face))
  (and
   (not (same-shape-p a b))
   (not
    (null
     (intersect (edges a)
                (edges b))))))


(defmethod adjacent-p
    ((a rgn-geo::topods-edge)
     (b rgn-geo::topods-edge))
  (and
   (not (same-shape-p a b))
   (not
    (null
     (intersect (vertices a)
                (vertices b))))))


(defmethod adjacent-p
    ((a rgn-geo::topods-solid)
     (b rgn-geo::topods-solid))
  (and
   (not (same-shape-p a b))
   (not
    (null
     (intersect (faces a)
                (faces b))))))


;;; ============================================================
;;; Adjacency predicate operator
;;; ============================================================

(defclass adjacent-to-operator
    (predicate-operator)
  ((reference-shape
    :initarg :reference-shape
    :reader reference-shape))
  (:metaclass sb-mop:funcallable-standard-class))


(defun adjacent-to (shape)
  (make-instance 'adjacent-to-operator
                 :reference-shape shape))


(defmethod evaluate-operator
    ((operator adjacent-to-operator)
     (shape oc::topo-ds_shape)
     &rest arguments)
  (declare (ignore arguments))
  (adjacent-p shape
              (reference-shape operator)))


;;; ============================================================
;;; Topological containment
;;; ============================================================

(defgeneric contains-shape-p (container entity))


(defmethod contains-shape-p
    ((container oc::topo-ds_shape)
     (entity oc::topo-ds_shape))
  (and
   (not (same-shape-p container entity))
   (let ((shape-map
           (map-shapes
            container
            (this::shape-type-0 entity))))
     (plusp
      (this::find-index-1 shape-map entity)))))


;;; ============================================================
;;; Upward navigation
;;; ============================================================

(defun ancestor-faces (root entities)
  (remove-if-not
   (lambda (face)
     (some
      (lambda (entity)
        (contains-shape-p face entity))
      entities))
   (faces root)))


;;; End of query-brep.lisp
