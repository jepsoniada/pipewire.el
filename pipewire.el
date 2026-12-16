;;; pipewire.el --- -*- lexical-binding:t -*-
;; Package-Version: 1
;; Package-Requires: ((emacs "31.0.1") (transient "20261113.1458"))

(require 'transient)
(require 'esh-ext)
(require 'llama)

(defcustom pw-volume-delta 5
  "by how mutch should volume increase/decrease in range 0 to 100")

(defun pw--dump ()
  (with-temp-buffer
    (shell-command "pw-dump" (current-buffer))
    (json-parse-buffer :object-type 'alist)))

(defun pw--get-default-sink ()
  (cl-macrolet ((name (%) `(alist-get 'metadata.name ,%)))
    (cl-letf (( key "default.audio.sink")
              ( type "PipeWire:Interface:Metadata"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .props) "default")))
        (funcall (##let-alist %1 .metadata))
        (seq-find (##let-alist %1 (equal .key key)))
        (funcall (##let-alist %1 .value.name))))))

(defun pw--get-sink-volume (longid)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .info.props) longid)))
        (funcall (##let-alist %1 .info.params.Props))
        (seq-some (##let-alist %1 .channelVolumes))))))

(defun pw--get-sink-muted (longid)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .info.props) longid)))
        (funcall (##let-alist %1 .info.params.Props))
        (seq-some (##let-alist %1 .mute))))))

(defun pw--get-sink-name (longid)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .info.props) longid)))
        (funcall (##let-alist %1 .info.props))
        (alist-get 'node.description)))))

(defun pw--qubic-to-percent (qubic)
  (thread-first
    (expt (float qubic) (/ 1.0 3.0))
    (* 100.0)))

(defun pw--percent-to-qubic (percent)
  (thread-first
    (/ (float percent) 100.0)
    (expt 3.0)))

(defun pw--get-sink-device-id (longid)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%))
                (device (%) `(alist-get 'device.id ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .info.props) longid)))
        (funcall (##let-alist %1 (device .info.props)))))))

(defun pw--info ()
  (let ((sink (pw--get-default-sink)))
    (mapconcat
     (##vconcat %1 "\n")
     (list (pw--get-sink-name sink)
           (format "Volume: %d%%, Muted: %s"
                   (pw--qubic-to-percent
                    (elt (pw--get-sink-volume sink) 0))
                   (let ((muted (pw--get-sink-muted sink)))
                     (pcase muted
                       (:false "false")
                       (t "true")
                       (_ "unknown")))))
     "")))

(defun pw--set-param (id field json-obj)
  (call-process
   "pw-cli" nil "*pw-cli*" nil
   "set-param"
   (format "%d" id)
   field
   (json-serialize json-obj)))

(defun pw-mute ()
  "pw-cli set-param <NODE_ID> Props '{ mute: true }'"
  (interactive)
  (let* ((sink (pw--get-default-sink))
         (device-id (pw--get-sink-device-id sink)))
    (pw--set-param device-id
                   "Route"
                   (pw--map-merge (pw--route-output-props device-id)
                                  `((props . ((mute . t))))))))

(defun pw-unmute ()
  "pw-cli set-param <NODE_ID> Props '{ mute: false }'"
  (interactive)
  (let* ((sink (pw--get-default-sink))
         (id (pw--get-sink-device-id sink)))
    (pw--set-param id
                   "Route"
                   (pw--map-merge (pw--route-output-props id)
                                  `((props . ((mute . :false))))))))

(defun pw--route-output-props (device-id)
  (thread-last
    (pw--dump)
    (seq-find (##let-alist %1 (equal .id device-id)))
    (funcall (##let-alist %1 .info.params.Route))
    (seq-find (##let-alist %1 (equal .direction "Output")))))

(defun pw--get-sink-id (longid)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-filter (##let-alist %1 (equal .type type)))
        (seq-find (##let-alist %1 (equal (name .info.props) longid)))
        (funcall (##let-alist %1 .id))))))

(defun pw--Props (id)
  (cl-macrolet ((name (%) `(alist-get 'node.name ,%)))
    (cl-letf ((type "PipeWire:Interface:Node"))
      (thread-last
        (pw--dump)
        (seq-find (##let-alist %1 (equal .id id)))
        (funcall (##let-alist %1 .info.params.Props))
        (seq-find (##let-alist %1 .channelVolumes))))))

(defun pw--delta-volume--map (delta %1) 
  (let ((comp (if (>= 0 delta) 0 100))
        (fn (if (>= 0 delta) #'max #'min)))
    (pw--percent-to-qubic 
     (funcall fn
              (+ (pw--qubic-to-percent %1)
                 delta)
              comp))))

(defun pw--delta-volume (delta)
  (let* ((sink (pw--get-default-sink))
         (id (pw--get-sink-device-id sink))
         (volume (pw--get-sink-volume sink))
         ( new-volume
           (seq-into (seq-map
                      (##pw--delta-volume--map delta %1)
                      volume)
                     'vector))
         (json-obj `((props . ((channelVolumes . ,new-volume))))))
    (pw--set-param id
                   "Route"
                   (pw--map-merge (pw--route-output-props id)
                                  json-obj))))

(defun pw-up-volume ()
  (interactive)
  (pw--delta-volume pw-volume-delta))

(defun pw-down-volume ()
  (interactive)
  (pw--delta-volume (- pw-volume-delta)))

(defun pw--map-merge--recurse (v1 v2)
  (if (and (mapp v1) (json-alist-p v1) (mapp v2) (json-alist-p v2))
    (pw--map-merge v1 v2)
    v2))

(defun pw--map-merge (&rest maps)
  (apply #'map-merge-with 'alist
         #'pw--map-merge--recurse
         maps))

;;;###autoload
(transient-define-prefix pipewire ()
  [ :description pw--info
    ("n" "up volume" pw-up-volume :transient t)
    ("p" "down volume" pw-down-volume :transient t)
    ("m" "mute" pw-mute :transient t)
    ("u" "unmute" pw-unmute :transient t)]
  [ ("q" "quit" transient-quit-all)]
  (interactive)
  (thread-last
    (list "pw-cli" "pw-dump")
    (seq-map (##cons (eshell-search-path %1) %1))
    (seq-map (##unless (car %1) (cdr %1)))
    (seq-filter #'identity)
    (funcall (##when %1
                     (error (format
                             "clouldn't find in path: %s"
                             (pcase %1
                               ( `(,a) (format "%s" a))
                               ( `(,a ,b . ,rest)
                                 (mapconcat
                                  (##format "%s" %1)
                                  (nconc rest
                                         (list (format "%s and %s"
                                                       a b)))
                                  ", "))))))))
  (transient-setup 'pipewire))
