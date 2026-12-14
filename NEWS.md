# AnimalTrackR 1.1.1

* `extract_images()` now numbers videos so that identifiers stay unique across
  separate calls in the same project, even when the same group names are used
  (previously numbering restarted at 0 in each call, so two different videos
  could share an identifier). A video extracted again keeps its number. The source video and frame of every extracted
  image are recorded in `extraction_log.csv` in the project folder. Image
  names are unchanged in format, so `save_annotations()` works as before.

# AnimalTrackR 1.1.0

## Splitting and evaluation

* Annotated images are now allocated to the training, validation and test sets
  **by source video** by default, so frames from one video never appear in more
  than one set (`split_by`, `group_pattern`). Image-level splitting is still
  available.
* New `import_annotations()` for existing YOLO-format annotations.
* `train_Model()` now evaluates every model on the held-out test set:
  detection metrics (precision, recall, F1, mAP@0.5 and mAP@0.5:0.95 for each
  class), tracking metrics at the deployment confidence threshold with
  confidence intervals, box-centre error, a confidence-threshold sweep,
  per-video results, inference speed and a record of the settings, hardware
  and software used. A summary is printed and plotted.
* New `evaluate_Model()` to evaluate a model, including one trained in another
  project, on a project's test set.
* `train_Model()` can train on a subset of the training images (`n_train`),
  for example to check whether enough images have been annotated, and takes
  `seed` and `device` arguments. Training is seeded and deterministic by
  default.
* `run_Model()` and `demo_run()` take a confidence threshold argument (`conf`).

## Python environment

* `create_TrackR_env()` installs pinned, tested versions of the Python
  packages (Python 3.11; torch 2.14.1, torchvision 0.29.1, ultralytics
  8.4.193, opencv-python 5.0.0.93, numpy 2.4.6, pandas 3.1.0, matplotlib
  3.11.2). Ultralytics is installed into the environment and is not bundled
  with AnimalTrackR.
* GPU set-up reworked: `create_TrackR_env(cuda.version = )` and
  `configure_cuda()` install the CUDA build of the same PyTorch version for
  any CUDA version.
* Environment checks are robust to brief failures of `conda`.

## Behavioural states

* `fit_HMM()` samples each detection file at its own video frame rate, so
  recordings made at different frame rates can be fitted together; keeps
  missed detections as missing observations instead of measuring steps across
  them; models stationary samples (zero steps) instead of removing them;
  and numbers states from slowest to fastest, so state 2 is always the active
  state. New arguments `n_states` and `save` (default `FALSE`: files are only
  overwritten when asked). The result includes the proportion of time in each
  state for each file.

## Other changes

* `init_Project()` only renames a new project when a folder with exactly the
  same name exists, creates missing parent folders and returns the project
  path.
