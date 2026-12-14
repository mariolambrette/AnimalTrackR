import csv
import os
import random
import re
import cv2 as cv


def _used_video_ids(project, log_path):
    """Video numbers already used in this project.

    Returns (used, known): the numbers used for each group, from images still
    waiting in ToAnnotate/, images already moved into the YOLO/ sets by
    save_annotations(), and the extraction log; and, from the log, the number
    already given to each (group, video) pair. A later call to
    extract_images() then reuses the number for a video it has seen before
    and never reuses a number for a different video.
    """
    names = []
    folders = [os.path.join(project, "ToAnnotate")] + [
        os.path.join(project, "YOLO", s, "images") for s in ("Train", "Val", "Test")]
    for d in folders:
        if os.path.isdir(d):
            names.extend(os.listdir(d))
    used = {}
    known = {}
    pat = re.compile(r"^(.+)_(\d+)(?:c\d+)?_\d+\.jpg$")
    for f in names:
        m = pat.match(f)
        if m:
            used.setdefault(m.group(1), set()).add(int(m.group(2)))
    if os.path.exists(log_path):
        with open(log_path, newline="") as fh:
            for row in csv.DictReader(fh):
                try:
                    used.setdefault(row["group"], set()).add(int(row["video_id"]))
                    known[(row["group"], row["video"])] = int(row["video_id"])
                except (KeyError, ValueError):
                    pass
    return used, known

def TestingPython():
  return(True)


def extract(vids, weights, n, path, vid_ext, seed=None):

    # Local random number generator so that extraction is reproducible when a
    # seed is supplied
    rng = random.Random(seed)

    # supported extensions
    exts = ['.mp4', '.avi', '.mov', '.mkv', '.wmv', '.flv', '.webm', '.mts']

    # Add custom extension - may fail later on if incompatible with opencv
    if vid_ext is not None:
        exts.append(vid_ext)

    # Get group names
    if weights is not None:
        names = list(weights.keys())
    else:
        names = list('Group1')
        weights = {'Group1': 1}

    # Counter for number of frames exported
    exported = 0

    # Video numbers continue from those already used in the project, so
    # images from separate calls with the same group name never share an
    # identifier, and every image's source video is recorded in a log
    project = os.path.dirname(os.path.normpath(path))
    log_path = os.path.join(project, "extraction_log.csv")
    used, known = _used_video_ids(project, log_path)
    new_log = not os.path.exists(log_path)
    log_file = open(log_path, "a", newline="", buffering=1)
    log = csv.writer(log_file)
    if new_log:
        log.writerow(["image", "group", "video_id", "video", "file", "frame"])

    # Calculate the number of images per video to export in each group
    for gr in names:
        nimgs = int(n * weights[gr])
        nvids = len(vids[gr])
        vid_imgs = int(nimgs / nvids)

        # Check that number of images per video is greater than or equal to 1
        if vid_imgs < 1:
            vid_imgs = 1

        # First free video number for this group
        next_id = max(used.get(gr, {-1})) + 1

        # Extract images from each video in group
        for vid in vids[gr]:
            # A video seen in an earlier call keeps its number; a new one gets
            # the next free number
            vid_abs = os.path.abspath(vid)
            if (gr, vid_abs) in known:
                vid_id = known[(gr, vid_abs)]
            else:
                vid_id = next_id
                next_id += 1
                known[(gr, vid_abs)] = vid_id

            print(f"Extracting frames from {vid}")

            # Check if video path is a file or folder
            if os.path.isdir(vid):

                # List to store video file paths
                files = []

                # List the files with compatible extensions in the chapter directory
                for f in os.listdir(vid):
                    if os.path.isfile(os.path.join(vid, f)):
                        f_ext = os.path.splitext(f)[1]
                        if f_ext.lower() in exts:
                            files.append(os.path.join(vid, f))

                # Get the number of frames in each chapter
                frames = []
                for idx, f in enumerate(files):
                    cap = cv.VideoCapture(f)

                    if not cap.isOpened():
                        raise ValueError(f"Cannot read video: {f}")

                    # get number of frames
                    nframes = int(cap.get(cv.CAP_PROP_FRAME_COUNT))
                    cap.release()

                    frames.extend([(idx, frame) for frame in range(1, nframes + 1)])

                # Random sample of frames to extract
                select = rng.sample(frames, vid_imgs)

                # Iterate over unique video id's in selected frames to extract selected frames
                for id in set(idx for idx, _ in select):
                    # Capture video
                    cap = cv.VideoCapture(files[id])

                    # Get the frame numbers to extract
                    frame_nums = [f_num for idx, f_num in select if idx == id]

                    for num in frame_nums:
                        # Navigate to frame
                        cap.set(cv.CAP_PROP_POS_FRAMES, num - 1)

                        # read the frame
                        ret, frame = cap.read()

                        # Check if the frame was read successfully
                        if not ret:
                            print(f"Error: Could not read frame {num}.")
                            continue

                        # Name as {group}_{video}c{chapter}_{frame} so the
                        # source video can be recovered and frames from
                        # different videos cannot overwrite each other
                        img_name = f"{gr}_{vid_id}c{id}_{num}.jpg"
                        cv.imwrite(os.path.join(path, img_name), frame)
                        log.writerow([img_name, gr, vid_id, vid_abs, os.path.abspath(files[id]), num])
                        exported += 1

                    cap.release()

            else:
                # Check the video has a compatible extension
                if os.path.isfile(vid):
                    f_ext = os.path.splitext(vid)[1]
                    if f_ext.lower() not in exts:
                        raise ValueError("Video format incompatible. Check file path and adjust `vid_ext` if necessary")
                else:
                    raise FileNotFoundError(f"{vid} not found or is a directory. Please check filepath and try again.\nVideo paths must be the path to a specific video file, or the path to a directory that contains ONLY video files.")

                # Capture video
                cap = cv.VideoCapture(vid)

                # Get number of frames
                frames = int(cap.get(cv.CAP_PROP_FRAME_COUNT))

                # Random sample
                select = rng.sample(range(0, frames), vid_imgs)

                for num in select:
                    # Navigate to frame
                    cap.set(cv.CAP_PROP_POS_FRAMES, num - 1)

                    # read the frame
                    ret, frame = cap.read()

                    # Check if the frame was read successfully
                    if not ret:
                        print(f"Error: Could not read frame {num}.")
                        continue

                    img_name = f"{gr}_{vid_id}_{num}.jpg"
                    cv.imwrite(os.path.join(path, img_name), frame)
                    log.writerow([img_name, gr, vid_id, vid_abs, vid_abs, num])
                    exported += 1

                cap.release()

    log_file.close()
    print(f"{exported} frames saved to {path}")
    print(f"Source of each image recorded in {log_path}")
