"""Digitize Palmer/Schloss reference plots from supplied screenshots.

OpenCV refines explicitly calibrated marker seeds using local colour masks.
The seeds resolve overlapping marker shapes that cannot be separated reliably
from the raster alone. Outputs are approximate figure-derived values, not raw
participant data.

Outputs:
    processed/extra_replications/palmer2010_digitized.csv
    processed/extra_replications/schloss2011_digitized.csv
    processed/extra_replications/*_digitization_overlay.png
"""

from pathlib import Path

import cv2
import numpy as np
import pandas as pd


ROOT = Path(__file__).resolve().parents[2]
DATA_DIR = ROOT / "data" / "replication_data"
OUTPUT_DIR = ROOT / "processed" / "extra_replications"

HUES = ["R", "O", "Y", "H", "G", "C", "B", "P"]
VARIANTS = ["Saturated", "Light", "Muted", "Dark"]


def calibrate_y(pixel_y, pixel_low, value_low, pixel_high, value_high):
    """Map image y pixels to plot coordinates using two axis ticks."""
    proportion = (pixel_y - pixel_low) / (pixel_high - pixel_low)
    return value_low + proportion * (value_high - value_low)


def refine_marker(image, x_seed, y_seed, radius=11, target_rgb=None):
    """Refine one marker centroid from coloured pixels around a seed."""
    hsv = cv2.cvtColor(image, cv2.COLOR_BGR2HSV)
    y0, y1 = max(0, y_seed - radius), min(image.shape[0], y_seed + radius + 1)
    x0, x1 = max(0, x_seed - radius), min(image.shape[1], x_seed + radius + 1)
    crop_hsv = hsv[y0:y1, x0:x1]
    mask = (crop_hsv[:, :, 1] > 20) & (crop_hsv[:, :, 2] > 70)

    if target_rgb is not None:
        crop_lab = cv2.cvtColor(image[y0:y1, x0:x1], cv2.COLOR_BGR2LAB)
        target = cv2.cvtColor(
            np.uint8([[target_rgb]]), cv2.COLOR_RGB2LAB
        )[0, 0].astype(float)
        distance = np.linalg.norm(crop_lab.astype(float) - target, axis=2)
        mask &= distance < 55

    rows, cols = np.where(mask)
    if len(rows) == 0:
        return float(x_seed), float(y_seed)

    weights = crop_hsv[rows, cols, 1].astype(float)
    x = x0 + np.average(cols, weights=weights)
    y = y0 + np.average(rows, weights=weights)
    return float(x), float(y)


def save_overlay(image, rows, path, colour=(0, 0, 0)):
    """Draw recovered marker centres for visual calibration review."""
    overlay = image.copy()
    for row in rows:
        point = (round(row["x_pixel"]), round(row["y_pixel"]))
        cv2.circle(overlay, point, 6, colour, 2)
    cv2.imwrite(str(path), overlay)


def digitize_palmer():
    """Recover the 4 variants x 8 hues shown by Palmer and Schloss (2010)."""
    image_path = DATA_DIR / "palmer2010" / "72129.png"
    image = cv2.imread(str(image_path))

    x_pixels = dict(zip(HUES, [308, 415, 523, 630, 738, 846, 954, 1059]))
    # Screenshot-calibrated marker centres. Local OpenCV masks refine each seed.
    y_seeds = {
        "Saturated": [506, 417, 414, 552, 452, 353, 261, 432],
        "Light": [563, 610, 535, 653, 552, 430, 352, 455],
        "Muted": [541, 592, 535, 622, 494, 468, 366, 398],
        "Dark": [343, 697, 804, 604, 414, 452, 403, 370],
    }

    rows = []
    for variant in VARIANTS:
        for hue, y_seed in zip(HUES, y_seeds[variant]):
            x_pixel, y_pixel = refine_marker(
                image,
                x_pixels[hue],
                y_seed,
                radius=9,
            )
            rows.append(
                {
                    "study": "Palmer & Schloss (2010)",
                    "variant": variant,
                    "hue": hue,
                    "hue_index": HUES.index(hue),
                    "preference": calibrate_y(
                        y_pixel,
                        pixel_low=865,
                        value_low=-50,
                        pixel_high=128,
                        value_high=75,
                    ),
                    "x_pixel": x_pixel,
                    "y_pixel": y_pixel,
                    "source_image": str(image_path.relative_to(ROOT)),
                }
            )

    if len(rows) != 32:
        raise RuntimeError(f"Expected 32 Palmer points, recovered {len(rows)}")

    output_path = OUTPUT_DIR / "palmer2010_digitized.csv"
    pd.DataFrame(rows).to_csv(output_path, index=False)
    save_overlay(
        image,
        rows,
        OUTPUT_DIR / "palmer2010_digitization_overlay.png",
    )


def digitize_schloss():
    """Recover the 8 ground-hue x 5 hue-difference reference profiles."""
    image_path = DATA_DIR / "schloss2011" / "76369.png"
    image = cv2.imread(str(image_path))

    x_pixels = [303, 430, 557, 684, 805]
    y_seeds = {
        "R": [393, 442, 461, 461, 483],
        "O": [456, 467, 505, 497, 503],
        "Y": [433, 456, 478, 483, 508],
        "H": [418, 467, 500, 491, 492],
        "G": [365, 396, 458, 472, 487],
        "C": [294, 360, 411, 410, 403],
        "B": [285, 370, 408, 415, 403],
        "P": [325, 422, 438, 449, 460],
    }
    target_colours = {
        "R": (224, 114, 129),
        "O": (237, 185, 75),
        "Y": (247, 233, 64),
        "H": (247, 242, 183),
        "G": (173, 208, 162),
        "C": (191, 232, 237),
        "B": (140, 200, 226),
        "P": (188, 166, 193),
    }

    rows = []
    for hue in HUES:
        for difference, (x_seed, y_seed) in enumerate(
            zip(x_pixels, y_seeds[hue])
        ):
            x_pixel, y_pixel = refine_marker(
                image,
                x_seed,
                y_seed,
                radius=10,
                target_rgb=target_colours[hue],
            )
            rows.append(
                {
                    "study": "Schloss & Palmer (2011)",
                    "ground_hue": hue,
                    "hue_difference": difference,
                    "preference": calibrate_y(
                        y_pixel,
                        pixel_low=636,
                        value_low=-60,
                        pixel_high=126,
                        value_high=80,
                    ),
                    "x_pixel": x_pixel,
                    "y_pixel": y_pixel,
                    "source_image": str(image_path.relative_to(ROOT)),
                }
            )

    if len(rows) != 40:
        raise RuntimeError(f"Expected 40 Schloss points, recovered {len(rows)}")

    output_path = OUTPUT_DIR / "schloss2011_digitized.csv"
    pd.DataFrame(rows).to_csv(output_path, index=False)
    save_overlay(
        image,
        rows,
        OUTPUT_DIR / "schloss2011_digitization_overlay.png",
    )


def main():
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    digitize_palmer()
    digitize_schloss()
    print(f"Saved digitized reference data to {OUTPUT_DIR}")


if __name__ == "__main__":
    main()
