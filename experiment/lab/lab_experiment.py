# pylint: disable=unused-import,abstract-method,unused-argument,no-member

import os
from os.path import exists
from typing import Optional
import random
import psynet.experiment
from psynet.asset import LocalStorage
from psynet.consent import NoConsent, LucidConsent, MainConsent
from psynet.trial.static import StaticTrial, StaticNode, StaticTrialMaker
from psynet.prescreen import ColorBlindnessTest, AntiphaseHeadphoneTrial as OriginalAntiphaseHeadphoneTrial, AntiphaseHeadphoneTest as OriginalAntiphaseHeadphoneTest, HeadphoneTrial, HeadphoneTest

from psynet.demography.general import BasicDemography, Age, Gender
from psynet.utils import get_translator, get_language_dict
from psynet.recruiters import get_lucid_settings
from markupsafe import Markup
from psynet.modular_page import ModularPage, PushButtonControl, Event, TextControl
from psynet.page import InfoPage, SuccessfulEndPage, join, VolumeCalibration as OriginalVolumeCalibration
from psynet.timeline import Timeline, randomize
from psynet.js_synth import Chord, JSSynth, Note, Rest

from .utils import get_hotair_settings, get_contact_settings, get_prolific_settings, load_experiment_text
from .custom_graphics import Frame, GraphicPrompt, Rectangle, Path
from coloraide import Color

# for people failing during prescreen
from .logic import CustomUnsuccessfulEndLogic

###############
#### SETUP ####
###############
# Experiment configuration - now runs all three modalities
N_TRIALS = 80                           # Total trials per modality (80)
TIME_PER_TRIAL = 8                      # Time per trial in seconds
ESTIMATE_TIME = 60                      # Updated time estimate for all three modalities (approx 8 min each)
N_REPEATS = 3                           # Number of repeats
POINT_SCALE = 7                         # Number of points on the scale
DELAY = 1.5                             # Delay in seconds for response and submit buttons

# Recruitment settings
PAYMENT = 0       # Updated payment for longer experiment with all modalities
N_RECRUIT = 10      # 100 participants for all modalities
RECRUITER = "hotair"  # Options: hotair, prolific, lucid, debug
LOCALE = "de"        # Information in lucid_deploy_countries.csv
LANGUAGE = "DER"     # Information in lucid_deploy_countries.csv
COUNTRY = "DE"       # Information in lucid_deploy_countries.csv
language_name = get_language_dict(LOCALE)[LOCALE]

#################
#### RECRUIT ####
#################
# Hourly wage settings
WAGE_PER_HOUR = 3

#WAGE_PER_HOUR = 9 if RECRUITER == "hotair" or RECRUITER == "debug" else 0  # Prolific wage set manually in settings

# Recruiter-specific configurations
if RECRUITER == "lucid":
    LUCID_CONFIG_PATH = f"qualifications/lucid/lucid-{LANGUAGE}-{COUNTRY}.json"
    CONSENT = LucidConsent()
    recruiter_settings = get_lucid_settings(
        lucid_recruitment_config_path=LUCID_CONFIG_PATH,
        termination_time_in_s=180 * 60,
        debug_recruiter=False,
        initial_response_within_s=180,
        inactivity_timeout_in_s=15 * 60,
        no_focus_timeout_in_s=10 * 60,
        bid_incidence=20,
    )
elif RECRUITER == "prolific":
    CONSENT = MainConsent()
    recruiter_settings = get_prolific_settings(PAYMENT, ESTIMATE_TIME)
elif RECRUITER == "hotair":
    CONSENT = MainConsent()
    recruiter_settings = get_hotair_settings(LANGUAGE)
elif RECRUITER == "debug":
    CONSENT = NoConsent()
    N_TRIALS = 2
    N_REPEATS = 0
    DELAY = 0
    recruiter_settings = get_hotair_settings(LANGUAGE)
else:
    raise ValueError(f"Unknown recruiter: {RECRUITER}")


########################
#### TRANSLATION #######
########################
# Load experiment text in specified language
TEXT_PATH = os.path.join("translations/validated", LOCALE + ".csv")

try:
    EXPERIMENT_TEXT = load_experiment_text(TEXT_PATH)
    print(f"Successfully loaded {LOCALE} translations")
except (FileNotFoundError, ValueError) as e:
    print(f"Error loading translations: {e}")
    print("Falling back to English...")
    EXPERIMENT_TEXT = load_experiment_text()


##################################
#### STIMULI & CUSTOM CONTROL ####
##################################
class CustomButton(PushButtonControl):
    """Custom button control with configurable choices and styling."""
    
    def __init__(self, choices_param, arrange_vertically=False, style=None, **kwargs):
        if style is None:
            style = "background-color: grey; border: 1px solid grey; min-width: 100px; margin: 10px;"

        choices = ([str(i) for i in range(1, choices_param + 1)] 
                  if isinstance(choices_param, int) and choices_param > 0 
                  else [EXPERIMENT_TEXT['custom_yes'], EXPERIMENT_TEXT['custom_no']])

        super().__init__(
            choices=choices,
            arrange_vertically=arrange_vertically,
            style=style,
            **kwargs
        )

# Question format function
def get_question_text(experiment_type):
    base_text = EXPERIMENT_TEXT['main_question'].format(EXPERIMENT_TYPE_TEXT=EXPERIMENT_TEXT[experiment_type], POINT_SCALE=POINT_SCALE)
    return Markup(f"<p>{base_text}</p>")


####################
#### BASE TRIAL ####
####################
class BaseTrial(StaticTrial):
    """Base trial class with common functionality."""
    
    time_estimate = TIME_PER_TRIAL

    # functions to formatting colours
    def format_hsl(self, h, s, l):
        """Format HSL values as a valid HSL string."""
        return f"hsl({h}, {s}%, {l}%)"
    
    def format_oklch(self, l, c, h):
        """Format OKLCH values as RGB with gamma correction."""
        oklch_color = Color("oklch", [l, c, h])
        # Convert to linear RGB first
        linear_rgb = oklch_color.convert('srgb-linear')
        
        # Gamma correction at 2.2
        def gamma_correct(value):
            # Handle complex numbers
            if isinstance(value, complex):
                value = float(value.real)
            else:
                value = float(value)
            
            # Clamp value between 0 and 1
            value = max(0.0, min(1.0, value))
            return pow(value, 1/2.2)
        
        # Process each RGB component
        corrected_rgb = []
        for v in linear_rgb.coords():
            try:
                corrected = gamma_correct(v)
                corrected_rgb.append(corrected)
            except (ValueError, TypeError):
                # If conversion fails, default to 0
                corrected_rgb.append(0.0)
        
        # Format as RGB string, ensuring values are clamped between 0 and 255
        rgb_values = [max(0, min(255, int(v * 255))) for v in corrected_rgb]
        rgb_string = f"rgb({rgb_values[0]}, {rgb_values[1]}, {rgb_values[2]})"
        return rgb_string
    
    # function to defining rectangle attributes
    def get_rectangle_attributes(self, fill_color):
        """Generate attributes dictionary for a rectangle."""
        return {
            "fill": fill_color,
            "stroke": "none"
        }


####################
#### TRIAL CLASSES ####
####################
events = {} if RECRUITER == "debug" else {
            "responseEnable": Event(is_triggered_by="trialStart", delay=DELAY),
            "submitEnable": Event(is_triggered_by="trialStart", delay=DELAY)}

class ShapeTrial(BaseTrial):
    """Handles shape trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        range = [20, 60]
        definition["stim1"] = random.uniform(range[0], range[1])  # x_draw
        definition["stim2"] = random.uniform(range[0], range[1])  # y_draw
        return definition
    
    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        x_axis = int((100 - stim1) / 2)
        y_axis = int((100 - stim2) / 2)

        return ModularPage(
                    "shape",
                    prompt=GraphicPrompt(
                        text=get_question_text("shape"),
                        text_align="center",
                        dimensions=[100, 100],
                        viewport_width=0.4,
                        frames=[
                            Frame([
                                Rectangle(
                                    "rectangle",
                                    x=x_axis,
                                    y=y_axis,
                                    width=stim1,
                                    height=stim2,
                                    attributes={"fill": "black", "stroke": "none"},
                                ),
                            ])
                        ]
                    ),
                    control=CustomButton(POINT_SCALE),
                    time_estimate=TIME_PER_TRIAL,
                    events=events
                )


class CurvatureTrial(BaseTrial):
    """Handles curvature trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        range_vals = [-50, 50]
        definition["stim1"] = random.uniform(range_vals[0], range_vals[1])  # Vertical variation for first point
        definition["stim2"] = random.uniform(range_vals[0], range_vals[1])  # Vertical variation for second point
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]

        # Fixed parameters
        start_y = 0
        end_y = 100
        mid_x = 50  # Center x-coordinate
        
        # Control points at y=25 and y=75
        y1 = 25  # First control point y position
        y2 = 75  # Second control point y position
        
        # Calculate x positions using stimuli values
        p1_x = 50 + float(stim1)  # First control point x position
        p2_x = 50 + float(stim2)  # Second control point x position
        
        # Create SVG path string for a cubic Bézier curve
        path_string = f"M {mid_x} {start_y} C {p1_x} {y1}, {p2_x} {y2}, {mid_x} {end_y}"

        return ModularPage(
            "curvature",
            prompt=GraphicPrompt(
                text=get_question_text("curvature"),
                text_align="center",
                dimensions=[100, 100],
                viewport_width=0.4,
                frames=[
                    Frame([
                        Path(
                            "curve",
                            path_string,
                            attributes={
                                "stroke": "black",
                                "stroke-width": "1",
                                "fill": "none"
                            }
                        )
                    ])
                ]
            ),
            control=CustomButton(POINT_SCALE),
            time_estimate=TIME_PER_TRIAL,
            events=events
        )


class ColourTrial(BaseTrial):
    """Handles colour combination trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        range_vals = [0, 360]
        definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
        definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]

        # lightness and chroma are fixed, only hue is varied
        c1 = self.format_oklch(0.70, 0.15, stim1)
        c2 = self.format_oklch(0.70, 0.15, stim2)

        return ModularPage(
            "colour",
            prompt=GraphicPrompt(
                text=get_question_text("colour_combination"),
                text_align="center",
                dimensions=[100, 100],
                viewport_width=0.4,
                frames=[
                    Frame([
                        Rectangle(
                            "colour1", 0, 0,
                            width=51, height=100,
                            attributes=self.get_rectangle_attributes(c1)
                        ),
                        Rectangle(
                            "colour2", 50, 0,
                            width=51, height=100,
                            attributes=self.get_rectangle_attributes(c2)
                        ),
                    ])
                ],
            ),
            control=CustomButton(POINT_SCALE),
            time_estimate=TIME_PER_TRIAL,
            events=events
        )


class ChordTrial(BaseTrial):
    """Handles chord trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        range_vals = [60, 75]
        definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
        definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]

        return ModularPage(
            "chord",
            JSSynth(
                text=get_question_text("chord"),
                text_align="center",
                sequence=[Chord([float(stim1), float(stim2)], duration=1, pan=0)]
            ),
            control=CustomButton(POINT_SCALE),
            time_estimate=TIME_PER_TRIAL,
            events={
                "responseEnable": Event(is_triggered_by="promptEnd"),
                "submitEnable": Event(is_triggered_by="promptEnd"),
            }
        )

class MelodyTrial(BaseTrial):
    """Handles melody trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        range_vals = [60, 75]
        definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
        definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition
    
    def show_trial(self, experiment, participant, **kwargs):
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]

        return ModularPage(
                "melody",
                JSSynth(
                    text=get_question_text("melody"),
                    text_align="center",
                    sequence=[
                        Note(float(stim1)),
                        Rest(duration=0.5),
                        Note(float(stim2))
                    ]
                ),
                control=CustomButton(POINT_SCALE),
                time_estimate=TIME_PER_TRIAL,
                events = {
                    "responseEnable": Event(is_triggered_by="promptEnd"),
                    "submitEnable": Event(is_triggered_by="promptEnd"),
                }
            )


####################
#### PRE SCREEN ####
####################
# Since we include musical trials, we need the full audio pre-screen
class AntiphaseHeadphoneTrial(OriginalAntiphaseHeadphoneTrial):
    prompt_text = Markup(f"""<div style="text-align: center;">
        <p>{EXPERIMENT_TEXT['antiphase_question']}</p>
    </div>""")

class AntiphaseHeadphoneTest(OriginalAntiphaseHeadphoneTest):
    @property
    def task_description(self):
        return EXPERIMENT_TEXT['antiphase_question']
    
    def get_trial_class(self, node=None, participant=None, experiment=None):
        return AntiphaseHeadphoneTrial

class VolumeCalibration(OriginalVolumeCalibration):
    def text(self):
        return Markup(
            f"""
            <div style="text-align: center;">
            <p>
                {EXPERIMENT_TEXT['volume_calibration1']}
            </p>
            <p>
                {EXPERIMENT_TEXT['volume_calibration2']}
            </p>
            </div>
            """
    )

class BeepHeadphoneTrial(HeadphoneTrial):
    prompt_text = EXPERIMENT_TEXT['beep_headphone_test']
    test_name = "beep"
    submit_early = True

class BeepHeadphoneTest(HeadphoneTest):
    def __init__(
        self,
        label="beep_headphone_test",
        media_url: Optional[str] = None,
        time_estimate_per_trial: float = 7.5,
        performance_threshold: int = 4,
        n_trials: int = 6,
    ):
        if media_url is None:
            media_url = 'static/beep_headphone_test'
            for bname, _ in self.test_definition:
                path = f"{media_url}/{bname}.wav"
                assert exists(path), f"Missing {path}"
        self.setup(
            label, media_url, time_estimate_per_trial, performance_threshold, n_trials
        )

    @property
    def test_name(self):
        return "beep"

    @property
    def test_definition(self):
        return [
            ("3444", "1"),
            ("3445", "2"),
            ("3446", "3"),
            ("3444", "1"),
            ("3445", "2"),
            ("3446", "3"),
        ]

    @property
    def task_description(self):
        return (
            "Your task will be to judge <strong> which sound is the odd one out.</strong>"
        )

    def get_trial_class(self, node=None, participant=None, experiment=None):
        return BeepHeadphoneTrial

# Combined pre-screen for all modalities (audio + visual)
if RECRUITER == "debug":
    # Skip prescreen in debug mode for faster testing
    pre_screen = join()
else:
    # Include prescreens for all other modes (hotair, prolific, lucid)
    pre_screen = join(
        # Audio setup for chord trials
        ModularPage(
            "wear_headphones",
            Markup(f"""<div style="text-align: center;">
                <p>{EXPERIMENT_TEXT['headphone_info1']}</p>
                <img src="/static/images/headphone.gif" alt="headphones" style="width: 200; margin-bottom: 10px;">
                <p>{EXPERIMENT_TEXT['headphone_info2']}</p>
                </div>
                <style>
                .btn-primary {{
                    display: block;
                    margin: 0 auto;
                }}
                .btn-primary:hover {{
                    background-color: green;
                    border-color: green;
                }}
                </style>   
                """),
            PushButtonControl(choices=[True], 
                              labels=[EXPERIMENT_TEXT['headphone_info3']],
                              arrange_vertically=False),
            time_estimate=5),
        VolumeCalibration(),
        BeepHeadphoneTest(),
        
        # Visual setup for colour trials
        InfoPage(
            Markup(f"""
                <div style="text-align: center;">
                <p>{EXPERIMENT_TEXT['colour_info1']}</p>
                <p>{EXPERIMENT_TEXT['colour_info2']}</p>
                <img src="/static/images/colour_whirl.gif" alt="colour whirl" style="width: 200; margin-bottom: 10px;">
                </div>
            """), 
            time_estimate=3),
        ColorBlindnessTest(
            media_url="/static/ishihara-eye-test",
            performance_threshold=0,
            time_estimate_per_trial=7,
            locale=LOCALE
        ),
        ModularPage(
            "color_blind",
            f"{EXPERIMENT_TEXT['colour_blind_question']}",
            CustomButton(None),
            time_estimate=5
        ),
        InfoPage(
            Markup(f"""
                <div style="text-align: center;">
                <p style="color: red;">{EXPERIMENT_TEXT['night_light_warning1']}</p>
                <p>{EXPERIMENT_TEXT['night_light_warning2']}</p><br>
                <img src="/static/images/night_shift.gif" alt="night light settings" style="width: 300px; margin: 20px 0;"><br>
                </div>
                <style>
                .btn-primary {{
                    display: block;
                    margin: 0 auto;
                }}
                .btn-primary:hover {{
                    background-color: green;
                    border-color: green;
                }}
                </style>   
            """),
            time_estimate=10
        ),
        ModularPage(
            "brightness_check",
            Markup(f"""
                <div style="text-align: center;">
                <p>{EXPERIMENT_TEXT['brightness_check_info1']}</p>
                <p>{EXPERIMENT_TEXT['brightness_check_info2']}</p>
                <div style="background: #000000; padding: 40px; display: inline-block; width: 400px;">
                    <div style="position: absolute; transform: translate(80px, 20px);">
                        <div style="background: rgb(20,20,20); width: 50px; height: 50px; display: inline-block;"></div>
                    </div>
                    <div style="position: absolute; transform: translate(250px, 60px);">
                        <div style="background: rgb(40,40,40); width: 50px; height: 50px; display: inline-block;"></div>
                    </div>
                    <div style="position: absolute; transform: translate(150px, 90px);">
                        <div style="background: rgb(60,60,60); width: 50px; height: 50px; display: inline-block;"></div>
                    </div>
                    <div style="height: 160px;"></div>
                </div><br><br>
                <p>{EXPERIMENT_TEXT['brightness_check_info3']}</p>
                </div>
            """),
            CustomButton(5, arrange_vertically=False),
            time_estimate=5
        )
    )


#########################
#### QUALITY CONTROL ####
#########################
start_warning = ModularPage(
    "start_warning",
    Markup(f"""
        <div class='alert alert-danger text-center' role='alert' oncopy='return false;'>
        <p>{EXPERIMENT_TEXT['start_warning_info1']}</p>
        <p>{EXPERIMENT_TEXT['start_warning_info2']}</p>
        <p><strong>{EXPERIMENT_TEXT['start_warning_info3']}</strong></p>
        </div>"""),
    PushButtonControl(
        choices=[True],
        labels=[EXPERIMENT_TEXT['start_warning_info4']],
        arrange_vertically=False
    ),
    time_estimate=5
)

for_science = ModularPage(
    "for_science",
    Markup(f"""<div style="text-align: center;">
           <p>{EXPERIMENT_TEXT['for_science_info1']}</p>
           <img src="/static/images/science.gif" alt="science" style="width: 300; margin-bottom: 10px;">
           <p>{EXPERIMENT_TEXT['for_science_info2']}</p>
           </div>"""),
    PushButtonControl(
        choices=[True, False],
        labels=[EXPERIMENT_TEXT["custom_yes"], EXPERIMENT_TEXT["custom_no"]],
        arrange_vertically=False
    ),
    time_estimate=5
)


##################
#### TRIAL MAKERS ####
##################
# Helper function to create separate stimuli nodes
def create_random_nodes(n_random_trials):
    """Create nodes for random trials."""
    return [StaticNode(definition={"stim1": None, "stim2": None}) for _ in range(n_random_trials)]

# Create separate stimuli for random and fixed trials for each modality
shape_random_nodes = create_random_nodes(N_TRIALS)
curvature_random_nodes = create_random_nodes(N_TRIALS)
colour_random_nodes = create_random_nodes(N_TRIALS)
chord_random_nodes = create_random_nodes(N_TRIALS)
melody_random_nodes = create_random_nodes(N_TRIALS)

# Create separate trial makers for random and fixed trials
# Shape trial makers
shape_random_trial_maker = StaticTrialMaker(
    id_="shape_random_trials",
    trial_class=ShapeTrial,
    nodes=shape_random_nodes,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

# Curvature trial makers
curvature_random_trial_maker = StaticTrialMaker(
    id_="curvature_random_trials",
    trial_class=CurvatureTrial,
    nodes=curvature_random_nodes,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

# Colour trial makers
colour_random_trial_maker = StaticTrialMaker(
    id_="colour_random_trials",
    trial_class=ColourTrial,
    nodes=colour_random_nodes,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False, 
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

# Chord trial makers
chord_random_trial_maker = StaticTrialMaker(
    id_="chord_random_trials",
    trial_class=ChordTrial,
    nodes=chord_random_nodes,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

# Melody trial makers
melody_random_trial_maker = StaticTrialMaker(
    id_="melody_random_trials",
    trial_class=MelodyTrial,
    nodes=melody_random_nodes,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

# Function to create blocks with proper sequencing
def create_blocks():
    """Create randomized trial blocks with instruction pages and proper trial sequencing."""
    trial_maker_groups = [
        ("shape", shape_random_trial_maker),
        ("curvature", curvature_random_trial_maker),
        ("colour combination", colour_random_trial_maker),
        ("chord", chord_random_trial_maker), 
        ("melody", melody_random_trial_maker)
    ]

    
    blocks = []
    for i, (modality_name, random_trial_maker) in enumerate(trial_maker_groups):
        if modality_name in ["chord", "melody"]:
            STIMULI_TYPE = EXPERIMENT_TEXT['listen_sounds']
        else:
            STIMULI_TYPE = EXPERIMENT_TEXT['see_images']

        # Add instruction page before each block
        instruction_page = ModularPage(
            "exp_start",
            Markup(f"""
                <div style="text-align: center;">
                    <p>{EXPERIMENT_TEXT['exp_start_info1']}</p>
                    <p>{EXPERIMENT_TEXT['exp_start_info2'].format(STIMULI_TYPE=STIMULI_TYPE)}</p>
                    <img src="/static/images/thought.gif" alt="thought" style="width: 200px; margin-bottom: 10px;">
                </div>
                <style>
                    .btn-primary {{
                        display: block;
                        margin: 0 auto;
                    }}
                    .btn-primary:hover {{
                        background-color: green;
                        border-color: green;
                    }}
                </style>
            """),
            PushButtonControl(
                choices=[True],
                labels=[EXPERIMENT_TEXT['exp_start_info3']],
                arrange_vertically=False
            ),
            time_estimate=3
        )
        
        # Group each modality's components together using join()
        modality_block = join(instruction_page, random_trial_maker)
        blocks.append(modality_block)
    
    return blocks


# Name & Email
name_email = join(
        ModularPage(
            "name",
            Markup(f"""
                <div style="text-align: center;">
                    <p>Bitte schreiben Sie unten Ihren vollständigen Namen.</p>
                </div>
            """),
            TextControl(width="30%"),
            time_estimate=3
        ),
        ModularPage(
            "email",
            Markup(f"""
                <div style="text-align: center;">
                    <p>Bitte geben Sie unten Ihre E-Mail-Adresse ein.</p>
                </div>
            """),
            TextControl(width="30%"),
            time_estimate=3
        ),
        ModularPage(
            "online_lab",
            Markup(f"""
                <div style="text-align: center;">
                    <p>Sie müssen zwei Sitzungen absolvieren:</p>
                    <p>- <strong>Online</strong> in einer ruhigen Umgebung ohne Ablenkungen und mit Kopfhörern</p>
                    <p>- <strong>Vor Ort</strong> durch einen Besuch im Labor</p><br>
                    <p>An welcher der beiden Sitzungen nehmen Sie derzeit teil?</p>
                </div>
            """),
            PushButtonControl(
                choices=["online", "lab"],
                labels=["Online", "Vor Ort"],
                arrange_vertically=False
            ),
            time_estimate=3
        )
    )

##################
#### TIMELINE ####
##################
psynet.experiment.Experiment.UnsuccessfulEndLogic = CustomUnsuccessfulEndLogic

class Exp(psynet.experiment.Experiment):
    """Main experiment class defining timeline and configuration."""
    
    asset_storage = LocalStorage()

    config = {
        "title": f"""How much do you like this colours, sounds, and shapes? (Headphone required, Chrome browser only)""",
        "show_reward": False,
        "description": f"""In this experiment, you will complete three different types of tasks involving colours, sounds, and shapes.""",
        "wage_per_hour": float(WAGE_PER_HOUR),
        "initial_recruitment_size": N_RECRUIT,
        'language': LOCALE,
        "auto_recruit": False,
        **recruiter_settings,
        **get_contact_settings(),
    }

    variable_placeholders = {
        'LANGUAGE': language_name
    }

    timeline = Timeline(
        CONSENT,
        InfoPage(
            Markup(f"""
                <div style="text-align: center;">
                    <p>Um die beiden Sitzungen (online, vor Ort) abzugleichen, müssen wir Ihren Namen und Ihre E-Mail-Adresse erfassen.</p>
                    <p>Diese Daten werden in keiner Form für die Analyse verwendet und werden sofort nach dem Abgleich der beiden Sitzungen gelöscht.</p>
                </div>
            """),
            time_estimate=3
        ),
        name_email,
        pre_screen,
        ModularPage(
            "exp_start",
            Markup(f"""
                <div style="text-align: center;">
                    <p>{EXPERIMENT_TEXT['exp_start_info1']}</p><br>
                    <p>In diesem Experiment werden Sie fünf verschiedene Aufgabenblöcke absolvieren.</p>
                    <p>Jeder Block wird Ihnen verschiedene Arten von Stimuli (Farben, gebogene Linien, Formen, musikalische Akkorde und Melodien) zur Bewertung präsentieren.</p>
                    <img src="/static/images/thought.gif" alt="thought" style="width: 200px; margin-bottom: 10px;">
                </div>
                <style>
                    .btn-primary {{
                        display: block;
                        margin: 0 auto;
                    }}
                    .btn-primary:hover {{
                        background-color: green;
                        border-color: green;
                    }}
                </style>
            """),
            PushButtonControl(
                choices=[True],
                labels=[EXPERIMENT_TEXT['exp_start_info3']],
                arrange_vertically=False
            ),
            time_estimate=3
        ),
        start_warning,
        randomize(label = "modality_blocks", logic = create_blocks()), # randomise order of blocks
        InfoPage(
            Markup(f"""<div style="text-align: center;">
                <p>{EXPERIMENT_TEXT['exp_end_info1']}</p>
                <img src="/static/images/celebrate.gif" alt="celebrate" style="width: 200; margin-bottom: 10px;">
                <p>{EXPERIMENT_TEXT['exp_end_info2']}</p>
                </div><style>
                .btn-primary {{
                    display: block;
                    margin: 0 auto;
                }}
                </style>"""
            ),
            time_estimate=5
        ),
        Age(locale=LOCALE),
        Gender(locale=LOCALE),
        for_science,
        SuccessfulEndPage()
    )

