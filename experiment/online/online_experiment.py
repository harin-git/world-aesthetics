# pylint: disable=unused-import,abstract-method,unused-argument,no-member

import os
from os.path import exists
from typing import Optional
import random
import psynet.experiment
from psynet.asset import LocalStorage, S3Storage
from psynet.consent import NoConsent, LucidConsent, MainConsent
from psynet.trial.static import StaticTrial, StaticNode, StaticTrialMaker
from psynet.prescreen import ColorBlindnessTest, ColorBlindnessTrial, AntiphaseHeadphoneTrial as OriginalAntiphaseHeadphoneTrial, AntiphaseHeadphoneTest as OriginalAntiphaseHeadphoneTest, HeadphoneTrial, HeadphoneTest

from psynet.demography.general import BasicDemography, Age, Gender
from psynet.utils import get_translator, get_language_dict
from psynet.recruiters import get_lucid_settings
from markupsafe import Markup
from psynet.modular_page import ModularPage, PushButtonControl, TextControl, Event
from psynet.page import DebugResponsePage, InfoPage, SuccessfulEndPage, join, VolumeCalibration as OriginalVolumeCalibration
from psynet.timeline import MediaSpec, Timeline
from psynet.js_synth import Chord, InstrumentTimbre, JSSynth, Note, Rest

from .utils import get_hotair_settings, get_contact_settings, get_prolific_settings, load_experiment_text
from .custom_graphics import Frame, GraphicPrompt, Rectangle, Path
from coloraide import Color

# for people failing during prescreen
from .logic import CustomUnsuccessfulEndLogic

###############
#### SETUP ####
###############
# Experiment configuration
EXPERIMENT_TYPE = "colour combination"  # Options: curvature, shape, colour combination, chord, melody
N_TRIALS = 80                           # Number of trials per participant
TIME_PER_TRIAL = 4                      # Time per trial in seconds
ESTIMATE_TIME = 8                       # Time estimate in minutes, update after running psynet estimate
N_REPEATS = 3                           # Number of repeats
POINT_SCALE = 7                         # Number of points on the scale
DELAY = 1.5                             # Delay in seconds for response and submit buttons

# Recruitment settings
PAYMENT = 1.3        # set RECRUITER="hotair" and run psynet estimate
N_RECRUIT = 100      # 100 participants for each modality
RECRUITER = "debug"  # Options: hotair, prolific, lucid, debug
LOCALE = "bn"        # Information in lucid_deploy_countries.csv
LANGUAGE = "BN"     # Information in lucid_deploy_countries.csv
COUNTRY = "BD"       # Information in lucid_deploy_countries.csv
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
    CONSENT = NoConsent()
    recruiter_settings = get_hotair_settings(LANGUAGE)
elif RECRUITER == "debug":
    CONSENT = NoConsent()
    N_TRIALS = 5  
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
# Make a list of dummy stimuli nodes for N_TRIALS
stimuli = [StaticNode(definition={"stim1": None, "stim2": None}) for _ in range(N_TRIALS)]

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

# Experiment type text
if EXPERIMENT_TYPE == "colour combination":
    EXPERIMENT_TYPE_TEXT = EXPERIMENT_TEXT["colour_combination"]
elif EXPERIMENT_TYPE == "shape":
    EXPERIMENT_TYPE_TEXT = EXPERIMENT_TEXT["shape"]
elif EXPERIMENT_TYPE == "chord":
    EXPERIMENT_TYPE_TEXT = EXPERIMENT_TEXT["chord"]
elif EXPERIMENT_TYPE == "melody":
    EXPERIMENT_TYPE_TEXT = EXPERIMENT_TEXT["melody"]
elif EXPERIMENT_TYPE == "curvature":
    EXPERIMENT_TYPE_TEXT = EXPERIMENT_TEXT["curvature"]

# Question format
QUESTION = Markup(f"""
    <p>{EXPERIMENT_TEXT['main_question'].format(EXPERIMENT_TYPE_TEXT=EXPERIMENT_TYPE_TEXT, POINT_SCALE=POINT_SCALE)}</p>
    """)


####################
#### EXPERIMENT ####
####################
class Trials(StaticTrial):
    """Handles different types of trial presentations."""
    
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
    
    # function to generate random values for the stimulus given the range
    def finalize_definition(self, definition, experiment, participant):
        if EXPERIMENT_TYPE == "colour combination":
            range = [0, 360]
            # Generate random hue values between 0 and 360
            definition["stim1"] = random.uniform(range[0], range[1])
            definition["stim2"] = random.uniform(range[0], range[1])
        
        elif EXPERIMENT_TYPE == "shape":
            range = [20, 60]
            # Generate random width and height between 20 and 60
            definition["stim1"] = random.uniform(range[0], range[1])  # x_draw
            definition["stim2"] = random.uniform(range[0], range[1])  # y_draw
        
        elif EXPERIMENT_TYPE in ["chord", "melody"]:
            range = [60, 75]
            # Generate random frequencies between 60 and 75
            definition["stim1"] = random.uniform(range[0], range[1])
            definition["stim2"] = random.uniform(range[0], range[1])
        
        elif EXPERIMENT_TYPE == "curvature":
            range = [-50, 50]
            # Generate random positions for the two control points
            definition["stim1"] = random.uniform(range[0], range[1])  # Vertical variation for first point
            definition["stim2"] = random.uniform(range[0], range[1])  # Vertical variation for second point
        
        return definition

    # presentation of trials depending on the modality
    def show_trial(self, experiment, participant, **kwargs):
        # Access the pre-generated values
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]

        # make sure there is a response delay so participants don't click too early
        events = {} if EXPERIMENT_TYPE == "debug" else {
            "responseEnable": Event(is_triggered_by="trialStart", delay = DELAY),
            "submitEnable": Event(is_triggered_by="trialStart", delay = DELAY)}

        if EXPERIMENT_TYPE == "colour combination":
            # lightness and chroma are fixed, only hue is varied
            c1 = self.format_oklch(0.70, 0.15, stim1)
            c2 = self.format_oklch(0.70, 0.15, stim2)

            return ModularPage(
                "colour",
                prompt=GraphicPrompt(
                    text=QUESTION,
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
                events = events
            )

        elif EXPERIMENT_TYPE == "shape":
            x_axis = int((100 - stim1) / 2)
            y_axis = int((100 - stim2) / 2)

            return ModularPage(
                "shape",
                prompt=GraphicPrompt(
                    text=QUESTION,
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

        elif EXPERIMENT_TYPE == "chord":
            return ModularPage(
                "chord",
                JSSynth(
                    text=QUESTION,
                    text_align="center",
                    sequence=[Chord([float(stim1), float(stim2)], duration=1, pan=0)]
                ),
                control=CustomButton(POINT_SCALE),
                time_estimate=TIME_PER_TRIAL,
                events = {
                    "responseEnable": Event(is_triggered_by="promptEnd"),
                    "submitEnable": Event(is_triggered_by="promptEnd"),
                }
            )

        elif EXPERIMENT_TYPE == "melody":
            return ModularPage(
                "melody",
                JSSynth(
                    text=QUESTION,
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
        elif EXPERIMENT_TYPE == "curvature":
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
                    text=QUESTION,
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


####################
#### PRE SCREEN ####
####################
# Skip the pre-screen during debugging
if EXPERIMENT_TYPE == "colour combination":
    pre_screen = join(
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
elif EXPERIMENT_TYPE in ["chord", "melody"]:
    # use custom volume calibration and headphone test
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

    pre_screen = join(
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
        BeepHeadphoneTest()
    )
else:
    pre_screen = []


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

# technical_problem = ModularPage(
#     "technical_problem",
#     "Did you encounter any technical problems? If so, please describe them below.",
#     TextControl(),
#     time_estimate=10
# )


##################
#### TIMELINE ####
##################
trial_maker = StaticTrialMaker(
    id_="trials",
    trial_class=Trials,
    nodes=stimuli,
    expected_trials_per_participant=N_TRIALS,
    max_trials_per_block=N_TRIALS,
    allow_repeated_nodes=True,
    balance_across_nodes=True,
    target_n_participants=N_RECRUIT,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEATS,
)

psynet.experiment.Experiment.UnsuccessfulEndLogic = CustomUnsuccessfulEndLogic
class Exp(psynet.experiment.Experiment):
    """Main experiment class defining timeline and configuration."""
    
    # Set experiment display properties based on type
    if EXPERIMENT_TYPE in ["chord", "melody"]:
        STIMULI_TYPE = EXPERIMENT_TEXT['listen_sounds']
        HEADPHONE = EXPERIMENT_TEXT['must_use_headphones']
    else:
        STIMULI_TYPE = EXPERIMENT_TEXT['see_images']
        HEADPHONE = ''

    asset_storage = LocalStorage()

    config = {
        #"title": f"<p>{EXPERIMENT_TEXT['study_title'].format(STIMULI_TYPE=STIMULI_TYPE, HEADPHONE=HEADPHONE, ESTIMATE_TIME=ESTIMATE_TIME, PAYMENT=PAYMENT)}</p>",
        "title": f"{EXPERIMENT_TEXT['study_title'].format(STIMULI_TYPE=STIMULI_TYPE, HEADPHONE=HEADPHONE, ESTIMATE_TIME=ESTIMATE_TIME, PAYMENT='')}",

        "description": f"""
            {EXPERIMENT_TEXT['study_description1'].format(STIMULI_TYPE=STIMULI_TYPE, HEADPHONE=HEADPHONE)}
            {EXPERIMENT_TEXT['study_description2']}
            {EXPERIMENT_TEXT['study_description3']}
            """,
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
        pre_screen,
        ModularPage(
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
        ),
        start_warning,
        trial_maker,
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
        # technical_problem,
        for_science,
        SuccessfulEndPage()
    )

