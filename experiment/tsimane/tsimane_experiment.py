import random
import os
from markupsafe import Markup
import psynet.experiment
from psynet.asset import LocalStorage, asset
from psynet.consent import NoConsent
from psynet.trial.static import StaticTrial, StaticNode, StaticTrialMaker
from psynet.prescreen import ColorBlindnessTest

from psynet.modular_page import ModularPage, PushButtonControl, Event, KeyboardPushButtonControl, ImagePrompt, AudioPrompt
from psynet.page import SuccessfulEndPage, join, VolumeCalibration, InfoPage
from psynet.timeline import Timeline, randomize
from psynet.js_synth import Chord, JSSynth, Note, Rest

from .custom_graphics import Frame, GraphicPrompt, Rectangle, Path
from coloraide import Color

from .bolivia.timeline import BoliviaTimeline
from .bolivia import experiment

from .colour_blindtest import CustomColorBlindnessTrial, custom_colour_blind_test
from .thumb_prescreen import ThumbTestWithRetry
from .custom_controls import PreferenceButton, AutoNextButton

# fixed stimuli
from .fixed_stims import FIXED_CURVATURE_STIMULI, FIXED_COLOUR_STIMULI, FIXED_CHORD_STIMULI, FIXED_MELODY_STIMULI, FIXED_SHAPE_STIMULI

##########################################################################################
# SETUP
##########################################################################################
# Modalities to test
MODALITIES = ["chord", "colour combination", "curvature", "melody", "shape"] 

# Number of random trials (continuous sampling)
N_RANDOM_TRIALS = 35
N_REPEAT_TRIALS = 5
N_FIXED_TRIALS = 0
N_TRIALS = N_RANDOM_TRIALS + N_FIXED_TRIALS + N_REPEAT_TRIALS

# Number of training trials
N_TSHIRT_TRAINING_TRIALS = 5
N_BABY_TRAINING_TRIALS = 10
N_TEXT_TRAINING_TRIALS = 7

# Control trials (emotional bursts)
N_EMOTIONAL_BURST_TRIALS = 12

# Time settings
TIME_PER_TRIAL = 8
ESTIMATE_TIME = 40
TARGET_N_PARTICIPANTS = 1

# make sure there is a response delay so participants don't click too early
RESPONSE_DELAY = 1
events = {
    "responseEnable": Event(is_triggered_by="trialStart", delay=RESPONSE_DELAY),
    "submitEnable": Event(is_triggered_by="trialStart", delay=RESPONSE_DELAY)
}

##########################################################################################
# CUSTOM COMPONENTS
##########################################################################################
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

class SoundTrial(StaticTrial):
    time_estimate = 3

    def show_trial(self, experiment, participant):
        return ModularPage(
            "audio_preference",
            AudioPrompt(self.assets["stimulus"], 
                        text=Markup(f"""<div style="text-align: center;">
                            <img src="/static/images/listen.png" alt="listen" style="width: 600px; margin-bottom: 0px;">
                            </div>
                            """),
                        ),
            control=PreferenceButton(),
            events = {
                "responseEnable": Event(is_triggered_by="trialStart", delay=1),
                "submitEnable": Event(is_triggered_by="trialStart", delay=1)
            },
            time_estimate=self.time_estimate,
        )
    
class TrainingTshirtTrial(StaticTrial):
    time_estimate = 3

    def show_trial(self, experiment, participant):
        return ModularPage(
            "image_preference",
            ImagePrompt(self.assets["image"], Markup(""), width=700, height=700),
            control=PreferenceButton(),
            time_estimate=self.time_estimate,
            events = {
                "responseEnable": Event(is_triggered_by="trialStart", delay=2),
                "submitEnable": Event(is_triggered_by="trialStart", delay=2)
            }
        )
    
##########################################################################################
# TRAINING TEXT TRIALS
##########################################################################################
words = [
    "Te gusta reir?", 
    "Te gusta ir a cazar o pescar?", 
    "Te gusta cantar?", 
    "Te gustan los niños de tu familiar?", 
    "Te gusta estar enfermo?", 
    "Te gusta llorar?", 
    "Te gusta que hablen mal de ti?"
]

words_training_nodes = [
    StaticNode(
        definition={"name": w},
    )
    for w in words
]

class TrainingWordsTrial(StaticTrial):
    time_estimate = 3

    def show_trial(self, experiment, participant):
        return ModularPage(
            "training_text",
            Markup(f"""
                <div style="text-align: center;">
                   <br><br><br><br><br><br>
                    <h1 style="font-size: 100;">{self.definition["name"]}</h1>
                </div>
                """),
            control=PreferenceButton(),
            time_estimate=self.time_estimate,
        )

# Training trial makers
words_training_trial_maker = StaticTrialMaker(
    id_="words_training_trials",
    trial_class=TrainingWordsTrial,
    nodes=words_training_nodes,
    expected_trials_per_participant=N_TEXT_TRAINING_TRIALS,
    max_trials_per_block=N_TEXT_TRAINING_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Training marker page
word_training_start_page = join(
    InfoPage(
           "TRAINING - WORD PREFERENCE",
            time_estimate=3,
            control=AutoNextButton()
        )
    )
    
##########################################################################################
# TRAINING BABY TRIALS
##########################################################################################
baby_path = "static/babys-control"
baby_files = [f for f in os.listdir(baby_path) if f.endswith('.wav')]
baby_nodes = [
    StaticNode(
        definition={"name": os.path.splitext(f)[0]},
        assets={"stimulus": asset(baby_path + "/" + f)},
    )
    for f in baby_files
]

# Baby trial makers
baby_trial_maker = StaticTrialMaker(
    id_="baby_trials",
    trial_class=SoundTrial,
    nodes=baby_nodes,
    expected_trials_per_participant=N_BABY_TRAINING_TRIALS,
    max_trials_per_block=N_BABY_TRAINING_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Baby marker page
baby_start_page = InfoPage(
           "TRAINING - BABY PREFERENCE",
            control=AutoNextButton(),
            time_estimate=3
        )


##########################################################################################
# CONTROL (EMOTIONAL BURST)
##########################################################################################
emotional_burst_path = "static/audio-preference-test"
emotional_burst_files = [f for f in os.listdir(emotional_burst_path) if f.endswith('.wav')]
emotional_burst_nodes = [
    StaticNode(
        definition={"name": os.path.splitext(f)[0]},
        assets={"stimulus": asset(emotional_burst_path + "/" + f)},
    )
    for f in emotional_burst_files
]

# Emotional burst trial makers
emotional_burst_trial_maker = StaticTrialMaker(
    id_="emotional_burst_trials",
    trial_class=SoundTrial,
    nodes=emotional_burst_nodes,
    expected_trials_per_participant=N_EMOTIONAL_BURST_TRIALS,
    max_trials_per_block=N_EMOTIONAL_BURST_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Emotional burst marker page
emotional_burst_start_page = InfoPage(
           "CONTROL - EMOTIONAL BURST",
            control=AutoNextButton(),
            time_estimate=3
        )

##########################################################################################
# TRAINING TSHIRT TRIALS
##########################################################################################
tshirt_training_path = "static/tshirt_example"
tshirt_files = [f for f in os.listdir(tshirt_training_path) if f.endswith('.png')]
tshirt_training_nodes = [
    StaticNode(
        definition={"name": os.path.splitext(f)[0]},
        assets={"image": asset(tshirt_training_path + "/" + f)},
    )
    for f in tshirt_files
]

# Training trial makers
tshirt_training_trial_maker = StaticTrialMaker(
    id_="tshirt_training_trials",
    trial_class=TrainingTshirtTrial,
    nodes=tshirt_training_nodes,
    expected_trials_per_participant=N_TSHIRT_TRAINING_TRIALS,
    max_trials_per_block=N_TSHIRT_TRAINING_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Training marker page
tshirt_training_start_page = InfoPage(
           "TRAINING - TSHIRT PREFERENCE",
            control=AutoNextButton(),
            time_estimate=3
        )
    
##########################################################################################
# MAIN EXPERIMENT TRIALS
##########################################################################################
class ColourTrial(BaseTrial):
    """Handles colour combination trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        # Track whether this trial uses fixed stimuli
        is_fixed = definition["stim1"] is not None and definition["stim2"] is not None
        definition["is_fixed"] = is_fixed
        
        # Only generate random values if not already set (for random trials)
        if definition["stim1"] is None or definition["stim2"] is None:
            range_vals = [0, 360]
            # Generate random hue values between 0 and 360
            definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
            definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        is_fixed = self.definition.get("is_fixed", False)

        # lightness and chroma are fixed, only hue is varied
        c1 = self.format_oklch(0.70, 0.15, stim1)
        c2 = self.format_oklch(0.70, 0.15, stim2)

        return ModularPage(
            "colour",
            prompt=GraphicPrompt(
                text="",
                text_align="center",
                dimensions=[100, 100],
                viewport_width=0.5,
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
            control=PreferenceButton(),
            time_estimate=TIME_PER_TRIAL,
            events=events,
        )


class ChordTrial(BaseTrial):
    """Handles chord trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        # Track whether this trial uses fixed stimuli
        is_fixed = definition["stim1"] is not None and definition["stim2"] is not None
        definition["is_fixed"] = is_fixed
        
        # Only generate random values if not already set (for random trials)
        if definition["stim1"] is None or definition["stim2"] is None:
            range_vals = [60, 75]
            # Generate random frequencies between 60 and 75
            definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
            definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        is_fixed = self.definition.get("is_fixed", False)

        return ModularPage(
            "chord",
            JSSynth(
                text=Markup(f"""<div style="text-align: center;">
                            <img src="/static/images/listen.png" alt="listen" style="width: 600px; margin-bottom: 0px;">
                            </div>
                            """),
                text_align="center",
                sequence=[Chord([float(stim1), float(stim2)], duration=1, pan=0)]
            ),
            control=PreferenceButton(),
            time_estimate=TIME_PER_TRIAL,
            events={
                "responseEnable": Event(is_triggered_by="promptEnd"),
                "submitEnable": Event(is_triggered_by="promptEnd"),
            }
        )

class CurvatureTrial(BaseTrial):
    """Handles curvature trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        # Track whether this trial uses fixed stimuli
        is_fixed = definition["stim1"] is not None and definition["stim2"] is not None
        definition["is_fixed"] = is_fixed
        
        # Only generate random values if not already set (for random trials)
        if definition["stim1"] is None or definition["stim2"] is None:
            range_vals = [-50, 50]
            # Generate random positions for the two control points
            definition["stim1"] = random.uniform(range_vals[0], range_vals[1])  # Vertical variation for first point
            definition["stim2"] = random.uniform(range_vals[0], range_vals[1])  # Vertical variation for second point
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        is_fixed = self.definition.get("is_fixed", False)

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
                text="",
                text_align="center",
                dimensions=[100, 100],
                viewport_width=0.5,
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
            control=PreferenceButton(),
            time_estimate=TIME_PER_TRIAL,
            events=events
        )


class MelodyTrial(BaseTrial):
    """Handles melody trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        # Track whether this trial uses fixed stimuli
        is_fixed = definition["stim1"] is not None and definition["stim2"] is not None
        definition["is_fixed"] = is_fixed
        
        # Only generate random values if not already set (for random trials)
        if definition["stim1"] is None or definition["stim2"] is None:
            range_vals = [60, 75]
            # Generate random frequencies between 60 and 75
            definition["stim1"] = random.uniform(range_vals[0], range_vals[1])
            definition["stim2"] = random.uniform(range_vals[0], range_vals[1])
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        is_fixed = self.definition.get("is_fixed", False)

        return ModularPage(
            "melody",
            JSSynth(
                text=Markup(f"""<div style="text-align: center;">
                            <img src="/static/images/listen.png" alt="listen" style="width: 600px; margin-bottom: 0px;">
                            </div>
                            """),
                text_align="center",
                sequence=[
                    Note(float(stim1)),
                    Rest(duration=0.5),
                    Note(float(stim2))
                ]
            ),
            control=PreferenceButton(),
            time_estimate=TIME_PER_TRIAL,
            events={
                "responseEnable": Event(is_triggered_by="promptEnd"),
                "submitEnable": Event(is_triggered_by="promptEnd"),
            }
        )


class ShapeTrial(BaseTrial):
    """Handles shape trials."""
    
    def finalize_definition(self, definition, experiment, participant):
        # Track whether this trial uses fixed stimuli
        is_fixed = definition["stim1"] is not None and definition["stim2"] is not None
        definition["is_fixed"] = is_fixed
        
        # Only generate random values if not already set (for random trials)
        if definition["stim1"] is None or definition["stim2"] is None:
            range_vals = [20, 60]
            # Generate random width and height between 20 and 60
            definition["stim1"] = random.uniform(range_vals[0], range_vals[1])  # width
            definition["stim2"] = random.uniform(range_vals[0], range_vals[1])  # height
        return definition

    def show_trial(self, experiment, participant, **kwargs):
        # Access the values (either fixed or generated)
        stim1 = self.definition["stim1"]
        stim2 = self.definition["stim2"]
        is_fixed = self.definition.get("is_fixed", False)

        # Calculate position to center the rectangle
        x_axis = int((100 - stim1) / 2)
        y_axis = int((100 - stim2) / 2)

        return ModularPage(
            "shape",
            prompt=GraphicPrompt(
                text="",
                text_align="center",
                dimensions=[100, 100],
                viewport_width=0.5,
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
            control=PreferenceButton(),
            time_estimate=TIME_PER_TRIAL,
            events=events
        )

##########################################################################################
# TRIAL MAKERS
##########################################################################################
# Helper function to create separate stimuli nodes
def create_random_nodes(n_random_trials):
    """Create nodes for random trials."""
    return [StaticNode(definition={"stim1": None, "stim2": None}) for _ in range(n_random_trials)]

def create_fixed_nodes(fixed_stimuli):
    """Create nodes for fixed trials."""
    return [StaticNode(definition=stimulus) for stimulus in fixed_stimuli]

# Create separate stimuli for random and fixed trials for each modality
colour_random_nodes = create_random_nodes(N_RANDOM_TRIALS)
colour_fixed_nodes = create_fixed_nodes(FIXED_COLOUR_STIMULI)

chord_random_nodes = create_random_nodes(N_RANDOM_TRIALS)
chord_fixed_nodes = create_fixed_nodes(FIXED_CHORD_STIMULI)

curvature_random_nodes = create_random_nodes(N_RANDOM_TRIALS)
curvature_fixed_nodes = create_fixed_nodes(FIXED_CURVATURE_STIMULI)

melody_random_nodes = create_random_nodes(N_RANDOM_TRIALS)
melody_fixed_nodes = create_fixed_nodes(FIXED_MELODY_STIMULI)

shape_random_nodes = create_random_nodes(N_RANDOM_TRIALS)
shape_fixed_nodes = create_fixed_nodes(FIXED_SHAPE_STIMULI)

# Create separate trial makers for random and fixed trials
# Colour trial makers
colour_random_trial_maker = StaticTrialMaker(
    id_="colour_random_trials",
    trial_class=ColourTrial,
    nodes=colour_random_nodes,
    expected_trials_per_participant=N_RANDOM_TRIALS,
    max_trials_per_block=N_RANDOM_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEAT_TRIALS,
)

colour_fixed_trial_maker = StaticTrialMaker(
    id_="colour_fixed_trials",
    trial_class=ColourTrial,
    nodes=colour_fixed_nodes,
    expected_trials_per_participant=N_FIXED_TRIALS,
    max_trials_per_block=N_FIXED_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Chord trial makers
chord_random_trial_maker = StaticTrialMaker(
    id_="chord_random_trials",
    trial_class=ChordTrial,
    nodes=chord_random_nodes,
    expected_trials_per_participant=N_RANDOM_TRIALS,
    max_trials_per_block=N_RANDOM_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEAT_TRIALS,
)

chord_fixed_trial_maker = StaticTrialMaker(
    id_="chord_fixed_trials",
    trial_class=ChordTrial,
    nodes=chord_fixed_nodes,
    expected_trials_per_participant=N_FIXED_TRIALS,
    max_trials_per_block=N_FIXED_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Curvature trial makers
curvature_random_trial_maker = StaticTrialMaker(
    id_="curvature_random_trials",
    trial_class=CurvatureTrial,
    nodes=curvature_random_nodes,
    expected_trials_per_participant=N_RANDOM_TRIALS,
    max_trials_per_block=N_RANDOM_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEAT_TRIALS,
)

curvature_fixed_trial_maker = StaticTrialMaker(
    id_="curvature_fixed_trials",
    trial_class=CurvatureTrial,
    nodes=curvature_fixed_nodes,
    expected_trials_per_participant=N_FIXED_TRIALS,
    max_trials_per_block=N_FIXED_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Melody trial makers
melody_random_trial_maker = StaticTrialMaker(
    id_="melody_random_trials",
    trial_class=MelodyTrial,
    nodes=melody_random_nodes,
    expected_trials_per_participant=N_RANDOM_TRIALS,
    max_trials_per_block=N_RANDOM_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEAT_TRIALS,
)

melody_fixed_trial_maker = StaticTrialMaker(
    id_="melody_fixed_trials",
    trial_class=MelodyTrial,
    nodes=melody_fixed_nodes,
    expected_trials_per_participant=N_FIXED_TRIALS,
    max_trials_per_block=N_FIXED_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Shape trial makers
shape_random_trial_maker = StaticTrialMaker(
    id_="shape_random_trials",
    trial_class=ShapeTrial,
    nodes=shape_random_nodes,
    expected_trials_per_participant=N_RANDOM_TRIALS,
    max_trials_per_block=N_RANDOM_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=N_REPEAT_TRIALS,
)

shape_fixed_trial_maker = StaticTrialMaker(
    id_="shape_fixed_trials",
    trial_class=ShapeTrial,
    nodes=shape_fixed_nodes,
    expected_trials_per_participant=N_FIXED_TRIALS,
    max_trials_per_block=N_FIXED_TRIALS,
    allow_repeated_nodes=False,
    balance_across_nodes=False,
    target_n_participants=TARGET_N_PARTICIPANTS,
    recruit_mode="n_participants",
    n_repeat_trials=0,
)

# Function to create blocks with proper sequencing
def create_blocks():
    """Create randomized trial blocks with instruction pages and proper trial sequencing."""
    trial_maker_groups = [
        ("colour combination", colour_random_trial_maker, colour_fixed_trial_maker),
        ("chord", chord_random_trial_maker, chord_fixed_trial_maker), 
        ("curvature", curvature_random_trial_maker, curvature_fixed_trial_maker),
        ("melody", melody_random_trial_maker, melody_fixed_trial_maker),
        ("shape", shape_random_trial_maker, shape_fixed_trial_maker)
    ]

    # include thumb test in the middle of the experiment
    thumb_trial = ThumbTestWithRetry("thumb_inbetween")
    
    blocks = []
    for _, (modality_name, random_trial_maker, fixed_trial_maker) in enumerate(trial_maker_groups):

        instruction_page = InfoPage(
            Markup(f"""
                <div style="text-align: center;">
                    <h3>MAIN — {modality_name.replace('_', ' ')}</h3>
                </div>
            """),
            control=AutoNextButton(),
            time_estimate=3
        )
        
        # Group each modality's components together using join()
        modality_block = join(instruction_page, random_trial_maker, fixed_trial_maker)
        blocks.append(modality_block)
    
    return blocks + [thumb_trial]


##########################################################################################
# TIMELINE
##########################################################################################
class Exp(experiment.BoliviaExperiment):    
    asset_storage = LocalStorage()

    config = {
        "title": "Experiment",
        "show_progress_bar": False,
        "show_reward": False
    }

    timeline = BoliviaTimeline(
        VolumeCalibration(),

        # # Text training
        # word_training_start_page,
        # words_training_trial_maker,
        
        # Tshirt training
        tshirt_training_start_page,
        tshirt_training_trial_maker,

        # Thumb training
        ThumbTestWithRetry("thumb_start"),

        # Baby training
        baby_start_page,
        baby_trial_maker,

        # Control trials
        emotional_burst_start_page,
        emotional_burst_trial_maker,

        # Main experiment
        randomize(label = "modality_blocks", logic = create_blocks()),

        # Colour blindness test
        custom_colour_blind_test

    )
