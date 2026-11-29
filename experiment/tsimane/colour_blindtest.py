from psynet.trial.static import StaticTrialMaker, StaticTrial
from psynet.utils import get_translator
from psynet.trial import Node
from psynet.page import InfoPage
from psynet.modular_page import ModularPage, ImagePrompt, KeyboardPushButtonControl
from psynet.asset import ExternalAsset
from typing import Optional
from .custom_controls import AutoNextButton

_p = get_translator(context=True)


class CustomColorBlindnessTrial(StaticTrial):
    def show_trial(self, experiment, participant):
        return ModularPage(
            "color_blindness_trial",
            ImagePrompt(
                self.assets["image"].url,
                "",
                width="400px",
                height="400px",
                margin_bottom="15px",
                text_align="center",
            ),
            KeyboardPushButtonControl(
                choices=["3", "5", "6"],
                keys=["Digit1", "Digit2", "Digit3"],
                bot_response="Digit1",
                style="""
                    font-size: 100px;
                    min-width: 150px;
                    min-height: 150px;
                    margin: 20px;
                    background-color: #f0f0f0;
                    border-radius: 10px;
                    border: 2px solid #ccc;
                    color: black;
                """,
                arrange_vertically=False,

            ),
            bot_response=lambda: self.definition["correct_answer"],
        )

    def score_answer(self, answer, definition):
        if answer == definition["correct_answer"]:
            return 1
        else:
            return 0


class CustomColorBlindnessTest(StaticTrialMaker):
    def __init__(
        self,
        label="color_blindness_test",
        media_url: str = "https://s3.amazonaws.com/ishihara-eye-test/jpg",
        time_estimate_per_trial: float = 5.0,
        performance_threshold: int = 4,
        hide_after: Optional[float] = 3.0,
        trial_class=CustomColorBlindnessTrial,
    ):
        self.hide_after = hide_after
        self.time_estimate_per_trial = time_estimate_per_trial
        self.performance_threshold = performance_threshold

        nodes = self.get_nodes(media_url)

        super().__init__(
            id_=label,
            trial_class=trial_class,
            nodes=nodes,
            expected_trials_per_participant=len(nodes),
            check_performance_at_end=True,
            fail_trials_on_premature_exit=False,
        )

    performance_check_type = "score"

    @property
    def introduction(self):
        return InfoPage(
            "COLOUR BLINDNESS TEST",
            time_estimate=5,
            control=AutoNextButton()
        )

    def get_nodes(self, media_url: str):
        return [
            Node(
                definition={
                    "label": label,
                    "correct_answer": answer,
                },
                assets={
                    "image": ExternalAsset(
                        url=f"{media_url}/ishihara-{label}.png",
                    )
                },
            )
            for label, answer in [
                ("3", "3"),
                ("5", "5"),
                ("6", "6"),
            ]
        ]


custom_colour_blind_test = CustomColorBlindnessTest(
    media_url="/static/ishihara-simple",
    performance_threshold=0,
    time_estimate_per_trial=7,
    trial_class=CustomColorBlindnessTrial
)
