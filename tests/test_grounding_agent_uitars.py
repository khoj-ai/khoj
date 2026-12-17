import pytest

from khoj.processor.operator.grounding_agent_uitars import GroundingAgentUitars
from khoj.processor.operator.operator_actions import ClickAction
from khoj.processor.operator.operator_environment_base import EnvironmentType


@pytest.fixture
def uitars_agent():
    return GroundingAgentUitars("ui-tars", EnvironmentType.BROWSER, client=None)


def test_parse_click_action_boxes(uitars_agent: GroundingAgentUitars):
    "Click at center of box. Skip click if the box is missing."
    click_with_box = {"action_type": "click", "action_inputs": {"start_box": "[0.1, 0.2, 0.3, 0.4]"}}
    click_without_box = {"action_type": "click", "action_inputs": {}}

    assert uitars_agent.parsing_response_to_action(click_with_box, 100, 100) == [ClickAction(x=20.0, y=30.0)]
    assert uitars_agent.parsing_response_to_action(click_without_box, 100, 100) == []
    assert "pyautogui.click(20.0, 30.0" in uitars_agent.parsing_response_to_pyautogui_code(click_with_box, 100, 100)
    assert "pyautogui.click" not in uitars_agent.parsing_response_to_pyautogui_code(click_without_box, 100, 100)


def test_parse_action_rejects_non_literal_box(uitars_agent: GroundingAgentUitars):
    "Only literal boxes should be parsed."
    click_with_expression_box = {"action_type": "click", "action_inputs": {"start_box": "max(0.1, 0.2)"}}

    with pytest.raises(ValueError):
        uitars_agent.parsing_response_to_action(click_with_expression_box, 100, 100)
