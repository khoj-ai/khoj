from types import SimpleNamespace
from unittest.mock import AsyncMock, patch

import pytest

from khoj.database.models import PriceTier
from khoj.routers import api_model


@pytest.mark.asyncio
async def test_update_paint_model_returns_error_when_config_missing():
    req = SimpleNamespace(user=SimpleNamespace(object=object()))
    fake_image_model = SimpleNamespace(price_tier=PriceTier.FREE)
    fake_qs = SimpleNamespace(afirst=AsyncMock(return_value=fake_image_model))

    with (
        patch.object(api_model.TextToImageModelConfig.objects, "filter", return_value=fake_qs),
        patch.object(api_model, "has_required_scope", return_value=True),
        patch.object(
            api_model.ConversationAdapters,
            "aset_user_text_to_image_model",
            AsyncMock(return_value=None),
        ),
        patch.object(api_model, "update_telemetry_state") as mock_telemetry,
    ):
        result = await api_model.update_paint_model(req, "1")

    assert result == {"status": "error", "message": "Model not found"}
    mock_telemetry.assert_not_called()
