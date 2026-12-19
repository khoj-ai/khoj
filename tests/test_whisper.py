import asyncio
import io

from khoj.processor.conversation.openai.whisper import transcribe_audio


class FakeTranscription:
    text = "hello world"


class FakeTranscriptions:
    def __init__(self):
        self.calls = []

    def create(self, **kwargs):
        self.calls.append(kwargs)
        return FakeTranscription()


class FakeTranslations:
    def create(self, **kwargs):
        raise AssertionError("transcribe_audio should call the transcriptions endpoint, not translations")


class FakeAudio:
    def __init__(self):
        self.transcriptions = FakeTranscriptions()
        self.translations = FakeTranslations()


class FakeOpenAIClient:
    def __init__(self):
        self.audio = FakeAudio()


# Test
# ----------------------------------------------------------------------------------------------------
def test_transcribe_audio_returns_transcription():
    "Transcribe audio in the language it was spoken in, via the transcriptions endpoint"
    # Arrange
    client = FakeOpenAIClient()
    audio_file = io.BytesIO(b"fake audio")

    # Act
    transcript = asyncio.run(transcribe_audio(audio_file, "whisper-1", client=client))

    # Assert
    assert transcript == "hello world"
    assert client.audio.transcriptions.calls == [{"model": "whisper-1", "file": audio_file, "prompt": "Khoj"}]
