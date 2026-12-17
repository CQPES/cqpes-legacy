"""stdout buffering at the CLI entry point.

``cqpes train cfg.json > log 2>&1 &`` used to leave the log empty for a long
time: with stdout on a file CPython block-buffers by 8 KiB, so a running fit
looked silent.  ``main()`` now asks for line buffering first; these tests pin
that call down without starting the argparse machinery.

Run::

    python -m unittest discover -s tests -v
"""

import unittest
from unittest.mock import patch

from cqpes.cli import entries


class _FakeStream:
    def __init__(self):
        self.calls = []

    def reconfigure(self, **kwargs):
        self.calls.append(kwargs)


class _BrokenStream:
    def reconfigure(self, **kwargs):
        raise ValueError("closed")


class LineBufferStdoutTest(unittest.TestCase):
    def test_requests_line_buffering(self):
        stream = _FakeStream()

        with patch.object(entries.sys, "stdout", stream):
            entries._line_buffer_stdout()

        self.assertEqual(stream.calls, [{"line_buffering": True}])

    def test_tolerates_streams_without_reconfigure(self):
        # e.g. a redirected ``io.StringIO`` used by tests / capture tools
        class _Plain:
            pass

        with patch.object(entries.sys, "stdout", _Plain()):
            entries._line_buffer_stdout()  # must not raise

    def test_tolerates_a_failing_reconfigure(self):
        with patch.object(entries.sys, "stdout", _BrokenStream()):
            entries._line_buffer_stdout()  # must not raise


if __name__ == "__main__":
    unittest.main()
