import runpy
import unittest
from pathlib import Path


class GreetingTest(unittest.TestCase):
    def test_greeting(self):
        hello = runpy.run_path(str(Path(__file__).resolve().parents[1] / "hello.py"))
        self.assertEqual(hello["greeting"](), "Hello from Python")
