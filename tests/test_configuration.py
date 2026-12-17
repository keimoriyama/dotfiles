import json
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[1]
FLAKE = "(builtins.getFlake (toString ./.))"


def nix_eval(expression: str) -> str:
    return subprocess.run(
        [
            "nix",
            "eval",
            "--impure",
            "--no-write-lock-file",
            "--raw",
            "--expr",
            expression,
        ],
        cwd=ROOT,
        check=True,
        capture_output=True,
        text=True,
    ).stdout


class ConfigurationTest(unittest.TestCase):
    def test_skk_dictionary_activation_uses_nix_coreutils(self) -> None:
        script = nix_eval(
            f"{FLAKE}.nixosConfigurations.my-config.config.home-manager.users.kei.home.activation.skkDictionary.data"
        )

        self.assertNotIn("$DRY_RUN_CMD /bin/mkdir", script)
        self.assertNotIn("$DRY_RUN_CMD /usr/bin/install", script)
        self.assertIsNotNone(
            re.search(
                r'\$DRY_RUN_CMD /nix/store/[^/]+/bin/mkdir -p "\$HOME/\.skk-dict"',
                script,
            )
        )
        self.assertIsNotNone(
            re.search(r"\$DRY_RUN_CMD /nix/store/[^/]+/bin/install -m644", script)
        )

    def test_format_precedes_pull_request_creation_and_automerge(self) -> None:
        workflow = yaml.safe_load((ROOT / ".github/workflows/update.yml").read_text())
        names = [
            step.get("name", step.get("uses"))
            for step in workflow["jobs"]["nix-update"]["steps"]
        ]

        format_index = names.index("Format nix files")
        self.assertLess(format_index, names.index("Create Pull Request"))
        self.assertLess(format_index, names.index("Enable Pull Request Automerge"))

    def test_update_app_uses_locked_nix_darwin(self) -> None:
        locked_input = nix_eval(f"{FLAKE}.inputs.nix-darwin.outPath")
        result = subprocess.run(
            [
                "nix",
                "derivation",
                "show",
                "--no-write-lock-file",
                ".#apps.aarch64-darwin.update.program",
            ],
            cwd=ROOT,
            check=True,
            capture_output=True,
            text=True,
        )
        derivations = json.loads(result.stdout)["derivations"]
        derivation = next(iter(derivations.values()))
        script = derivation["structuredAttrs"]["text"]

        self.assertIn(f"nix run {locked_input} -- switch", script)


class EmacsRunnerTest(unittest.TestCase):
    def test_visual_and_rsync_tests_are_excluded(self) -> None:
        excluded_tests = [
            "marimo-renderer-new-session-resolves-display-window",
            "marimo-renderer-claim-window-keeps-overlay-in-one-window",
            "marimo-renderer-integration-tables-plots-and-ui-roundtrip",
            "agent-shell-provider-usage-click-acts-on-the-clicked-window",
        ]
        with tempfile.TemporaryDirectory() as directory:
            capture = Path(directory) / "emacsclient-argument"
            emacsclient = Path(directory) / "emacsclient"
            emacsclient.write_text(
                '#!/bin/sh\nprintf \'%s\\n\' "$@" > "$EMACSCLIENT_CAPTURE"\n'
            )
            emacsclient.chmod(0o755)
            environment = os.environ.copy()
            environment["EMACSCLIENT_CAPTURE"] = str(capture)
            environment["PATH"] = f"{directory}:{environment['PATH']}"

            subprocess.run(
                ["bash", str(ROOT / "home-manager/emacs/run-tests.sh")],
                cwd=ROOT,
                env=environment,
                check=True,
                capture_output=True,
                text=True,
            )
            selector = capture.read_text()

        self.assertIn("(not (member", selector)
        self.assertIn('(not "^rsync-mode-")', selector)
        for test_name in excluded_tests:
            self.assertIn(test_name, selector)


if __name__ == "__main__":
    unittest.main()
