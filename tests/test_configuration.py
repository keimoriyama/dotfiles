import json
import re
import subprocess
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

    def test_macskk_is_installed_on_darwin(self) -> None:
        for name in ("my-config", "work-config"):
            with self.subTest(configuration=name):
                script = nix_eval(
                    f"{FLAKE}.darwinConfigurations.{name}.config.system.activationScripts.extraActivation.text"
                )
                self.assertRegex(
                    script,
                    r'macskkPkg="/nix/store/[^/]+-macSKK-[0-9.]+\.pkg"',
                )
                self.assertIn(
                    '/usr/sbin/installer -pkg "$macskkPkg" -target /', script
                )
                self.assertNotIn("azooKey", script)


if __name__ == "__main__":
    unittest.main()
