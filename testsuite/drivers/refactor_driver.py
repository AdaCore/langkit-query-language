from drivers.base_driver import BaseDriver
from pathlib import Path


class RefactorDriver(BaseDriver):
    """
    This driver runs an 'lkql refactor' command on a given lkql file, and
    compares the resulting file to the output file.

    The LKQL script to refactor must be placed in a file called 'input.lkql'

    The expected output must be written in a file called `test.out`

    Test arguments:
        - refactoring_name: The name of the refactoring to run
    """

    perf_supported = True
    flag_checking_supported = False

    def run(self) -> None:

        wd = Path(self.test_env["working_dir"])
        types_log_path = wd / "types.log"
        input_path = wd / "input.lkql"

        if types_log_path.exists():
            types_log_path.write_text(
                types_log_path.read_text().replace(
                    "<working-dir>/input.lkql", str(input_path.absolute())
                )
            )

        self.check_run(
            [
                *self.command_base,
                "refactor",
                "--refactoring",
                self.test_env["refactoring"],
                "--types-log",
                "types.log",
                "input.lkql",
            ]
        )

        failure_allowed = self.test_env.get("failure", False)
        if self.test_env["refactoring"] == "TO_LKQL_V2" and not failure_allowed:
            self.check_run(["lkt_parse", "-s", "-f", "test.out"])
