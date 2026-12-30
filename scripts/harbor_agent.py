"""Offline Harbor 0.32 agent for a disposable Unix guest with no external route.

Put scripts on PYTHONPATH. Use --agent harbor_agent:Collar --max-retries 0
--skip-model-parsing-and-provider-mapping -m claude-sonnet-4-5. The guest must
have a clean HOME, bash, collar, curl, tail and a mock Messages server on
127.0.0.1:18934. Do not mount credentials or the operator's checkout.
"""

import json
import math
import re
import shlex

from harbor.agents.base import BaseAgent
from harbor.environments.base import BaseEnvironment
from harbor.models.agent.context import AgentContext


class Collar(BaseAgent):
    _version: str | None = None

    @staticmethod
    def name() -> str:
        return "collar"

    def version(self) -> str | None:
        return self._version

    async def setup(self, environment: BaseEnvironment) -> None:
        if not re.fullmatch(r"claude-[a-z0-9.-]+", self.model_name or ""):
            raise ValueError("Expected a bare Claude model name")
        result = await environment.exec(
            "set -o pipefail; collar --version 2>&1 | tail -c 256"
        )
        match = re.fullmatch(r"collar (\S+)\n?", result.stdout or "")
        if result.return_code or not match:
            raise RuntimeError("Cannot read the collar version")
        self._version = match[1]

    async def run(
        self, instruction: str, environment: BaseEnvironment, context: AgentContext
    ) -> None:
        if not instruction.strip() or "\0" in instruction:
            raise ValueError("Invalid task instruction")
        command = (
            f"set -o pipefail; printf %s {shlex.quote(instruction)} | "
            "collar --shell bash --provider anthropic "
            f"--model {shlex.quote(self.model_name or '')} "
            "--base-url http://127.0.0.1:18934 --ephemeral --json 2>&1 | "
            "tail -c 1048576 | tail -n 1"
        )
        if len(command.encode()) >= 131072:
            raise ValueError("Task command exceeds the Linux argument limit")
        result = await environment.exec(command, env={"ANTHROPIC_API_KEY": "mock"})
        if result.return_code:
            raise RuntimeError(f"collar pipeline exited {result.return_code}")
        event = json.loads(result.stdout or "")
        if not isinstance(event, dict) or event.get("type") != "done":
            raise ValueError("Missing collar completion event")
        counts = [event.get(k) for k in ("in", "cached", "out", "turns")]
        cost = event.get("usd")
        if (
            not all(type(n) is int and n >= 0 for n in counts)
            or event["cached"] > event["in"]
            or not event["turns"]
            or type(cost) not in (int, float)
            or not math.isfinite(cost)
            or cost < 0
        ):
            raise ValueError("Invalid collar usage")
        context.n_input_tokens = event["in"]
        context.n_cache_tokens = event["cached"]
        context.n_output_tokens = event["out"]
        context.cost_usd = cost
        context.metadata = {"turns": event["turns"]}
