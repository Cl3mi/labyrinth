"""Self-hosted runner jobs never run code from a pull request.

The self-hosted runner on the ops VM holds the deploy key and reaches every VM, so
a job on it must never run for a pull request (whose code anyone with a fork can
write). For every job whose runs-on names self-hosted:
  - the workflow's triggers contain no pull_request, pull_request_target or
    workflow_run (workflow_run can be started by a PR's workflow);
  - the job's if: requires github.ref == 'refs/heads/cloud-project' and
    github.event_name != 'pull_request', joined by && only (an || could bypass
    either condition).
The prod jobs (environment production, deploy-prod, verify-prod) also run only
when the job prod-gate found "live": true in deploy/envs/prod.json.
The fixtures below are the negative controls: each breaks one rule and must be
reported.
"""
import glob
import os
import textwrap
import unittest

import yaml

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
WORKFLOWS = sorted(glob.glob(os.path.join(REPO, ".github", "workflows", "*.y*ml")))

FORBIDDEN_TRIGGERS = ("pull_request", "pull_request_target", "workflow_run")
REQUIRED_IF = ("github.ref == 'refs/heads/cloud-project'", "github.event_name != 'pull_request'")


def triggers(workflow):
    # YAML 1.1 reads the bare key `on` as the boolean true
    on = workflow.get("on", workflow.get(True))
    if isinstance(on, str):
        return {on}
    if isinstance(on, list):
        return set(on)
    return set(on or {})


def self_hosted(job):
    runs_on = job.get("runs-on", "")
    if isinstance(runs_on, dict):
        runs_on = runs_on.get("labels", [])
    if isinstance(runs_on, str):
        runs_on = [runs_on]
    return any("self-hosted" in str(label) for label in runs_on)


def violations(workflow, name="workflow"):
    found = []
    jobs = workflow.get("jobs") or {}
    hosted = [j for j, job in jobs.items() if self_hosted(job)]
    if not hosted:
        return found
    for trigger in sorted(triggers(workflow) & set(FORBIDDEN_TRIGGERS)):
        found.append(f"{name}: trigger {trigger} in a workflow with self-hosted jobs ({', '.join(hosted)})")
    for j in hosted:
        cond = " ".join(str(jobs[j].get("if", "")).split())
        for required in REQUIRED_IF:
            if required not in cond:
                found.append(f"{name}: job {j}: if: lacks {required!r} (actual: {cond!r})")
        if "||" in cond:
            found.append(f"{name}: job {j}: if: contains || (actual: {cond!r})")
    return found


PROD_GATE_IF = "needs.prod-gate.outputs.live == 'true'"


def prod_gate_violations(workflow, name="workflow"):
    """Jobs that deploy to or verify production run only when prod-gate says
    deploy/envs/prod.json is live: they need prod-gate and test its output with
    && (an || could bypass it), and prod-gate reads that file."""
    found = []
    jobs = workflow.get("jobs") or {}
    prod = [j for j, job in jobs.items()
            if job.get("environment") == "production" or j in ("deploy-prod", "verify-prod")]
    if not prod:
        return found
    gate = jobs.get("prod-gate")
    if gate is None:
        return [f"{name}: production jobs ({', '.join(prod)}) but no prod-gate job"]
    if "deploy/envs/prod.json" not in yaml.safe_dump(gate):
        found.append(f"{name}: prod-gate does not read deploy/envs/prod.json")
    for j in prod:
        needs = jobs[j].get("needs", [])
        needs = [needs] if isinstance(needs, str) else needs
        cond = " ".join(str(jobs[j].get("if", "")).split())
        if "prod-gate" not in needs:
            found.append(f"{name}: job {j}: needs lacks prod-gate (actual: {needs!r})")
        if PROD_GATE_IF not in cond:
            found.append(f"{name}: job {j}: if: lacks {PROD_GATE_IF!r} (actual: {cond!r})")
        if "||" in cond:
            found.append(f"{name}: job {j}: if: contains || (actual: {cond!r})")
    return found


def load(text):
    return yaml.safe_load(textwrap.dedent(text))


GOOD = """
on:
  push:
    branches: [cloud-project]
  workflow_dispatch:
jobs:
  build:
    runs-on: ubuntu-latest
  deploy:
    if: github.event_name != 'pull_request' && github.ref == 'refs/heads/cloud-project' && vars.X == 'true'
    runs-on: [self-hosted, team02, ops]
"""


class Fixtures(unittest.TestCase):
    def test_good_fixture_passes(self):
        self.assertEqual(violations(load(GOOD)), [])

    def test_pull_request_trigger_found(self):
        for trigger in FORBIDDEN_TRIGGERS:
            with self.subTest(trigger=trigger):
                text = GOOD.replace("  workflow_dispatch:", f"  workflow_dispatch:\n  {trigger}:")
                found = violations(load(text))
                self.assertEqual(len(found), 1, found)
                self.assertIn(f"trigger {trigger}", found[0])

    def test_trigger_list_form_found(self):
        text = GOOD.replace(
            "on:\n  push:\n    branches: [cloud-project]\n  workflow_dispatch:", "on: [push, pull_request]")
        found = violations(load(text))
        self.assertEqual(len(found), 1, found)

    def test_missing_ref_condition_found(self):
        text = GOOD.replace(" && github.ref == 'refs/heads/cloud-project'", "")
        found = violations(load(text))
        self.assertEqual(len(found), 1, found)
        self.assertIn("refs/heads/cloud-project", found[0])

    def test_missing_pull_request_exclusion_found(self):
        text = GOOD.replace("github.event_name != 'pull_request' && ", "")
        found = violations(load(text))
        self.assertEqual(len(found), 1, found)
        self.assertIn("pull_request", found[0])

    def test_or_found(self):
        text = GOOD.replace(" && vars.X", " || vars.X")
        found = violations(load(text))
        self.assertEqual(len(found), 1, found)
        self.assertIn("||", found[0])

    def test_self_hosted_string_label_found(self):
        text = GOOD.replace("[self-hosted, team02, ops]", "self-hosted").replace(
            "github.event_name != 'pull_request' && ", "")
        self.assertEqual(len(violations(load(text))), 1)

    def test_hosted_only_workflow_may_run_on_pull_requests(self):
        text = "on: [push, pull_request]\njobs:\n  a:\n    runs-on: ubuntu-latest\n"
        self.assertEqual(violations(load(text)), [])


PROD = """
on:
  push:
    branches: [cloud-project]
jobs:
  prod-gate:
    runs-on: ubuntu-latest
    steps:
      - run: python3 -c 'print(open("deploy/envs/prod.json").read())'
  deploy-prod:
    needs: [build, prod-gate]
    if: github.event_name != 'pull_request' && github.ref == 'refs/heads/cloud-project' && needs.prod-gate.outputs.live == 'true'
    runs-on: [self-hosted, team02, ops]
    environment: production
  verify-prod:
    needs: [deploy-prod, prod-gate]
    if: github.event_name != 'pull_request' && github.ref == 'refs/heads/cloud-project' && needs.prod-gate.outputs.live == 'true'
    runs-on: [self-hosted, team02, ops]
"""


class ProdGateFixtures(unittest.TestCase):
    def test_good_fixture_passes(self):
        self.assertEqual(prod_gate_violations(load(PROD)), [])

    def test_missing_condition_found(self):
        text = PROD.replace(" && needs.prod-gate.outputs.live == 'true'\n    runs-on: [self-hosted, team02, ops]\n    environment",
                            "\n    runs-on: [self-hosted, team02, ops]\n    environment")
        found = prod_gate_violations(load(text))
        self.assertEqual(len(found), 1, found)
        self.assertIn("deploy-prod", found[0])

    def test_missing_needs_found(self):
        text = PROD.replace("needs: [deploy-prod, prod-gate]", "needs: [deploy-prod]")
        found = prod_gate_violations(load(text))
        self.assertEqual(len(found), 1, found)
        self.assertIn("verify-prod", found[0])

    def test_or_found(self):
        text = PROD.replace("&& needs.prod-gate", "|| needs.prod-gate", 1)
        self.assertEqual(len(prod_gate_violations(load(text))), 1)

    def test_gate_job_missing_found(self):
        text = PROD.replace("prod-gate:\n    runs-on", "other:\n    runs-on")
        found = prod_gate_violations(load(text))
        self.assertIn("no prod-gate job", found[0])

    def test_gate_without_prod_json_found(self):
        text = PROD.replace("deploy/envs/prod.json", "deploy/envs/staging.json")
        found = prod_gate_violations(load(text))
        self.assertEqual(len(found), 1, found)


class RepoWorkflows(unittest.TestCase):
    def test_workflows_found(self):
        self.assertTrue(WORKFLOWS, "no workflow under .github/workflows")

    def test_self_hosted_jobs_never_run_for_pull_requests(self):
        checked = 0
        for path in WORKFLOWS:
            with open(path) as f:
                wf = yaml.safe_load(f)
            name = os.path.relpath(path, REPO)
            with self.subTest(workflow=name):
                self.assertEqual(violations(wf, name), [])
            checked += sum(1 for job in (wf.get("jobs") or {}).values() if self_hosted(job))
        # delivery.yml (deploy and verify, staging and prod) and ops.yml
        self.assertGreaterEqual(checked, 5, "expected the self-hosted deploy jobs to be checked")

    def test_prod_jobs_wait_for_prod_live(self):
        path = os.path.join(REPO, ".github", "workflows", "delivery.yml")
        with open(path) as f:
            wf = yaml.safe_load(f)
        self.assertEqual(prod_gate_violations(wf, "delivery.yml"), [])
        self.assertTrue({"deploy-prod", "verify-prod"} <= set(wf["jobs"]), "prod jobs not found")


if __name__ == "__main__":
    unittest.main()
