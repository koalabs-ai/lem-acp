#!/usr/bin/env python3
"""The agent of the recordings: a scripted ACP agent.

It says the same thing every time, so the recordings can be made again without an
account. What it does is real: it writes the files and runs the tests.
"""
import json, subprocess, sys, time

FIXED = '''def total(prices):
    result = 0
    for price in prices:
        result += price
    return result
'''
next_id = 100


def send(**message):
    print(json.dumps({"jsonrpc": "2.0", **message}), flush=True)


def update(update_kind, **fields):
    send(method="session/update", params={"sessionId": "demo", "update": {"sessionUpdate": update_kind, **fields}})


def say(text):
    for word in text.split(" "):
        update("agent_message_chunk", content={"type": "text", "text": word + " "})
        time.sleep(0.07)


def ask(method, **params):
    """Send a request to the editor and wait for its answer."""
    global next_id
    next_id += 1
    send(id=next_id, method=method, params={"sessionId": "demo", **params})
    for line in sys.stdin:
        message = json.loads(line)
        if message.get("id") == next_id and "method" not in message:
            return message


def tool(number, **fields):
    update("tool_call_update", toolCallId=number, **fields)


def fix(cwd):
    path = cwd.rstrip("/") + "/cart.py"
    say("The loop replaces `result` instead of adding to it.")
    update("tool_call", toolCallId="1", title="Edit cart.py", kind="edit", status="pending")
    old = ask("fs/read_text_file", path=path)["result"]["content"]
    time.sleep(0.6)
    ask("fs/write_text_file", path=path, content=FIXED)
    tool("1", status="completed", content=[{"type": "diff", "path": path, "oldText": old, "newText": FIXED}])
    time.sleep(1.2)
    command = "python3 -m unittest -q"
    call = {"toolCallId": "2", "title": "Run the tests", "kind": "execute", "rawInput": {"command": command}}
    update("tool_call", status="pending", **call)
    answer = ask("session/request_permission", toolCall=call, options=[
        {"optionId": "yes", "name": "Allow once", "kind": "allow_once"},
        {"optionId": "no", "name": "Reject", "kind": "reject_once"}])
    if answer["result"]["outcome"].get("optionId") == "yes":
        done = subprocess.run(command.split(), cwd=cwd, capture_output=True, text=True)
        lines = [l for l in done.stderr.splitlines() if l.strip("- ")]
        tool("2", status="completed" if done.returncode == 0 else "failed",
             content=[{"type": "content", "content": {"type": "text", "text": "\n".join(lines)}}])
        time.sleep(0.5)
        say("Fixed, and the tests pass.")


def hook(cwd):
    say("I will add a hook that runs the tests before each commit.")
    answer = ask("fs/write_text_file", path=cwd.rstrip("/") + "/.git/hooks/pre-commit",
                 content="#!/bin/sh\npython3 -m unittest -q\n")
    say("You rejected it, so I left the hook out." if "error" in answer else "The hook is ready.")


def main():
    cwd = "."
    for line in sys.stdin:
        message = json.loads(line)
        method, number = message.get("method"), message.get("id")
        if method == "initialize":
            send(id=number, result={"protocolVersion": 1, "agentCapabilities": {
                "promptCapabilities": {"embeddedContext": True}}})
        elif method == "session/new":
            cwd = message["params"]["cwd"]
            send(id=number, result={"sessionId": "demo"})
        elif method == "session/prompt":
            time.sleep(0.5)
            text = " ".join(b.get("text", "") for b in message["params"]["prompt"])
            if "hook" in text:
                hook(cwd)
            elif "why" in text:
                say("Because 0 changes nothing when you add to it: an empty cart then costs 0.")
            else:
                fix(cwd)
            send(id=number, result={"stopReason": "end_turn"})


main()
