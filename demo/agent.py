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
mcp_servers = []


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


def status_demo(cwd):
    """What a real agent sends about itself: enough to fill the status line
    and M-x acp-status, without a real account. Returns the tokens of this
    turn, for MAIN to put in the result of session/prompt."""
    update("usage_update", used=24000, size=200000, cost={"amount": 0.45, "currency": "USD"})
    update("session_info_update", title="Fix the shopping cart")
    say("Model, effort, context and cost now show in the status line.")
    return {"inputTokens": 1200, "outputTokens": 350, "totalTokens": 1550}


def looks(cwd):
    say("Here is **bold**, *italic*, `inline code`, and a [link](https://agentclientprotocol.com).")
    time.sleep(0.3)
    call = {"toolCallId": "3", "title": "Check the tests", "kind": "execute",
            "rawInput": {"command": "python3 -m unittest -q"}}
    update("tool_call", status="pending", **call)
    time.sleep(1.0)
    tool("3", status="completed",
         content=[{"type": "content", "content": {"type": "text", "text": "3 passed"}}])
    time.sleep(0.4)
    say("All good. Here it is as one block, coloured like Python:")
    say("\n\n```python\ndef total(prices):\n    return sum(prices)\n```\n")


def style_demo(cwd):
    """The "style" scene: a short answer with a heading, bold
    text, a list and a code block, a plan of three steps, one tool call, one
    permission question, the user's answer, then done. The same text, every
    look, so the pictures can be put side by side."""
    # One SAY call, not four: it sends each word with a trailing space, so
    # the last word of one call leaks a leading space onto the first line
    # of the next. Lisp, not Python: Lem's own language, its mode is never
    # not loaded, so the block is coloured without opening a file first.
    say("## Fix\n"
        "The **loop** replaces instead of adding:\n"
        "- read the file\n- edit it\n\n"
        "```cl\n(defun double (x)\n  (* x 2))\n```\n")
    update("usage_update", used=40, size=100)
    time.sleep(0.3)
    update("plan", entries=[{"content": "Read the file", "status": "completed"},
                            {"content": "Edit it", "status": "in_progress"},
                            {"content": "Run the tests", "status": "pending"}])
    # Long enough for the recording to show C-c C-p's popup, over the plan,
    # before the question arrives and must never be covered by it.
    time.sleep(2.5)
    call = {"toolCallId": "9", "title": "Run the tests", "kind": "execute",
            "rawInput": {"command": "python3 -m unittest -q"}}
    update("tool_call", status="pending", **call)
    answer = ask("session/request_permission", toolCall=call, options=[
        {"optionId": "yes", "name": "Allow once", "kind": "allow_once"},
        {"optionId": "no", "name": "Reject", "kind": "reject_once"}])
    if answer["result"]["outcome"].get("optionId") == "yes":
        tool("9", status="completed",
             content=[{"type": "content", "content": {"type": "text", "text": "3 passed"}}])
        time.sleep(0.4)
        update("plan", entries=[{"content": "Read the file", "status": "completed"},
                                {"content": "Edit it", "status": "completed"},
                                {"content": "Run the tests", "status": "completed"}])
        say("Done.")


def working_demo(cwd):
    """The "working" scene: a short answer, about six
    seconds of work with one tool call, then done. The same text, every
    *working-animation* style, so the pictures can be put side by side."""
    say("Checking the tests before changing anything.")
    time.sleep(1.5)
    call = {"toolCallId": "20", "title": "Run the tests", "kind": "execute",
            "rawInput": {"command": "python3 -m unittest -q"}}
    update("tool_call", status="pending", **call)
    time.sleep(3.0)
    tool("20", status="completed",
         content=[{"type": "content", "content": {"type": "text", "text": "3 passed"}}])
    time.sleep(1.5)
    say("All good.")


def reading(cwd, text):
    if "does the loop do" in text:
        say("It should add each price to the running total.")
    elif "is it wrong" in text:
        say("The loop replaces the running total with the price it is on,\n"
            "instead of adding to it.\n"
            "Each price pushes the one before it out, so only the last price\n"
            "in the cart ever survives.\n"
            "A total that accumulates needs `+=`, not `=`.\n"
            "Every cart in the shop has been costing less than it should.")
    elif "is the fix" in text:
        say(f"The line to change is `{cwd.rstrip('/')}/cart.py:4`.")
    else:
        say("You are welcome.")


def hook(cwd):
    say("I will add a hook that runs the tests before each commit.")
    answer = ask("fs/write_text_file", path=cwd.rstrip("/") + "/.git/hooks/pre-commit",
                 content="#!/bin/sh\npython3 -m unittest -q\n")
    say("You rejected it, so I left the hook out." if "error" in answer else "The hook is ready.")


def image_call(server, method, params):
    """One request to lem-acp-image's tool server, started like the real one is."""
    process = subprocess.Popen([server["command"], *server["args"]],
                                stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True, bufsize=1)
    process.stdin.write(json.dumps({"jsonrpc": "2.0", "id": 1, "method": method, "params": params}) + "\n")
    process.stdin.flush()
    reply = json.loads(process.stdout.readline())
    process.stdin.close()
    process.terminate()
    return reply


def look():
    """Ask the Lisp that is running right now, through its own tool server."""
    server = next((s for s in mcp_servers if s["name"] == "lem-acp-image"), None)
    if not server:
        say("The image tools are off here.")
        return
    say("Let me ask the running Lem.")
    code = '(format nil "~{~A~^, ~}" (mapcar (function lem:buffer-name) (lem:buffer-list)))'
    reply = image_call(server, "tools/call", {"name": "evaluate", "arguments": {"code": code}})
    text = reply.get("result", {}).get("content", [{}])[0].get("text", "(no answer)")
    say(f"It told me: {text}")


def main():
    global mcp_servers
    cwd = "."
    for line in sys.stdin:
        message = json.loads(line)
        method, number = message.get("method"), message.get("id")
        if method == "initialize":
            send(id=number, result={"protocolVersion": 1, "agentCapabilities": {
                "promptCapabilities": {"embeddedContext": True}}})
        elif method == "session/new":
            cwd = message["params"]["cwd"]
            mcp_servers = message["params"].get("mcpServers", [])
            send(id=number, result={"sessionId": "demo", "modes": {
                "currentModeId": "build", "availableModes": [{"id": "build", "name": "Build"}]},
                "configOptions": [
                    {"id": "model", "category": "model", "currentValue": "glm",
                     "options": [{"value": "glm", "name": "GLM-5.3 Flash"}]},
                    {"id": "effort", "category": "thought_level", "currentValue": "low",
                     "options": [{"value": "low", "name": "low"}]}]})
        elif method == "session/prompt":
            time.sleep(0.5)
            usage = None
            text = " ".join(b.get("text", "") for b in message["params"]["prompt"])
            if "style" in text:
                style_demo(cwd)
            elif "working" in text:
                working_demo(cwd)
            elif "does the loop do" in text or "is it wrong" in text or "is the fix" in text \
                    or "thanks" in text:
                reading(cwd, text)
            elif "hook" in text:
                hook(cwd)
            elif "why" in text:
                say("Because 0 changes nothing when you add to it: an empty cart then costs 0.")
            elif "look" in text:
                looks(cwd)
            elif "open" in text:
                look()
            elif "doing" in text:
                usage = status_demo(cwd)
            else:
                fix(cwd)
            result = {"stopReason": "end_turn"}
            if usage:
                result["usage"] = usage
            send(id=number, result=result)


main()
