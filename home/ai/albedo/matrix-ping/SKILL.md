---
name: matrix-ping
description: Ping the user on Matrix, and get replies. Use when she asks for Matrix pings, or says she's walking away.
---

# Matrix ping

Run in a python cell. Keep messages short: what happened, what you need. You can receive replies from matrix, so you can get answers to questions.

## Notify when done

When the work is finished or failed, send one ping:

```python
r = await mcp.call("meow/notify", message="Done: <result>\n\n_Not replyable_")
print(r)
```

`isError` true means it was not sent. Inform the user.

## Need input

1. Subscribe first, once per session. Then send:

```python
if not any(s.server == "meow" for s in await mcp.events.subscriptions()):
    await mcp.events.subscribe("meow", "reply", {})
r = await mcp.call("meow/notify", message="<question>\n\n_Replyable: use Reply or a thread_")
print(r)
```

2. End your turn. Don't loop or sleep. Albedo polls and wakes you.
3. The answer is `data.text` in the `mcp:meow` event. `data.message_id` is the message she answered.

### Clear options: use `ask`

If there is a clear set of options, send a poll instead of `notify`. Subscribe first like above. 2-20 options, plain text:

```python
r = await mcp.call("meow/ask", question="<question> (replyable: vote or Reply)", options=["<a>", "<b>"])
print(r)
```

`data.text` is the option she picked, or her written reply. For open questions use `notify`.

## Always say if replyable

End every message with one:

- Subscribed: `_Replyable: use Reply or a thread_`
- Poll: `(replyable: vote or Reply)`, in the question
- Not subscribed: `_Not replyable_`
