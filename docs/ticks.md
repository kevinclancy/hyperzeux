# How a tick works

Time passes in *ticks*, 60 per second. The rules come from the [Mathematical Model of Computer
Games](https://kevinclancy.github.io/modelling-computer-games/) series, whose central idea is that everything on a tick happens
**at the same instant**. The code is in [`Board.step`](../lib/core/Board.ml).

## The three steps

1. **Receive.** Each agent learns what reached it since the last tick: bumps, messages, and key presses, in that order. (Replies
   have arrived by now too.) Any of these can cause it to change states.
2. **Decide.** Each agent that is ready to act resumes its script, which runs until it requests an action: walking or waiting.
3. **Act.** The board performs every action at once.

While agents are deciding, they all see the board as it was when the tick began. Agents do have to be processed in *some* order,
but that order never affects the outcome.

## Movement

All moves are judged against the state of the board at the beginning of the tick:

| The destination is... | Result |
| --- | --- |
| solid, or off the edge of the board | The move fails. |
| occupied by another agent | The move fails, and the other agent is bumped. This is true **even if the other agent is leaving** on the same tick. |
| free, and wanted by one agent | The move succeeds. |
| free, and wanted by several agents | One of them, chosen at random with equal odds, succeeds. The others fail, and bump the winner. |

Consequently, two agents can never occupy the same cell or swap places.

A walk takes time: an agent of speed 1 takes 10 steps per second. Its script finds out whether the walk succeeded when the
agent is next ready to act. `Walking.walk` tries again until it succeeds, and `Walking.try_walk` returns the result.

## Messages and replies

A message sent on one tick is received on the next one, by every agent that is listening to the channel at that time. Messages
that nobody is listening for are lost. To catch that kind of mistake, pass `~expected_subscribers:1` to `Channel.create`.

- Messages sent by one agent are received in the order that it sent them.
- Messages sent on the same tick by different agents are received in a random order, which may be different for each listener.

To ask a question, include a `Reply.t` in the message and call `Script.await` on it. The agent that answers calls `board.fulfil`.
Replies take one tick to arrive, just like messages. An ordinary `bool ref` would *not* work that way: whether it was noticed on the
same tick or the next would depend on which agent happened to go first.

The same goes for `Puppet.set_color`, whose effect other agents notice on the next tick.

## Changing states

When an agent changes states, its current script is abandoned at the point where it was waiting. The waiting function raises
`Script.Cancelled`, so a script can clean up using `Fun.protect`. `with_acquired` relies on this to release whatever it acquired.

Call `State.create` each time you enter a state, since a state holds the progress of its script. This is also why
`initial_state` is a function: each agent needs its own.

## Drawing

Drawing happens between ticks. A camera's `view` function is called right before its viewports are drawn, so that it sees the
board exactly as it's about to appear. The frame rate has no effect on the speed of the game.
