# Tox clients in Haskell

This is a Tox client without a UI, built on top of hs-toxcore, hs-toxav, and
hs-toxsync. It supports chats, contacts, files, avatars, calls, export and
import, and account devices.

`Tox.Client.Update` applies events to client state and returns Tox commands as
pure functions. `Tox.Client.Network` drives Tox and plays call audio through
`Tox.AV.Playout` from hs-toxav.

## Echo bot

`tools/echobot.hs` echoes messages, audio, and video back to friends. It is a
Haskell port of the rs-toxcore-c echobot, named echobot-hs so clients can call
both:

```sh
bazel run -c opt //hs-tox/tools:echobot
```

Send `!help` to list the available call commands.
