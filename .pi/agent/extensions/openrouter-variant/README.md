# openrouter-variant

Appends an OpenRouter routing variant to outgoing request model IDs, `:floor`
by default, with a per-session override.

```
/model openrouter/z-ai/glm-5.4       ->  wire model: z-ai/glm-5.4:floor
/openrouter-variant nitro            ->  wire model: z-ai/glm-5.4:nitro
```

## Use

| Command                                            | Effect                                                                         |
|----------------------------------------------------|--------------------------------------------------------------------------------|
| `/openrouter-variant`                              | Show the effective variant and whether it is the default or a session override |
| `/openrouter-variant floor\|nitro\|online\|exacto` | Override for this session                                                      |
| `/openrouter-variant none`                         | Send plain model IDs for this session                                          |
| `/openrouter-variant reset`                        | Drop the override, back to the default (`floor`)                               |

Overrides are stored as a session entry, so they follow the active branch,
survive resume, and are copied with history on fork. The footer/status shows
`or:<variant>` while an OpenRouter model is selected.

The default lives in `DEFAULT_VARIANT` in `index.ts`.

## Behavior

- Only rewrites `payload.model`; no provider-routing body parameters.
- Applies only when the selected model's provider is `openrouter`, or its
  `baseUrl` points at `openrouter.ai`.
- Model IDs that already carry a `:` suffix (`:free`, `:batch`, an explicit
  `:nitro`) pass through untouched.
- Works with `pi-acp` / agent-shell: the variant is added by pi right before the
  request, so clients keep listing and selecting plain model IDs.
- A virtual model whose provider is not OpenRouter is not detected (the routed
  physical model is only known after dispatch).

## Test

```sh
node test.mjs
```
