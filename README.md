# decision-backend-http

HTTP backends for [`decision-protocol`](https://github.com/egao1980/decision-protocol): System One servers, the OpenAI Decisions API and the Gemini Decisions API.

| Constructor | Target | Auth | Capabilities |
|---|---|---|---|
| `make-http-decision-backend` | `http://127.0.0.1:8009` (Kev), or any `/v1/systemone` server | none / optional bearer | `:batch :permute :separate` |
| `make-jev-decision-backend` | `https://api.typesafe.ai` | `TYPESAFE_API_KEY` or a `secret-ref` | `:batch :box :images` |
| `make-openai-decision-backend` | `https://api.openai.com/v1/decisions`, `gpt-6-luna` | `OPENAI_API_KEY` or a `secret-ref` | `:batch :images` |
| `make-gemini-decision-backend` | `https://generativelanguage.googleapis.com/v1beta/decisions`, `gemini-decision-2` | `GEMINI_API_KEY` or a `secret-ref` | `:batch :images :audio :video :documents` |

An API key from the environment goes only to its vendor's https host (0.2.1): `TYPESAFE_API_KEY` to `api.typesafe.ai` and `api.us.typesafe.ai`, `OPENAI_API_KEY` to `api.openai.com`, `GEMINI_API_KEY` to `generativelanguage.googleapis.com`. For a proxy pass `:api-key` or `:secret-ref`. Keys in a `.env` file: `(cl-stack-config:load-dotenv #p".env")` before you make the backend. Kev reads `KEV_API_KEY`.

Pass `:capabilities` for another server, e.g. `'(:batch :none)` for one that takes `allow_none`. Wire `confidence` is discarded, except for a box; answers keep the full mass.

```lisp
(asdf:load-system "decision-backend-http")

(decision-backend-http:use-http-decision-backend
 :base-url "http://127.0.0.1:8009"
 :default-model "kev-4b")

;; Hosted Jev — same client, pinned model, bearer from a secret-ref.
(decision-backend-http:make-jev-decision-backend
 :secret-ref (secrets-protocol:make-secret-ref :name "typesafe" :key "api-key")
 :secret-store store)

(decision-protocol:decide
 decision-protocol:*decision-backend*
 (decision-protocol:make-decision-request
  :state "tenant=acme"
  :questions (list (decision-protocol:make-choice-question
                    :id :risk
                    :instructions "Allow this effect?"
                    :criteria '((:allow . "proceed") (:deny . "stop"))))
  :model :kev-latest))
```

## Images and boxes (0.2.0)

A `decision-image` in the state, the instructions or a choice description becomes a System One asset (octets only), or an OpenAI image part (octets or URL; not in descriptions). In OpenAI JSON input the image is named `image N` and follows as a labelled part. The yes/no texts of a binary question go into the instructions there, because a predicate has no field for them.

```lisp
(decision-protocol:decide
 (decision-backend-http:make-jev-decision-backend :default-model "jev-1.16.0")
 `(:state (("photo" . ,(decision-protocol:make-decision-image :octets octets :format :jpeg)))
   :questions ((:type :noul :id :there :instructions "Is there a mug in `photo`?")
               (:type :box :id :mug :instructions "the mug in `photo`"))))
```

Gemini (0.3.0) takes media in the state only, up to 1,000 questions, and 255 options or levels. The state becomes JSON text with `image 1`, `audio 2` and so on in place of the media, followed by the labelled media. Its replies name no model, so the result records the one you asked for. Audio, video and PDF since 0.4.0.

## Option order, separate, permute

The options of a choice question are sent in your order (0.4.0). Before, they were sent alphabetically, so an answer can differ from 0.3.1: with the same question OpenAI gave one option 0.97 in one order and 0.82 in another. Gemini sorts them itself.

`decide-separate` and `permute` work on every service. Kev answers them in one call (`:separate`, `:permute`); the others get one request per question or per order.

## Errors

| Reply | Condition |
|---|---|
| 422, or an answer without its probabilities | `decision-schema-error` |
| 429 | `decision-rate-limited` with `retry-after` |
| 408, 504, client timeout | `decision-timeout` |
| other 4xx | `decision-error` |
| other 5xx, no connection | `decision-unavailable` |

The message has the server's text (`detail` or `error`). One question refused by OpenAI is a `refused-answer`, not an error.

Tests inject `request-fn`, which returns `(values status body retry-after)` — no live server required.

```bash
sbcl --load examples/systemone.lisp          # fixture
DECISION_LIVE=1 sbcl --load examples/systemone.lisp   # local Kev
```

```lisp
(asdf:test-system "decision-backend-http")
```

## License

MIT
