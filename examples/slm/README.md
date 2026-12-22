# A small language model in Silver

A character-level Transformer that trains and generates text on your GPU,
written entirely in Silver: tokenizer, kernels, hand-derived gradients, AdamW
and sampling. There is no autograd and no ML library.

Run it from the repository root:

```bash
agc run examples/slm/main.ag -I .
```

`#[kernel]` needs the stage0 compiler (`target/debug/agc` after
`cargo build -p agc`). Without a CUDA GPU the program falls back to the CPU,
which is slower (about 50 ms per step on 12 threads against 7 ms on an RTX 4050), so
lower `STEPS` in `main.ag` first. Add `-O2` to speed up the host side.

On an RTX 4050 with `-O2`, the 1,500 steps take about 10 seconds:

```
device: GPU
model: vocab=28 seq_len=32 d_model=64 n_heads=4 d_ff=128 n_layers=2
parameters: 71488, corpus: 1468 tokens
step 1: loss 3.821
step 150: mean loss 2.197
...
step 1500: mean loss 0.356
trained 1500 steps in 10052 ms
lm_head weights: uploads=1 downloads=0 dev_zeros=0
lm_head moments: uploads=0 downloads=0 dev_zeros=1

--- greedy ---
silver is the of the fire of the second star.
the compiler reads the is star.
the compiler reads the road, line by line,
```

The model has seen only 1.5 KB of text, so expect remixed lines from the
corpus with the odd misspelling.

## Files

| File | Contents |
| --- | --- |
| `tokenizer.ag` | Maps each distinct corpus byte to a token id and back. |
| `ops.ag` | The `#[kernel]` functions: matrix products, RMSNorm, causal attention, squared ReLU, softmax, their backward passes, and AdamW. |
| `model.ag` | Parameters, the forward and backward passes, and `train_step`. |
| `sampler.ag` | Greedy or temperature/top-k sampling, and the generation loop. |
| `main.ag` | The corpus, the training loop, transfer counts and sample completions. |

## Architecture

```
tokens ─ wte + wpe ─┬─ RMSNorm ─ causal attention ─ (+) ─┬─ RMSNorm ─ MLP ─ (+) ─ ... ─ RMSNorm ─ lm_head ─ logits
                    └────────────────────────────────┘   └──────────────────┘
                                      one block, repeated n_layers times
```

- Each block is pre-norm: `h = x + attention(norm(x))`, then `y = h + mlp(norm(h))`.
- The MLP is `d_model → d_ff → d_model` with a squared ReLU between the layers.
- Linear layers have no biases, and `lm_head` is not tied to `wte`.

`Block.forward` pushes the activations its gradient needs onto a tape.
`Block.backward` reads them in reverse order and updates each parameter as soon
as its gradient is ready, so parameter gradients are freed right after use.

One step trains on a single 32-token window, because the kernels have no batch
dimension. That is why the loss needs many cheap steps to fall.

## What stays in VRAM

A `Tensor` tracks which side holds its current bytes and copies only when the
other side reads them. In a training step:

- **Weights** are initialized on the host and uploaded once, by the first
  forward pass. Every later step updates them in place on the GPU.
- **AdamW moments** start as zeros, which the device fills itself. They never
  cross the bus.
- **Activations and gradients** are written and read only by kernels, and their
  VRAM is freed on drop without a download.
- **Tokens, targets and a one-hot token matrix** go up each step. The one-hot
  matrix gives the token embedding gradient as `one_hot^T @ dx`, so that
  gradient is also computed on the GPU.
- **Softmax probabilities** come down each step, for the loss.

The `uploads`, `downloads` and `dev_zeros` counts that `main.ag` prints after
training show this for the `lm_head` weights and their first moment.
