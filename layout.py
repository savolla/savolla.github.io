"""Force layout computed at build time, so the browser never simulates anything."""

import numpy as np


def layout(count, edges, dim, spacing=30.0):
    rng = np.random.default_rng(1)  # same notes, same picture
    pos = rng.uniform(-1, 1, (count, dim)) * spacing * count ** (1 / dim)
    a, b = (
        (np.array(x, dtype=int) for x in zip(*edges))
        if edges
        else (np.array([], int), np.array([], int))
    )
    rounds = 250
    for step in range(rounds):
        # repulsion against a fresh random sample each round: cost grows linearly, not with the square
        other = pos[rng.choice(count, min(count, 300), replace=False)]
        move = np.zeros_like(pos)
        for i in range(0, count, 1000):
            d = pos[i : i + 1000, None, :] - other[None, :, :]
            dist2 = np.maximum((d * d).sum(-1), 1.0)
            move[i : i + 1000] = (d * (spacing**2 / dist2)[..., None]).sum(1) * (
                count / len(other)
            )
        d = pos[a] - pos[b]
        pull = d * np.linalg.norm(d, axis=1, keepdims=True) / spacing
        np.add.at(move, a, -pull)
        np.add.at(move, b, pull)
        move -= pos  # gravity keeps unlinked notes close
        length = np.maximum(np.linalg.norm(move, axis=1, keepdims=True), 1e-9)
        limit = spacing * count ** (1 / dim) * 0.2 * (1 - step / rounds) + 0.5
        pos += move / length * np.minimum(length, limit)
    return np.round(pos - pos.mean(0), 1).tolist()
