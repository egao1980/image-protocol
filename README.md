# image-protocol

Image decoding and encoding for [cl-stack](https://github.com/egao1980/cl-stack): one CLOS API over several format backends at once. Brief: [`cl-stack/docs/capabilities/image.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/image.md) ([#275](https://github.com/egao1980/cl-stack/issues/275)); research: [`docs/research/image-libraries.md`](https://github.com/egao1980/cl-stack/blob/main/docs/research/image-libraries.md).

```lisp
(stack-image:decode-image #p"photo.jpg" :orient t)      ; ⇒ #S(IMAGE :WIDTH … :FORMAT :RGB …)
(stack-image:probe-image octets)                         ; size / format, no pixels decoded
(stack-image:encode-image image :png)                    ; ⇒ octets
(stack-image:convert-image image :rgba)
```

| | |
|---|---|
| Pixels | `image`: interleaved, row-major, top-left, no stride, **straight alpha**, depth 8 (16 / float reserved) |
| Untrusted by default | `*image-limits*` (16384² / 2²⁸ px / 1000 frames / 512 MiB / 256 MiB input). Backends check them after the header probe, **before allocating**. `*enabled-formats*` defaults to PNG, JPEG, GIF and BMP. |
| Detection | `sniff-format` uses an extensible table of masked signatures. TGA is never sniffed. A declared format that disagrees with the data gives the warning `image-format-mismatch`. |
| Dispatch | Highest backend priority first, `*backend-preference*` overrides. No silent fallback: `try-next-backend` and `use-value` are restarts. |
| Conversion | Done in the protocol for every backend: BT.601 gray, rounded 16→8, alpha added as 255 |
| Metadata | EXIF orientation is read (`exif-orientation`) and not applied unless `:orient t` / `apply-orientation` |
| Animation | `decode-frames` → composited `image-frame`s with `delay-ms`, plus `loop-count`; `map-frames` |
| Encoding | `:quality :compression-level :subsampling :progressive :loop-count :retina :backend-options`, with defaults JPEG 90 and PNG 6 (subsampling is the backend's unless asked). Unknown keys are errors. An option a backend can't honour gives the warning `image-option-ignored`, or the error `image-unsupported-option` under `*strict-options*`. |

## Icon files (0.5.0)

`.ico` and `.icns` hold one picture in several sizes. `encode-image` takes the sizes as a list (or an `image-sequence`), and `icon-images` makes them from one large square image:

```lisp
(let ((logo (stack-image:decode-image #p"logo-1024.png")))
  (stack-image:encode-image (stack-image:icon-images logo :ico) :ico)               ; 16 24 32 48 64 256
  (stack-image:encode-image (stack-image:icon-images logo :icns) :icns :retina t))  ; 16 32 64 128 256 512 1024
(stack-image:decode-image #p"app.ico" :formats '(:ico))   ; the largest image
(stack-image:decode-frames #p"app.ico" :formats '(:ico))  ; all of them, each of its own size
```

| | |
|---|---|
| Images | One image, a list or an `image-sequence`, in any order. The backend gets them smallest first, so the file does not depend on the order. Two images of one size, or none, signal `image-encode-error`. So does a size the format cannot hold |
| `icon-images image format &key sizes filter backend` | Square copies of a square image, through `resize-image`. The default sizes stop at the image's own: an icon is never enlarged, and a larger size in `:sizes` is an `image-invalid-argument` |
| `:retina t` | `:icns` only: each image is also stored as the 2x version of the size half as large. Use it for an application's icon |
| Decoding | Both formats are off by default, as every format beyond the usual four: name them in `:formats` or `*enabled-formats*` |
| Other formats | Several images for `:png` and the like signal `image-unsupported-feature` |

The codecs are in [`image-backend-lisp`](https://github.com/egao1980/image-backend-lisp) 0.2.0.

## Editing operations

Pillow's most used calls. They are eager and functional: each returns a new `image` and leaves its input unchanged. When there is nothing to do, the input itself comes back. They work on 8-bit images of any pixel format and keep the format and metadata. Pure Lisp, so they run with any backend or none.

```lisp
(stack-image:resize-image img 800 600)                     ; :filter :lanczos3 (default)
(stack-image:resize-image img 80 60 :filter :bilinear :reducing-gap 2)
(stack-image:thumbnail img 128 128)                        ; keep aspect, never enlarge
(stack-image:fit-image img :max-width 1536 :max-height 1536) ; one or both sides; :enlarge t
(stack-image:fit-image img :max-width 2576 :max-height 2576 :max-pixels 3700000) ; + a pixel budget
(stack-image:crop-image img 10 20 100 50)                  ; x y width height
(stack-image:rotate-image img 90)                          ; counter-clockwise, multiples of 90
(stack-image:flip-image img :horizontal)                   ; or :vertical
(stack-image:composite-image background logo :x 16 :y 16)  ; Porter-Duff over
```

| Operation | Pillow | Notes |
|-----------|--------|-------|
| `resize-image image w h &key filter reducing-gap linear backend` | `resize((w, h), filter, reducing_gap=…)` | Filters (`+resize-filters+`): `:nearest` `:box` `:bilinear` `:bicubic` `:lanczos3`. Samples equal Pillow 11.3's, byte for byte: the same separable convolution in 22-bit fixed point (the kernel widens with the reduction, is clipped at the edges and normalised), each pass rounded to 8 bits, colour premultiplied by alpha in 8 bits (so transparent pixels do not bleed), and `:nearest` picking the same pixel at exact ties. `:reducing-gap` box-reduces by an integer factor first, which makes reductions of 4× and more faster (since 0.3.1: 2048² → 512² RGB bicubic in 24 ms with a gap of 2 against 46 ms without, on an M-series Mac); a float gap counts as the decimal it prints as, so `1.7`, a single float, is Python's `1.7`. As in Pillow, not for images with alpha (Pillow resizes their premultiplied copy without the gap). `:linear t` resamples in linear light, in floats (Pillow has no equivalent). The output size is checked against `*image-limits*` |
| `thumbnail image max-w max-h &key filter reducing-gap backend` | `thumbnail((max-w, max-h))` | Pillow's size rounding (in doubles, so near ties go the same way); `reducing-gap` defaults to 2 as in Pillow, so an image with alpha is resized without it. The filter defaults to Lanczos3 here (Pillow: bicubic) |
| `fit-image image &key max-width max-height max-pixels enlarge filter backend` | — | Scale to the side bounds, rounded half up (#3), and to a pixel budget (#6, see below) |
| `crop-image image x y w h` | `crop((x, y, x + w, y + h))` | The region must lie inside the image |
| `rotate-image image degrees` | `rotate(degrees, expand=True)` / `transpose(ROTATE_*)` | Multiples of 90, counter-clockwise; negative values turn clockwise |
| `flip-image image :horizontal / :vertical` | `transpose(FLIP_LEFT_RIGHT / FLIP_TOP_BOTTOM)` | |
| `composite-image dst src &key x y operator` | `alpha_composite(dst, src)` | `:over` only. Pillow's 7-bit fixed-point blend, so results equal Pillow's byte for byte. The result is in DST's format, SRC is converted to match, and the parts outside DST are clipped (offsets may be negative) |

Parity is tested against Pillow 11.3 byte for byte: `tests/pillow-parity.py` writes `tests/pillow-parity.sexp` (300 resizes of noise images in every format, with every filter, with and without a reducing gap, decimal gaps such as `1.7` and reductions of 4× and 8× included; 300 thumbnail sizes; composites with alpha 0, 255 and in between). `pillow-parity.py --random N` writes a stress set that `IMAGE_PROTOCOL_PARITY=file cl-repo test` runs instead.

A bad argument signals `image-invalid-argument`, with `image-invalid-argument-operation`, `-argument`, `-value` and `-reason`. A depth-16 or float image signals `image-unsupported-feature`, since 0.4.1 also in `convert-image` and `apply-orientation` (unless there is nothing to do and they return the image itself). Arbitrary-angle rotation, drawing and text are not covered.

### Pixel budget for vision models (0.4.0)

`fit-image`'s `:max-pixels` keeps width × height within a budget, for models that limit area as well as sides: a 300 dpi A4 scan (2480 × 3508) and a 12 MP photo (4032 × 3024) are both under 3600 px a side but far over 3.7 MP.

| | |
|---|---|
| Bounds | `:max-width`, `:max-height`, `:max-pixels`, at least one; all given hold. A budget alone never enlarges, unless `:enlarge t` |
| Rounding | The side bounds give a size as before (rounded half up). When it is over the budget, the long side becomes the largest N whose short side, the exact short / long × N rounded half up (at least 1), gives N × short ≤ `:max-pixels` without passing the side-bound size. Exact integer arithmetic, so the budget is never exceeded, the short side is within half a pixel of the exact aspect ratio, and every implementation gives the same size |
| Examples | 4032 × 3024 with `:max-width 2576 :max-height 2576 :max-pixels 3700000` → 2220 × 1665 (2221 would give 1666 and 3 700 186 px); 2480 × 3508 → 1617 × 2287 |
| Backends | The size is computed in the protocol and resized through `resize-image`, so `:backend` (e.g. image-backend-stb's native path) works as for the side bounds |
| Filter | For large reductions `:filter :box` averages areas (OpenCV's `INTER_AREA` for integer factors); the default `:lanczos3` with a reducing gap of 2 is sharper |

Budgets the providers document (December 2026):

| Model | Bounds | Source |
|---|---|---|
| Claude 4.7 and later | 2576 px long edge, 4784 visual tokens of 28 × 28 px (≈ 3.75 MP): `:max-width 2576 :max-height 2576 :max-pixels 3700000` | [Claude vision](https://platform.claude.com/docs/en/build-with-claude/vision) |
| Other Claude models | 1568 px, 1568 tokens (≈ 1.23 MP): `:max-width 1568 :max-height 1568 :max-pixels 1150000` | same |
| OpenAI tile models, high detail | Fit 2048 × 2048, then the short side to 768: `:max-width 2048 :max-height 2048`, then a second `fit-image` on the short side | [OpenAI images and vision](https://developers.openai.com/api/docs/guides/images-vision) |
| OpenAI patch models, high detail | 32 px patches, 2,500 for most (≈ 2.56 MP), 2048 px max dimension: `:max-width 2048 :max-height 2048 :max-pixels 2500000` | same |

A pixel budget is not a token count: tokens count whole patches (Claude: ⌈w / 28⌉ × ⌈h / 28⌉), so 2220 × 1665 is within 3.7 MP but 80 × 60 = 4800 tokens, and the provider still scales it down a little. Where that matters, check the patch count of the result.

### Native fast path (0.3.0)

A backend can resize natively by specialising `backend-resize`. The pure-Lisp resampler stays the default and the reference, and Pillow parity holds only for it. So a backend resizes only when the caller names it: registering it, for decoding say, changes nothing.

```lisp
(stack-image:resize-image img 800 600 :filter :bicubic :backend stb)  ; this call
(let ((stack-image:*resize-backends* (list stb)))                     ; a scope
  (stack-image:thumbnail img 256 256))
```

| | |
|---|---|
| Designator | `:backend` of `resize-image`, `thumbnail` and `fit-image`, default `*resize-backends*` (NIL): NIL, a backend, or a list of backends tried in order. Anything else is an `image-invalid-argument` (argument `backend`) |
| Hook | `(backend-resize backend image width height &key filter reducing-gap linear)`. All three keys are always passed. `reducing-gap` is the one the pure-Lisp path applies, so it is NIL for images with alpha and for `:nearest`. NIL declines, and the method on `image-backend` always declines |
| Answer | A fresh `width` × `height` image in the input's format at depth 8. The result is a copy of the input (metadata, frame slots) with the answer's pixels. Any other answer signals `image-corrupt` with the backend |
| Fallback | When every backend declines, the result is 0.2.0's, sample for sample. The restart `try-next-backend` around each call treats that backend as declining |
| Unchanged | Every 0.2.0 check runs first. A same-size resize returns the image itself without calling a backend. No global state |

The exact rules (R1–R8) are in `src/ops.lisp`, "Backend fast path", and the tests are in `tests/resize-hook-test.lisp`. [`image-backend-stb`](https://github.com/egao1980/image-backend-stb) provides a method on `stb_image_resize2`, tested for closeness to this resampler, not byte equality.

Backends: [`image-backend-stb`](https://github.com/egao1980/image-backend-stb) (native, patched stb) and [`image-backend-lisp`](https://github.com/egao1980/image-backend-lisp) (pure CL).

## License

MIT
