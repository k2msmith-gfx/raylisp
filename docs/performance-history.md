# raylisp POC: performance history

10 December 2026

The SBCL ray tracer went from 6.7× slower than the Rust renderer to 1.03× slower on one core (1.12 to about 7.0 Mpix/s), and from 24× to 1.05× slower on all cores, in ten steps on 10 December 2026. The rendered image stayed byte-identical throughout.

## Background

raylisp is a Common Lisp port of a subset of the Rust `ray` renderer, written in pure SBCL to compare the two languages on the same workload. It was built on 30 July 2026 with hand-rolled single-float maths, four primitives (sphere, plane, rectangle, cuboid), a recursive integrator and a row-striped parallel renderer.

The first benchmark, on 2 August on an x86-64 machine, put Lisp 2.5× behind Rust on one core and 5.5× behind on twelve. The parallel render allocated 966 MB per frame and was limited by the garbage collector. The POC stopped there, and `ray` continued as a Rust kernel with a Scheme scene language.

The December work was prompted by a Reddit reply to a post about that result. The reply argued that fully type-declared, unboxed SBCL code should reach about 0.9 of C or Rust speed.

### How it was measured

- **Machine:** Apple M4 Pro, 12 cores (8 performance, 4 efficiency), SBCL 2.6.4 on arm64.
- **Workload:** the demo scene (9 shapes, 3 lights) at 1280×720, best of 5 renders, in megapixels per second.
- **Rust baseline:** `ray` at commit `a36e0138` (31 July 2026), same scene, same machine: 7.5 Mpix/s on one core and about 61 on all cores when first measured. It was re-measured after step 9 (see below).
- **Side-by-side runs:** for steps 9 and 10 the two renderers were run alternately within the same minutes, and the Rust lead is the ratio of those runs.
- **Correctness:** after every step the 328 unit checks passed and the output image was compared byte for byte with the image from before the work.

![The demo scene: glass, mirror and matte spheres, a cuboid and a rectangle on a ground plane under three lights](demo-scene.png)

The benchmark render: the demo scene at 1280×720, as produced after step 10. It is byte-identical to the render from the July baseline.

To reproduce the Lisp figures, run `sbcl --non-interactive --load examples/bench.lisp` from the repository root. The Rust figures cannot be reproduced from this repository: `ray` is private.

The comparison is not exactly like for like: the Rust renderer uses a bounding-volume hierarchy and the Lisp one tests every shape. With 9 shapes this was judged a small effect, and it was not measured. The Rust side is also a July snapshot that has had none of this tuning, so the result says that tuned SBCL can come close to untuned Rust on this workload, not that it matches tuned Rust.

## Performance at each step

Step 5, which touched the least-suspected code, gave the largest gain: 81% on one core.

| Step | Serial (Mpix/s) | Serial gain | Parallel (Mpix/s) | Allocated per frame | Rust lead, serial | Rust lead, parallel | Commit |
| --- | --- | --- | --- | --- | --- | --- | --- |
| July baseline | 1.12 |  | 2.53 | 3,962 MB | 6.7× | 24× | `47bb4bd` |
| 1. Zero allocation | 1.85 | +65% | 14.0 | 0 MB | 4.1× | 4.4× | `674d982` |
| 2. Read-once kernels | 1.98 | +7% | 15.3 | 0 MB | 3.8× | 4.0× | `674d982` |
| 3. `shape` as a struct | 2.61 | +32% | 19.3 | 0 MB | 2.9× | 3.2× | `043dfc9` |
| 4. Typed shadow-ray path | 2.85 | +9% | 22 | 0 MB | 2.6× | 2.8× | `4b74f93` |
| 5. Read-once ray transform | 5.17 | +81% | 37.5 | 0 MB | 1.45× | 1.6× | `d026ef2` |
| 6. Scalar hit lift | 5.36 | +4% | 39 | 0 MB | 1.40× | 1.55× | `741a0e7` |
| 7. Atomic row counter | 5.36 |  | 43 | 0 MB | 1.40× | 1.4× | `3500da7` |
| 8. Scalar shaders and integrator | 6.34 | +24% | 53 | 0 MB | 1.18× | 1.15× | `4d5a21b` |
| 9. Block compilation | 6.6 | +6% | 55 | 0 MB | 1.13× | 1.18× | `275a066` |
| 10. Shapes scanned by type | 7.1 | +11% | 62 | 0 MB | 1.03× | 1.05× | `c3fa535` |
| Rust `ray`, for reference | 7.5 |  | 61 to 65 |  |  |  | `a36e0138` |

Steps 1 and 2 went into one commit. Each gain was measured back to back against the step before it; the absolute figures were taken at different times of day on a machine that was not always idle, so they do not all divide out exactly. The rows for steps 9 and 10 are the side-by-side figures; step 10's are from the quiet-machine runs described under "Tried and not adopted". Run-to-run variation was about 3% on one core and 6% on all cores, so the parallel figures from step 4 onward are rounded. The parallel renders from step 3 onward report just under 1 MB allocated per frame; its source was not traced.

## What each step changed

### 1. Zero allocation

Two changes were needed together; neither was enough alone.

| Change | Serial (Mpix/s) | Parallel (Mpix/s) | Allocated per frame |
| --- | --- | --- | --- |
| Neither (baseline) | 1.12 | 2.53 | 3,962 MB |
| Stack-allocation fix only | 1.33 | 5.03 | 981 MB |
| Scalar returns only | 1.67 | 6.20 | 3,387 MB |
| Both | 1.85 | 14.0 | 0 MB |

- **Scalar returns:** hits, colours and directions cross function boundaries as multiple values, which travel in registers. A struct returned from a function has to be allocated on the heap.
- **Stack-allocation fix:** on arm64, SBCL silently ignores a `dynamic-extent` declaration for any struct whose slots are declared `single-float`. The roughly 20 stack-allocation declarations from July were doing nothing on this machine, with no compiler note. Leaving the `vec3` slots untyped fixed it, at no boxing cost, because a single-float is an immediate value on 64-bit SBCL.

The parallel gain was 5.5× because the garbage collector stops every thread, so allocation was what capped the scaling.

### 2. Read-once kernels

SBCL does not remember that it has already loaded a struct slot. The sphere test loaded its six inputs 30 times where Rust loaded them 6 times. Binding each component to a local once cut the isolated sphere test from 6.05 ns to 4.34 ns, against 1.87 ns for Rust. In the full render that was worth 7%.

### 3. `shape` as a struct

`shape` was a CLOS class, so each slot read was a generic-function call, made for every shape on every ray. As a struct, each read is one inline load. The profile had put the reader calls at about 10% of the time; the gain was 32%.

### 4. Typed shadow-ray path

The shadow-ray range (`t-min`, `t-max`) was undeclared, so its comparisons went through generic arithmetic, and each shape cost a dispatch call. Declaring the range as `single-float` and inlining the four occlusion tests removed both.

### 5. Read-once ray transform

For every shape, the ray was transformed into the shape's local space, written into a stack-allocated ray, and then read straight back by the intersection test. Each write tagged the float and each read untagged it. The transform now hands six floats to the test in registers, the twelve matrix elements are loaded once, and the world ray is read once per ray, not once per shape.

### 6. Scalar hit lift

Once the closest shape is known, its hit point and normal are lifted from the shape's local space to world space. That built five `vec3` objects on the stack and read them straight back: the pattern of step 5, but once per ray, not once per shape. It now runs on bare floats. Before it, the geometry dispatch was checked and left alone: it is a type test over four structs with the kernels inline, with no generic call left.

After this step there is no `vec3` or `ray` object on the hot path between the camera and the shader.

### 7. Atomic row counter

The parallel renderer gave each worker a fixed share of the rows, so the frame waited for the slowest worker (the four efficiency cores) while the others sat idle. Each worker now claims the next unrendered row from a shared atomic counter. This changes only the parallel figure.

| Frame size | Fixed shares (Mpix/s) | Atomic counter (Mpix/s) | Gain |
| --- | --- | --- | --- |
| 1280×720 | 39.7 | 43.3 | +9% |
| 3840×2160 | 42.7 | 44.1 | +3% |

These are best of 15, measured back to back. Twelve cores now give about 8.3 times the one-core speed, against 8.1 for Rust. The gain is smaller on a larger frame, and most of it comes from the efficiency cores, so a machine whose cores are all alike should see less.

By the time of this step the machine was running about 4% slower than earlier in the day (step 6 re-measured at 5.15 Mpix/s serial). The table above keeps each step's figure as first measured; the gains were each checked back to back.

### 8. Scalar shaders and integrator

The integrator, the shaders, the lights and the shadow rays still built `vec3` and `ray` objects on the stack. A ray is now six floats and a point or normal is three, all the way from the camera to the film, so nothing in the render loop builds either object. The three lit shaders had the same per-light loop three times; it is now one macro.

| Change | Serial (Mpix/s) | Parallel 1280×720 | Parallel 3840×2160 |
| --- | --- | --- | --- |
| Step 7 | 5.12 | 43.6 | 44.4 |
| Bare floats throughout | 5.9 |  |  |
| Scene queries inlined as well | 6.34 | 52.9 | 54.1 |

The second change matters because a full call with nine float arguments passes most of them through memory on arm64; inlined, they stay in registers. Inlining the shaders into the integrator as well was tried and gave nothing.

Rust's figures were measured before the machine slowed, so its true lead after this step is probably nearer 1.2×.

### After step 8: vector macros

Step 8 left the hot path passing every vector as three separate float arguments, which is fast but long-winded. Three small macros in `src/vec3.lisp` (`defun/v`, `vcall` and `vlet`, about 50 lines) let the source name a vector once: `(vec p)` stands for the three variables `p.x`, `p.y` and `p.z`. The compiled code is the same, so this is not a performance step: serial measured 6.46 and 6.51 Mpix/s against 6.41 before, within run-to-run variation, with the image unchanged.

LLVM takes small structs apart into registers by itself (scalar replacement). SBCL does not, and steps 5, 6 and 8 were that transformation done by hand. The macros are the same transformation written once, as a library.

### 9. Block compilation

An ordinary Lisp call goes through the function's name, so that the function can be redefined in a running image, and passes all but its first few arguments through memory. Block compilation compiles a group of functions as one unit: calls among them jump straight to the code and pass floats in registers. In exchange, those functions can no longer be redefined one at a time.

| Variant | Serial (Mpix/s) | Parallel (Mpix/s) |
| --- | --- | --- |
| After step 8, re-measured | 6.5 | 52.4 |
| Shader file and integrator file each a block | 6.67 | 54.1 |
| Every source file its own block | 6.71 | 55.0 |
| Scene queries, shaders and integrator in one block | 6.90 | 56 |

A block cannot span files in SBCL, so the last variant, the one adopted, folds `scene.lisp` and `shader.lisp` into `render.lisp`. SBCL 2.6.4 also ignores block-compilation declarations unless the build turns them on, with no warning; the first runs of this experiment measured nothing for that reason.

**Correction.** Step 9 was first recorded here as 6.90 Mpix/s and a Rust lead of 1.09×, taking Rust's figure from the morning. Run alternately an hour later, Rust was unchanged at 7.50 serial and 64 to 65 parallel (best of 8, where the morning's 61 was best of 5), and Lisp read 6.6 and 55. The lead after step 9 was therefore 1.13× serial and 1.18× parallel. The cause of the moving Lisp figures turned out to be another job on the machine holding a full core; Fable had first blamed the machine, then ruled the machine out because Rust had not moved, before looking at the process list.

Block compilation and inlining do the same job here. With the scene queries neither inlined nor in a block, serial was 5.94; in a block alone 6.54; inlined alone 6.5; both 6.9.

### 10. Shapes scanned by type

Two changes to the innermost loop, which tests every shape against every ray.

- **Matrix floats in the shape:** the twelve elements of the inverse transform were moved into the `shape` struct as raw float slots, saving two pointer hops and a bounds check per element. Gain: +0.5%, which is noise.
- **One loop per geometry type:** the scene keeps its shapes a second time as four vectors, one per type, and each ray query runs four loops, each with its kernel named outright. Gain: +11%.

| | Rust | Lisp, step 9 | Lisp, step 10 |
| --- | --- | --- | --- |
| Serial (Mpix/s) | 7.22 | 6.28 | 7.00 |
| Parallel (Mpix/s) | 63 | 51 | 58 |

All three columns were run alternately in the same minutes while the other job was still holding a core, which is why Rust reads 7.22 here and not 7.50.

### Tried and not adopted: `(safety 0)`

The renderer is built at `(safety 1)`, where compiled code still checks struct types, array bounds and argument counts and signals a Lisp error when one fails. At `(safety 0)` those checks are left out, and a false declaration corrupts memory silently, as undefined behaviour does in C.

| | Rust | Lisp, `(safety 1)` | Lisp, `(safety 0)` on the hot files |
| --- | --- | --- | --- |
| Serial (Mpix/s) | 7.32 | 7.11 | 7.40 |
| Parallel (Mpix/s) | 65.4 | 62 | 63.9 |

These were run alternately on a quiet machine, with the image unchanged and all 328 checks passing. At `(safety 0)` Lisp is about 1% ahead of Rust on one core, which is within run-to-run noise, and about 2% behind on all cores. The integrator file alone gave about 1.5%; the shape and kernel files added nothing measurable; the film and light files brought it to 7.40, the same as `(safety 0)` on every file.

It was not adopted, for two reasons. A file-level declaration also removes the checks from the public functions in those files, so bad input from a caller would no longer be caught at the boundary. And safe Rust keeps the bounds checks it cannot prove unnecessary, so Lisp without checks against Rust with them is not an even comparison. The repository stays at `(safety 1)`.

## Fable's guesses against the measurements

Fable (the Claude model doing the work) was usually right about which mechanism was costing time and usually wrong about how much. Of seventeen predictions, seven held, six were partly right and four were wrong.

| # | Guess | What the measurement showed | Verdict |
| --- | --- | --- | --- |
| 1 | Allocation of hit records is the main bottleneck; removing it gives a modest serial gain and a large parallel one. | Serial +65%, parallel 5.5× faster, allocation down to zero. | Right |
| 2 | The existing `dynamic-extent` declarations are working, so only values that escape a function still allocate. | On arm64 they were all silently ignored. Scalar returns alone still left 3,387 MB per frame. Found only by measuring bytes allocated per call. | Wrong |
| 3 | Compiler policy is exhausted: `(safety 0)` will not help. | The sphere test went from 6.05 ns to 5.73 ns. | Right |
| 4 | Rust's vector library uses SIMD, so part of the gap is fundamental. | glam's `Vec3` is scalar. The Rust sphere test contained no vector instructions. | Wrong |
| 5 | Repeated slot loads in the intersection kernels are a main cost. | The mechanism was real (30 loads against 6), but the kernels were a small share of a frame: +7%. | Partly right |
| 6 | Applying read-once to the transform and shaders will give more gains of about that size, not a jump. | The transform alone gave +81%, the largest step of all. | Wrong |
| 7 | CLOS reader calls on `shape` are about 10% of the time, so a struct is worth about 10%. | Right target, but the gain was +32%. | Partly right |
| 8 | The untyped shadow-ray path costs about 5 to 6%. | +9%. | Right |
| 9 | Steps 3 and 4 together will bring the Rust lead from 3.8× to perhaps 3.2×. | They brought it to 2.6×. | Partly right |
| 10 | About 80% of the time is ordinary float code that SBCL compiles two to three times worse than LLVM, spread across the whole loop and fixable only one function at a time. | SBCL's lack of scalar replacement was the right diagnosis. The cost was not spread out: one hand-off between the transform and the intersection test held nearly half the frame time. | Partly right |
| 11 | The hit lift repeats step 5's pattern but runs once per ray, so the gain will be much smaller. | +4%. | Right |
| 12 | Fixed row shares let the efficiency cores hold up the frame; pulling rows from a shared counter will close most of the parallel scaling gap. | Scaling went from about 7.5× to 8.3× on twelve cores, past Rust's 8.1×. Fable did not predict that the gain would shrink to 3% at 4K. | Right |
| 13 | The shaders and integrator are probably the largest share left. Fable gave no figure, saying its estimates had been too low since step 3. | +24%, the third-largest step. | Right |
| 14 | Block compilation is worth a few per cent at most, because inlining the shaders into the integrator had gained nothing. | +3% with a block per file, +6% once the hot path shared one block. | Partly right |
| 15 | The geometry dispatch is a cheap type test over four structs, with nothing to fix (said at step 6). | Removing it by scanning one type at a time gained 11% at step 10. | Wrong |
| 16 | Moving the matrix floats into the shape is the better of the two step-10 changes; grouping by type is second. | The first gained nothing and the second gained 11%. Together they did deliver. | Partly right |
| 17 | `(safety 0)` on the hot files might close the last 3%; no figure offered. | +4% on one core, enough to draw level with Rust. Guess 3's "will not help" was true of the July code and is no longer true of this code. | Right |

Guess 3 counts as right because a 5% change on one kernel is within what the earlier whole-frame test called no difference.

### The Reddit claim

Fable's position after step 2 was that 0.9 of Rust speed is reachable in SBCL for byte-buffer loops but not for code built from small float structs. After step 10 the renderer is at 0.97 of Rust on one core with every run-time check on, measured side by side on this one scene, and level with it at `(safety 0)`. The claim of 0.9 is met, Fable's pessimism was wrong, and the reply's advice (keep the hot path unboxed) is what steps 1 to 6 and 8 did.

## The pattern in the misses

From step 3 to step 5 every magnitude error ran the same way: Fable underestimated the gain, by up to three times on the struct change and by an order of magnitude on the transform.

- **Profile shares understate the gain.** Removing a call does more than save the call. A struct accessor also tells the compiler the slot's type, which speeds up the code that follows it (Fable's explanation for the 32%; it was not confirmed in the machine code). A profile shows where time is spent, not what the surrounding code could become.
- **The profile could not name the hot functions.** On arm64 the statistical profiler reported the three largest entries as unknown functions. Fable inferred what they were from call totals and reasoned from there, which is one reason the transform hand-off went unseen.
- **A local measurement was generalised.** The isolated sphere test ran 3.2× slower than Rust's, and Fable applied that ratio to the whole frame. The frame's real cost sat between the functions, where no isolated benchmark was looking.
- **Two wrong beliefs were inherited, not checked.** That stack allocation was working, and that glam uses SIMD, were both carried over from the August notes. Each fell to a direct look: bytes allocated per call, and the Rust machine code.

The guesses that held were the ones made straight from a measurement of the thing in question. The ones that failed were extrapolations from a measurement of something nearby.

### Not measured

- **Bounding-volume hierarchy:** Fable judged its absence unimportant with 9 shapes. No test was run.
- **Inline assembly:** Fable estimated that hand-written assembly for the intersection tests would add about 10%. It was not tried, and after step 10 the estimate no longer rests on current numbers.
- **Remaining gap:** where the last 1.03× goes has not been profiled.
- **Other scenes and x86-64:** every December figure is from one scene on one arm64 machine.
