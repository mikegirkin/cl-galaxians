# cl-galaxians

## Running

```sh
make run
```

Or start `sbcl` and then

```cl
(ql:quickload :galaxians)

(galaxians:main)
```

## Running tests
```cl
make test
```

## TODOs

- [x] projectiles movement
- [x] static enemies destroying
    - [x] fix `has-common-area?` func
    - [x] WONTDO: implement collision detector based on vectors
- [x] use std decart system for geometry, invert only on drawing
- [x] killing enemies
- [x] projectile rendering
- [x] enemy movement
- [x] enemy rotation on movement
- [x] enemies should move to the closest boundary when flying from the initial point
- [x] enemy firing
- [x] lives counting
- [ ] lives count display
- [ ] enemy blowup rendering
- [ ] remove hardcoded timings for firing
- [ ] make enemy projectiles of square shape
- [ ] enemies should move at relatively similar speeds when initiate attack and when returning from it
- [ ] define different trajectories for different enemy types
- [ ] score count and display

## Assets

PLayer ship: https://foozlecc.itch.io/void-main-ship

Enemy ships: https://opengameart.org/content/spaceships-32x32

Explosion: https://opengameart.org/content/32x32-explosion

## Links

[Practical common lisp](https://gigamonkeys.com/book/)

[Allegro 5 library docs](https://liballeg.org/a5docs/trunk/)

