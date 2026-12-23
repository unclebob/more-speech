# more-speech

A desktop client for the [nostr](https://github.com/fiatjaf/nostr) protocol.

### Mission
To provide a pragmatic tool for communicating over the nostr protocol.

### Strategy
_No Fluff.  Just Stuff_ (To borrow a phrase).  No fancy colors or glitter, no doo-dads, bells,
or whistles.  Just a simple way to scan, read, and compose messages.

### Open Source
**Help Wanted!** If you feel like contributing, I'll be happy to entertain your pull requests.  Make sure you
write tests for the code you write, and follow the conventions I've started here.

### Environment
 * **Language:** Clojure
 * **Builder:** Leiningen
 * **GUI:** [cljfx](https://github.com/cljfx/cljfx) (JavaFX)
 * **Tester:** [speclj](https://github.com/slagyr/speclj)

### How to run

Sample commands for Debian:

```
sudo apt install clojure leiningen openjdk-17-jdk

git clone https://github.com/unclebob/more-speech
cd more-speech

# Run
lein run

# Run in test mode
lein run test
```

The UI is implemented with [cljfx](https://github.com/cljfx/cljfx)/JavaFX;
the sources live in `src/more_speech/ui/cljfx/`.

### Testing

Run unit tests:
```
lein spec
```

Run e2e tests (headless tests of the cljfx UI):
```
lein spec spec/more_speech/e2e/
```

### For more
Read the [wiki](https://github.com/unclebob/more-speech/wiki).
