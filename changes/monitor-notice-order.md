### Fixed

- A monitor's notice that an actor ended is handled before a call made because
  of that end. On more than one worker the call could be handled first.
