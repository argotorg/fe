interface DirectMeter {
    readonly attribute unsigned long ticks;
    undefined setValue(optional unsigned long value = 1 /* ) */);
};

interface LinkedMeter {
    readonly attribute unsigned long ticks;
};

partial interface LinkedMeter {
    undefined setValue(optional unsigned long value = 1 /* ) */);
};
