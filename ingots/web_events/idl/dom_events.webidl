interface EventTarget {
  undefined addEventListener(unsigned long kind, unsigned long handler);
  undefined removeEventListener(unsigned long kind, unsigned long handler);
};

interface Event {
  undefined preventDefault();
};

interface HTMLElement {
  undefined focus(boolean preventScroll);
};
