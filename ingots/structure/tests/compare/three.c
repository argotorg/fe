#include <stdint.h>
#include <stdio.h>
extern uint32_t map_pair(uint32_t, uint32_t);
extern uint32_t zip_pair(uint32_t, uint32_t);
extern uint32_t scan_pair(uint32_t, uint32_t);
int main(void) {
    for (uint32_t a = 0; a < 256; ++a) {
        for (uint32_t b = 0; b < 256; ++b) {
            if (map_pair(a,b) != 3*a + b + 40) return 1;
            if (zip_pair(a,b) != 703*a + 114*b + 9) return 2;
            if (scan_pair(a,b) != 12*a + 10*b + 45) return 3;
        }
    }
    puts("map, zip, scan passed for all 65536 ordered pairs");
}
