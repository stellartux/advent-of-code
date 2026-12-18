#include <stdint.h>
#include <stdio.h>
#include <unistd.h>

void setup(void);

enum Plankton {
  READY,
  DORMANT,
  FADING,
  ACTIVE
};

static uint16_t buffer[SIZE * SIZE] = {0};
static uint64_t timestep = 0;

static inline enum Plankton getPlankton(int phi, int theta, int offset) {
  return (buffer[((phi + SIZE) % SIZE) * SIZE + (theta + SIZE) % SIZE] >> (2 * offset)) & 3;
}

static inline void setPlankton(int phi, int theta, enum Plankton plankton) {
  buffer[((phi + SIZE) % SIZE) * SIZE + ((theta + SIZE) % SIZE)] |= plankton;
}

static void singleStep(void) {
  enum Plankton plankton;
  ++timestep;
  for (int i = 0; i < SIZE * SIZE; ++i) {
    buffer[i] <<= 2;
  }
  for (int theta = 0; theta < SIZE; ++theta) {
    for (int phi = 0; phi < SIZE; ++phi) {
      plankton = getPlankton(phi, theta, 1);
      if (plankton == READY) {
        int count = 0;
        for (int toff = -2; toff <= 2; ++toff) {
          for (int poff = -2; poff <= 2; ++poff) {
            count += getPlankton(phi + poff, theta + toff, 1) == ACTIVE;
            if (count >= 3) {
              setPlankton(phi, theta, ACTIVE);
              goto found;
            }
          }
        }
        found:
      } else {
        setPlankton(phi, theta, plankton - 1);
      }
    }
  }
}

static void display(void) {
  printf("\e[1;1H");
  for (int theta = 0; theta < SIZE; ++theta) {
    for (int phi = 0; phi < SIZE; ++phi) {
      switch (getPlankton(phi, theta, 0)) {
        case READY:   putchar('.'); break;
        case DORMANT: printf("\e[34m;\e[0m"); break;
        case FADING:  printf("\e[35mx\e[0m"); break;
        case ACTIVE:  printf("\e[31mX\e[0m"); break;
      }
    }
    printf("\e[E");
  }
  putchar('\n');
}

void main(int argc) {
  setup();
  if (argc > 1) {
    puts("\e[2J");
    while (true) {
      singleStep();
      display();
      sleep(1);
    }
  } else {
    while (timestep < 10) {
      singleStep();
    }
    int result = 0;
    for (int i = 0; i < SIZE * SIZE; ++i) {
      if ((buffer[i] & 3) > 1) ++result;
    }
    printf("%d\n", result);
  }
}
