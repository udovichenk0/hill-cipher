#include <assert.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <threads.h>
#include <time.h>

// find determinant only for 3x3 and 2x2 matricies
int find_det(int **m, size_t n) {
  int det = 0;
  int8_t sign = 1;
  if (n == 2) {
    return m[0][0] * m[1][1] - m[0][1] * m[1][0];
  }
  for (int8_t col = 0;;) {
    if (col == n && sign == 1) {
      col--;
      sign = -1;
    }
    if (col < 0) {
      break;
    }
    int term = 1;
    for (int row = 0; row < n; row++) {
      int c_col = (n + col + (row * sign)) % n;
      int cell = m[row][c_col];
      term *= cell * sign;
    }
    det += term;
    col += sign;
  }

  return det;
}

int gcd(int a, int b) {
  if (a < 0) {
    if (((a % b) + b) == 0) {
      return b;
    }
    return gcd(b, (a % b) + b);
  }
  if (a % b == 0) {
    return b;
  }
  return gcd(b, a % b);
}

int modby26(int a) {
  int ret = a % 26;
  if (a < 0)
    return ret + 26;
  return ret;
}

int fint_mul_inverse(int det) {
  // https://en.wikipedia.org/wiki/Extended_Euclidean_algorithm
  double a = det;
  double b = 26;
  //
  int x0 = 1;
  int y0 = 0;

  int x1 = 0;
  int y1 = 1;

  for (;;) {
    double q = floor(a / b);
    int r = a - q * b;
    if (r == 0) {
      if (b != 1) {
        return -1;
      }
      break;
    }
    int xn = x0 - q * x1;
    int yn = y0 - q * y1;
    x0 = x1;
    y0 = y1;
    x1 = xn;
    y1 = yn;
    a = b;
    b = r;
  }

  return modby26(x1);
}

int **init_square_matrix(size_t n) {
  int **A = malloc(n * sizeof(int *));
  if (A == NULL) {
    return NULL;
  }
  for (int i = 0; i < n; i++) {
    int *row = malloc(n * sizeof(int));
    if (row == NULL) {
      return NULL;
    }
    A[i] = row;
  }
  return A;
}

void print_matrix(int **matrix, int size) {
  for (int row = 0; row < size; row++) {
    for (int col = 0; col < size; col++) {
      printf("%4d", matrix[row][col]);
    }
    printf("\n");
  }
  puts("");
}

int **find_minor_matrix(int **matrix, size_t n, int r, int c) {
  int **minor_matrix = init_square_matrix(n - 1);

  for (int row = 0, m_row = 0; row < n; row++) {
    if (row == r)
      continue;
    for (int col = 0, m_col = 0; col < n; col++) {
      if (col == c) {
        continue;
      }
      minor_matrix[m_row][m_col++] = matrix[row][col];
    }
    m_row++;
  }
  // print_matrix(minor_matrix, n - 1);
  return minor_matrix;
}

int **find_inversed_matrix(int **matrix, size_t n, int mul_inverse_of_det) {
  int **inversed_matrix = init_square_matrix(n);
  for (int row = 0; row < n; row++) {
    for (int col = 0; col < n; col++) {
      int **minor_matrix = find_minor_matrix(matrix, n, row, col);
      if (minor_matrix == NULL) {
        return NULL;
      };
      int det = find_det(minor_matrix, n - 1);

      if ((col + row) % 2 != 0) {
        det *= -1;
      }
      inversed_matrix[col][row] = modby26(modby26(det) * mul_inverse_of_det);
      free(minor_matrix);
    }
  }

  return inversed_matrix;
}

char *encrypt(int **matrix, size_t n, const char *plaintext,
              size_t plaintext_len) {
  char *cyphertext;
  size_t len = plaintext_len;
  if (plaintext_len % n != 0) {
    cyphertext = malloc(plaintext_len + (plaintext_len % n) + 1);
    len = plaintext_len + (n - (plaintext_len % n));
  } else {
    cyphertext = malloc(plaintext_len + 1);
  }
  if (cyphertext == NULL) {
    printf("no pamyat");
    return NULL;
  }

  for (int plainchar_indx = 0; plainchar_indx < len; plainchar_indx += n) {
    for (int col = 0; col < n; col++) {
      int res = 0;
      for (int row = 0; row < n; row++) {
        char p = '0';
        if ((plainchar_indx + row + 1) < plaintext_len) {
          p = plaintext[plainchar_indx + row];
        }

        int k = matrix[row][col];
        res += (p % 97) * k;
      }

      cyphertext[plainchar_indx + col] = (res % 26) + 97;
    }
  }
  cyphertext[len] = '\0';
  return cyphertext;
}

char *decrypt(int **matrix, size_t n, const char *cyphertext,
              size_t cyphertext_len) {
  char *plaintext = malloc(cyphertext_len + 1);

  for (int cypherchar_indx = 0; cypherchar_indx < cyphertext_len;
       cypherchar_indx += n) {
    for (int col = 0; col < n; col++) {
      int res = 0;
      for (int row = 0; row < n; row++) {
        char c = cyphertext[cypherchar_indx + row];

        int k = matrix[row][col];
        res += (c % 97) * k;
      }

      plaintext[cypherchar_indx + col] = (res % 26) + 97;
    }
  }
  plaintext[cyphertext_len] = '\0';
  return plaintext;
}

void free_matrix(int **matrix, size_t n) {
  for (int i = 0; i < n; i++) {
    free(matrix[i]);
  }
  free(matrix);
}

int **generate_matrix(size_t n) {
  int **matrix = init_square_matrix(n);
  if (matrix == NULL) {
    printf("could not generate a matrix\n");
    return NULL;
  }

  for (int row = 0; row < n; row++) {
    for (int col = 0; col < n; col++) {
      matrix[row][col] = rand() % 26 + 1;
    }
  }
  return matrix;
}

int **generate_inversible_matrix(size_t n) {
  for (;;) {
    int **matrix = generate_matrix(n);
    if (matrix == NULL) {
      return NULL;
    }
    if (gcd(find_det(matrix, n), 26) == 1) {
      return matrix;
    }
    free_matrix(matrix, n);
  }
}

int main() {
  int n = 3;
  srand(time(NULL));
  const char *plaintext = "paymoremoney";
  int **matrix = generate_inversible_matrix(n);

  if (matrix == NULL) {
    printf("null\n");
    return 0;
  }

  printf("main matrix\n");
  print_matrix(matrix, n);

  int det = find_det(matrix, n);
  printf("det %d\n", det);
  if (det == 0) {
    return 0;
  }

  int mul_inverse = fint_mul_inverse(det);

  int **inversed_matrix = find_inversed_matrix(matrix, n, mul_inverse);
  if (inversed_matrix == NULL) {
    printf("not enough memory\n");
    return 0;
  }

  printf("inversed matrix\n");
  print_matrix(inversed_matrix, n);

  printf("identity matrix\n");

  char *cyphertext = encrypt(matrix, n, plaintext, strlen(plaintext));
  if (cyphertext == NULL) {
    printf("evil thing happened. cound not encrypt\n");
    return 0;
  }

  printf("ecnrypt plaintext: %s\n", cyphertext);

  char *p = decrypt(inversed_matrix, n, cyphertext, strlen(cyphertext));
  if (p == NULL) {
    printf("evil thing happened. could not decrypt\n");
    return 0;
  }

  printf("decrypt cyphertext: %s\n", p);

  free_matrix(matrix, n);
  free_matrix(inversed_matrix, n);

  return 0;
}
