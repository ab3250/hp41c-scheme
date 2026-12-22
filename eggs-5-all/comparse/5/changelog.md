# Release 5

## Drop usage of `read-buffered`

It is deprecated in C6 and the way it was used was inefficient for unbuffered ports: `read-chunk`
would produce one `char-seq-cursor` per char. Instead, read as many chars as possible (up to
`chunk-size`, 1 MiB by default) until hitting end of input or no next char is ready.
