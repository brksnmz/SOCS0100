|Design                    |Model        | Accuracy| Macro precision| Macro recall| Macro F1| Invalid|Verbatim evidence |
|:-------------------------|:------------|--------:|---------------:|------------:|--------:|-------:|:-----------------|
|D. Zero-shot + codebook   |gemma3:4b    |     0.60|            0.67|         0.58|     0.57|       0|80%               |
|B. Zero-shot + codebook   |qwen2.5:3b   |     0.50|            0.59|         0.48|     0.43|       0|88%               |
|C. Few-shot + codebook    |qwen2.5:3b   |     0.40|            0.48|         0.36|     0.34|       0|98%               |
|A. Zero-shot, labels only |qwen2.5:3b   |     0.30|            0.35|         0.28|     0.22|       0|90%               |
|D. Zero-shot + codebook   |qwen2.5:1.5b |     0.28|            0.31|         0.23|     0.16|       0|92%               |

