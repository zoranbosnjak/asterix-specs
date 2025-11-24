# Explicit item LEN size added

For all explicit items, add byte size of LEN field (in bytes). This value is
currently '1' for all defined items, but can be more in the future.

To convert:

```bash
cd specs
find . | grep "\.ast" | xargs sed -i 's/explicit/explicit 1/g'
```

