set title "asterix-def"
set spec {
    stack
        {line /asterix 3-DIGIT-NUMBER {''} {TITLE} {''}}
        {line /edition INT.INT}
        {line /date YYYY-MM-DD}
        {or
            {line /preamble TEXT}
            {}
        }
        {line /items {loop {line (newline) (indent) item-def (unindent)} {}}}
        uap-def
}

