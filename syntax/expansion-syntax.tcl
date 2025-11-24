set title "expansion-def"
set spec {
    stack
        {line /ref 3-DIGIT-NUMBER {''} {TITLE} {''}}
        {line /edition INT.INT}
        {line /date YYYY-MM-DD}
        {or
            {line /preamble TEXT}
            {}
        }
        subitem-def
}

