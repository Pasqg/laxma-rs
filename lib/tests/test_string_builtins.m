fn test_string_eq ->
    with
        test1 = assert_eq(string_eq("" "") "Expected string_eq('' '') == true")
        test2 = assert_eq(not(string_eq("" "a")) "Expected string_eq('' 'a') == false")
        test3 = assert_eq(not(string_eq("a" "")) "Expected string_eq('a' '') == false")
        test4 = assert_eq(string_eq("a" "a") "Expected string_eq('a' 'a') == true")
        test5 = assert_eq(not(string_eq("abcd" "abc")) "Expected string_eq('abcd' 'abc') == false")
        test6 = assert_eq(string_eq("abcd" "abcd") "Expected string_eq('abcd' 'abcd') == true")
        println("test_string_eq passed.")


fn test_string_length ->
    with
        test1 = assert_eq((string_length("") is 0) "Expected string_length('') == 0")
        test2 = assert_eq((string_length("a") is 1) "Expected string_length('a') == 1")
        test3 = assert_eq((string_length("ab") is 2) "Expected string_length('ab') == 2")
        test4 = assert_eq((string_length("abc") is 3) "Expected string_length('abc') == 3")
        test5 = assert_eq((string_length("hW1WafAk87UYntclmZQJfwo2prgM9rJetA4m8xjLib5X6Ku6uCg9Argo9AqqTc3Zh7hEpSZDGQeFvqMhqMDpC6OcDLIdbRTrVUbD9AdfKO1Xc8kxl4Nd8gdFv6lAZOORKKFByABNTLHO2DbnMF1sh0C8rfSCMgBpAPh7VnNyTait3Zi0qIr7h6Grx4LqtCSSjsULXCk1PEnZ6jBhS1T793a9H69dRl1BW5eaOVXvhYVQwyMOQ7W7abn2Df3j5cyNtyYqWuq6bWmnXzT6bFIsAfzfD22nmSqkvQDTECGOuwYlUjReWlV7anPRxQgvlpGkZNjiYzWRlHCDa8aOLrzJBRqt7v8pYKYMgnSjTiAAI5pZYioB1BG4FhXdtfQj7DXmMulHzk4c1FFWTuUMprL0r92uicqImH7WmBkEms94ehT2sppYl2xqnrK2weG9tUOQPSveidxfiCKxEBUYpzm0d8JAm7FGGGe8quDfClFzlhMGzy3jpuifOqIGgaF2XveGZZPE4detq9BDs0Qve0Jm3myLqHGyp4FfObVuFCjC0szHYElmqsxnUXjEzVH1u6Y4Q1DtfB8lc7YMvEkCuacBwvDh2i2944FMba79DpZ1IDbUbHPBgzrQrk83KhPVlJiXWBJ2lQ0a9MFhiT9caF6e0mK13xQ2n9keplgNWLEh7qbMzGw9QNv8bZPedFO78rXOXexl3D5qybVSNN9etza6N9J44hCo7sEG0VOhEdHnnW0b35XWLFQT44bCvhXd4R8fEuz9SC9gNfbXQzP8RDbmm8uTlM4xBQk1QuUhH0k2aCcuplBAQNXRHGSyBaYMPgPZ4Nnt1mG8J81iBfEkr8If5PXAFWerRZVQwi0s9e1v0R2uhz8fHTvf3slCsD1Im1oIhsyoSnUVMODaTPyHb6X1UnSUTkzEDUtgOgSYZFnNwsjEjAU2JWez25Xm3h7mnmptwv37f4F18PfS7y1lQkNwTAF4s0Z3vvzTqrQHGDwsNNHEBPmlnOUL4oMFgIfrHb7gLbVRzLjxUIKLTNf0Q5lwMUMrbeERAUudx1SzF4YaUFxlQTYKyqUuBMxrYbMAcpNvP74ZQrKy0lHMocyXyg8qQTxVJDyCPC4fGF1muInbrOgrAw0jxCIW5dEl3BxwPs28jdvxxGTsgH2REJoWI2rlsoyKZA8bm5Npby1BTT6dEsuzClLK643KGWAdylziVbHYpRkMrbvohTpKxr5R4l2d0") is 1237) "Expected string_length(<1237 char string>) == 1237")
        println("test_string_length passed.")

fn test_string_concat ->
    with
        test1 = assert_eq((string_concat("" "") is "") "Expected string_concat('' '') == ''")
        test2 = assert_eq((string_concat("" "a") is "a") "Expected string_concat('' 'a') == 'a'")
        test3 = assert_eq((string_concat("a" "") is "a") "Expected string_concat('a' '') == 'a'")
        test4 = assert_eq((string_concat("a" "b") is "ab") "Expected string_concat('a' 'b') == 'ab'")
        test4 = assert_eq((string_concat("abc" "de") is "abcde") "Expected string_concat('a' 'b') == 'abcde'")
        println("test_string_concat passed.")

fn test_string_builtins ->
    with
        test1 = test_string_eq()
        test2 = test_string_length()
        test3 = test_string_concat()

        println("-> test_string_builtins passed.")