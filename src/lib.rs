// Realy basic
pub mod equation {
    #[derive(Debug, Clone, Copy)]
    enum Dr3Token {
        Number(f64),
        Symbol(Dr3Symbol),
        Eoe,
    }

    #[derive(Debug, Clone, Copy)]
    enum Dr3Symbol {
        OpenBracket,
        CloseBracket,
        Power,
        Root,
        Factorial,
        Percentage,
        Division,
        Multiplication,
        Addition,
        Subtraction,
    }

    #[derive(Debug, Clone)]
    enum Dr3Expression {
        Atom(f64),
        Operation {
            operation: Dr3Symbol,
            lhs: Box<Dr3Expression>,
            rhs: Box<Dr3Expression>,
        },
    }

    fn tokenize_equation(expression: &str) -> Vec<Dr3Token> {
        let mut result: Vec<Dr3Token> = Vec::new();
        let mut number_buffer: String = String::from("");

        for element in expression.chars() {
            if element.is_numeric() || element == '.' {
                number_buffer.push(element);
            } else {
                if number_buffer.len() > 0 {
                    result.push(Dr3Token::Number(
                        number_buffer.parse::<f64>().unwrap_or(0.0),
                    ));

                    number_buffer.clear();
                }

                let dr3_symbol = char_to_symbol(&element);

                match dr3_symbol {
                    Some(s) => {
                        result.push(Dr3Token::Symbol(s));
                    }
                    None => {}
                }
            }
        }

        if number_buffer.len() > 0 {
            result.push(Dr3Token::Number(
                number_buffer.parse::<f64>().unwrap_or(0.0),
            ));

            number_buffer.clear();
        }

        result.reverse();
        result
    }

    fn parse_equation_to_tree(
        token_vec: &mut Vec<Dr3Token>,
        min_bp: f32,
        inside_bracket: bool,
    ) -> Result<Dr3Expression, String> {
        let mut lhs = match next(token_vec) {
            Dr3Token::Number(n) => match peek(token_vec) {
                Dr3Token::Symbol(Dr3Symbol::Root) => {
                    let op = Dr3Symbol::Multiplication;
                    let (_, r_bp) = infix_binding_power(&op)?;
                    let rhs = parse_equation_to_tree(token_vec, r_bp, inside_bracket)?;
                    Dr3Expression::Operation {
                        operation: op,
                        lhs: Box::new(Dr3Expression::Atom(n)),
                        rhs: Box::new(rhs),
                    }
                }
                _ => Dr3Expression::Atom(n),
            },
            Dr3Token::Symbol(Dr3Symbol::OpenBracket) => {
                let lhs = parse_equation_to_tree(token_vec, 0.0, true)?;
                match next(token_vec) {
                    Dr3Token::Symbol(Dr3Symbol::CloseBracket) => lhs,
                    _ => return Err(String::from("Close all bracket blocks")),
                }
            }
            Dr3Token::Symbol(Dr3Symbol::Root) => {
                let op = Dr3Symbol::Root;
                let (_, r_bp) = infix_binding_power(&op)?;
                let rhs = parse_equation_to_tree(token_vec, r_bp, inside_bracket)?;
                Dr3Expression::Operation {
                    operation: op,
                    lhs: Box::new(Dr3Expression::Atom(2.0)),
                    rhs: Box::new(rhs),
                }
            }
            Dr3Token::Symbol(Dr3Symbol::Subtraction) => {
                let op = Dr3Symbol::Multiplication;
                let (_, r_bp) = infix_binding_power(&op)?;
                let rhs = parse_equation_to_tree(token_vec, r_bp, inside_bracket)?;
                Dr3Expression::Operation {
                    operation: op,
                    lhs: Box::new(Dr3Expression::Atom(-1.0)),
                    rhs: Box::new(rhs),
                }
            }
            Dr3Token::Eoe => Dr3Expression::Atom(0.0),
            _n => {
                return Err(String::from(
                    "Start with number or open bracket not a symbol",
                ));
            }
        };

        loop {
            let op = match peek(token_vec) {
                Dr3Token::Eoe => break,
                Dr3Token::Symbol(Dr3Symbol::OpenBracket) => {
                    return Err(String::from("Don't open brackets after a number"));
                }
                Dr3Token::Symbol(Dr3Symbol::CloseBracket) => {
                    if inside_bracket {
                        break;
                    }

                    return Err(String::from("Don't close a brackets without opening one"));
                }
                Dr3Token::Symbol(Dr3Symbol::Percentage) => {
                    let op = Dr3Symbol::Percentage;
                    lhs = Dr3Expression::Operation {
                        operation: op,
                        lhs: Box::new(lhs),
                        rhs: Box::new(Dr3Expression::Atom(0.0)),
                    };

                    match peek_plus_n(token_vec, 1) {
                        Dr3Token::Number(_n) => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Multiplication));
                            Dr3Symbol::Multiplication
                        }
                        Dr3Token::Symbol(Dr3Symbol::OpenBracket) => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Multiplication));
                            Dr3Symbol::Multiplication
                        }
                        Dr3Token::Symbol(Dr3Symbol::CloseBracket) => {
                            next(token_vec);
                            break;
                        }
                        Dr3Token::Symbol(s) => {
                            next(token_vec);
                            s
                        }
                        Dr3Token::Eoe => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Addition));
                            Dr3Symbol::Addition
                        }
                    }
                }
                Dr3Token::Symbol(Dr3Symbol::Factorial) => {
                    let op = Dr3Symbol::Factorial;
                    lhs = Dr3Expression::Operation {
                        operation: op,
                        lhs: Box::new(lhs),
                        rhs: Box::new(Dr3Expression::Atom(0.0)),
                    };

                    match peek_plus_n(token_vec, 1) {
                        Dr3Token::Number(_n) => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Multiplication));
                            Dr3Symbol::Multiplication
                        }
                        Dr3Token::Symbol(Dr3Symbol::OpenBracket) => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Multiplication));
                            Dr3Symbol::Multiplication
                        }
                        Dr3Token::Symbol(Dr3Symbol::CloseBracket) => {
                            next(token_vec);
                            break;
                        }
                        Dr3Token::Symbol(s) => {
                            next(token_vec);
                            s
                        }
                        Dr3Token::Eoe => {
                            next(token_vec);
                            token_vec.push(Dr3Token::Symbol(Dr3Symbol::Addition));
                            Dr3Symbol::Addition
                        }
                    }
                }
                Dr3Token::Symbol(s) => s,
                Dr3Token::Number(_n) => {
                    return Err(String::from(
                        "Change occurrences like (num)(num) to (num)*(num) or num * num...",
                    ));
                }
            };

            let (l_bp, r_bp) = infix_binding_power(&op)?;
            if l_bp < min_bp {
                break;
            }

            next(token_vec);

            let rhs = parse_equation_to_tree(token_vec, r_bp, inside_bracket)?;
            lhs = Dr3Expression::Operation {
                operation: op,
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
            };
        }

        Ok(lhs)
    }

    fn resolve_equation_tree(node: &Dr3Expression) -> Result<f64, String> {
        match node {
            Dr3Expression::Atom(n) => Ok(*n),
            Dr3Expression::Operation {
                operation,
                lhs,
                rhs,
            } => {
                let l = resolve_equation_tree(lhs)?;
                let r = resolve_equation_tree(rhs)?;
                match operation {
                    Dr3Symbol::Power => Ok(l.powf(r)),
                    Dr3Symbol::Root => Ok(r.powf(1.0 / l)),
                    Dr3Symbol::Factorial => {
                        if l.fract() != 0.0 {
                            return Err(String::from("Factorial(!) only works on intergers"));
                        } else if l > 20.0 {
                            return Err(String::from(format!("Can't calculate {}!", l)));
                        }

                        let mut result: u64 = 1;

                        for i in (2..=l as u64).rev() {
                            result = result * i;
                        }

                        Ok(result as f64)
                    }
                    Dr3Symbol::Percentage => Ok(l / 100.0),
                    Dr3Symbol::Division => {
                        if r == 0.0 {
                            return Err(String::from("Cannot divide by zero"));
                        }
                        Ok(l / r)
                    }
                    Dr3Symbol::Multiplication => Ok(l * r),
                    Dr3Symbol::Addition => Ok(l + r),
                    Dr3Symbol::Subtraction => Ok(l - r),
                    invalid_operator => {
                        Err(format!("{:?} IS NOT A VALID OPERATION", invalid_operator))
                    }
                }
            }
        }
    }

    /// Parses and evaluates a &str containing a mathematical equation outputing a Result<f64, String>
    ///
    /// # Example
    /// ```
    /// use dr3_equation_parser::equation::evaluate
    ///
    /// let evaluation_result: Result<f64, String> = evaluate("2 + 2");
    /// assert_eq!(evaluation_result.unwrap(), 4.0);
    ///
    /// let evaluation_result: Result<f64, String> = evaluate("2 / 0");
    /// assert!(evaluation_result.is_err());
    /// ```
    pub fn evaluate(expression: &str) -> Result<f64, String> {
        let mut token_vec: Vec<Dr3Token> = tokenize_equation(expression);
        let parsed_equation_tree = parse_equation_to_tree(&mut token_vec, 0.0, false)?;
        Ok(resolve_equation_tree(&parsed_equation_tree)?)
    }

    ///Converts the result of the evaluate function into a String
    ///
    /// # Example
    /// ```
    /// use dr3_equation_parser::equation::{evaluate, resolve_evaluation_result_to_string}
    ///
    /// let evaluation_result: Result<f64, String> = evaluate("2 + 2");
    /// let evaluation_result_to_string: String = resolve_evaluation_result_to_string(evaluation_result);
    /// assert_eq!(evaluation_result_to_string, "4");
    ///
    /// let evaluation_result: Result<f64, String> = evaluate("2 / 0");
    /// let evaluation_result_to_string: String = resolve_evaluation_result_to_string(evaluation_result);
    /// assert_eq!(evaluation_result_to_string, "Cannot divide by zero");
    /// ```
    pub fn resolve_evaluation_result_to_string(result: Result<f64, String>) -> String {
        match result {
            Ok(r) => r.to_string(),
            Err(e) => e,
        }
    }

    fn next(token_vec: &mut Vec<Dr3Token>) -> Dr3Token {
        token_vec.pop().unwrap_or(Dr3Token::Eoe)
    }

    fn peek(token_vec: &Vec<Dr3Token>) -> Dr3Token {
        token_vec.last().copied().unwrap_or(Dr3Token::Eoe)
    }

    fn peek_plus_n(token_vec: &Vec<Dr3Token>, plus_n: usize) -> Dr3Token {
        let token_vec_len = token_vec.len();
        if plus_n >= token_vec_len {
            return Dr3Token::Eoe;
        }
        token_vec
            .get(token_vec_len - plus_n - 1)
            .copied()
            .unwrap_or(Dr3Token::Eoe)
    }

    fn char_to_symbol(c: &char) -> Option<Dr3Symbol> {
        match c {
            '(' => Some(Dr3Symbol::OpenBracket),
            ')' => Some(Dr3Symbol::CloseBracket),
            '^' => Some(Dr3Symbol::Power),
            '√' => Some(Dr3Symbol::Root),
            '!' => Some(Dr3Symbol::Factorial),
            '%' => Some(Dr3Symbol::Percentage),
            '/' => Some(Dr3Symbol::Division),
            '*' => Some(Dr3Symbol::Multiplication),
            '+' => Some(Dr3Symbol::Addition),
            '-' => Some(Dr3Symbol::Subtraction),
            _ => None,
        }
    }

    fn infix_binding_power(op: &Dr3Symbol) -> Result<(f32, f32), String> {
        match op {
            Dr3Symbol::Addition | Dr3Symbol::Subtraction => Ok((1.0, 1.1)),
            Dr3Symbol::Division | Dr3Symbol::Multiplication => Ok((2.0, 2.1)),
            Dr3Symbol::Power | Dr3Symbol::Root => Ok((3.1, 3.0)),
            Dr3Symbol::Factorial | Dr3Symbol::Percentage => Ok((4.1, 4.0)),
            invalid_operator => Err(format!("{:?} IS NOT A VALID OPERATION", invalid_operator)),
        }
    }

    #[cfg(test)]
    mod tests {
        use super::evaluate;

        #[test]
        fn test_basic_expressions() {
            assert_eq!(evaluate("-1").unwrap(), -1.0);
            assert_eq!(evaluate("-1--1").unwrap(), 0.0);
            assert_eq!(evaluate("1--(2*5)").unwrap(), 11.0);
            assert_eq!(evaluate("5*-2/-1").unwrap(), 10.0);
        }

        #[test]
        fn test_basic_operations() {
            assert_eq!(evaluate("1+2").unwrap(), 3.0);
            assert_eq!(evaluate("1-2").unwrap(), -1.0);
            assert_eq!(evaluate("1*2").unwrap(), 2.0);
            assert_eq!(evaluate("1/2").unwrap(), 0.5);
            assert_eq!(evaluate("5%").unwrap(), 0.05);
            assert_eq!(evaluate("5!").unwrap(), 120.0);
            assert_eq!(evaluate("5/0").unwrap_err(), "Cannot divide by zero");
        }

        #[test]
        fn test_complex_operations() {
            assert_eq!(evaluate("5!2").unwrap(), 240.0);
            assert_eq!(evaluate("10 - 3!2 + 2").unwrap(), 0.0);
            assert_eq!(evaluate("(((3^3 + √(64)) * (2^4 - 5)) - √(225)) * (((7 + 2^2) * √(16)) - (3 * (8 - 5^2)))").unwrap(), 35150.0);
            assert_eq!(evaluate("((((2^10 - √(784)) * (3^4 + √(256))) - ((7^3 - 2^6) * √(441))) + (((√(961) + 5^3) * (2^7 - 3^3)) - ((11^2 - √(289)) * (4^3 + √(196))))) * ((((6^3 + 2^5) * √(625)) - ((3^5 - √(1024)) * (7^2 + 4^2))) + (((√(841) + 2^4) * (5^2 - 3^2)) - ((2^8 - 3^4) * √(729))))").unwrap(), -1133533440.0);
            assert_eq!(evaluate("√√√256").unwrap(), 2.0);
            assert_eq!(evaluate("8-120+2").unwrap(), -110.0);
            assert_eq!(evaluate("8-5!+2").unwrap(), -110.0);
            assert_eq!(evaluate("2--5!").unwrap(), 122.0);
            assert_eq!(evaluate("((-3^2 + √(144)) * -2) - ((5! - 200%) * (-4 + √(81))) + ((-2^3 * 150%) - (√(49) * -3!)) ^ 2").unwrap(), 304.0);
            assert_eq!(evaluate("10^5!").unwrap(), 1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.0);
            assert_eq!(evaluate("((3!2 - √(225)) * -4^2) + ((5!3 - 200%7) * (-√(64) + 2^3)) - ((50%9 - 3!2) ^ 2 + √(49) * -3!4)").unwrap(), 159.75);
        }

        #[test]
        fn test_invalid_character_ignorance() {
            assert_eq!(
                evaluate("(((3^3ⁿX+K√(64♦))♥*(2^4◘☻-•5))p-$√(225)){*}(3:*?(8~-`5^2))").unwrap(),
                -18870.0
            );
        }

        #[test]
        fn test_invalid_bracket_placement() {
            assert!(evaluate("(2+2").is_err());
            assert!(evaluate("3*7)").is_err());
            assert!(evaluate("7)").is_err());
            assert!(evaluate("()").is_err());
            assert!(evaluate("3*7(").is_err());
        }

        #[test]
        fn test_invalid_factorial() {
            assert!(evaluate("21!").is_err());
            assert!(evaluate("10000!").is_err());
        }
    }
}
