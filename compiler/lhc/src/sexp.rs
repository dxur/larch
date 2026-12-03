//! The s-expression syntax of `.lhcir` files.

#[derive(Debug)]
pub enum Sx {
    List(Vec<Sx>),
    Str(Vec<u8>),
    Atom(String),
}

impl Sx {
    pub fn list(&self) -> Option<&[Sx]> {
        match self {
            Sx::List(l) => Some(l),
            _ => None,
        }
    }

    pub fn atom(&self) -> Option<&str> {
        match self {
            Sx::Atom(a) => Some(a),
            _ => None,
        }
    }

    pub fn bytes(&self) -> Option<&[u8]> {
        match self {
            Sx::Str(s) => Some(s),
            _ => None,
        }
    }

    pub fn string(&self) -> Option<String> {
        self.bytes().map(|b| String::from_utf8_lossy(b).into_owned())
    }

    /// The head atom of a list, e.g. `app` in `(app f x)`.
    pub fn head(&self) -> Option<(&str, &[Sx])> {
        let l = self.list()?;
        Some((l.first()?.atom()?, &l[1..]))
    }
}

/// Parse a sequence of top-level forms. Iterative, so deep nesting is fine.
pub fn parse_all(src: &[u8]) -> Result<Vec<Sx>, String> {
    let mut stack: Vec<Vec<Sx>> = vec![Vec::new()];
    let mut i = 0;
    let delim = |c: u8| matches!(c, b' ' | b'\n' | b'\t' | b'\r' | b'(' | b')' | b'"');
    while i < src.len() {
        match src[i] {
            b' ' | b'\n' | b'\t' | b'\r' => i += 1,
            b'(' => {
                stack.push(Vec::new());
                i += 1;
            }
            b')' => {
                if stack.len() < 2 {
                    return Err(format!("unbalanced `)` at byte {i}"));
                }
                let l = stack.pop().unwrap();
                stack.last_mut().unwrap().push(Sx::List(l));
                i += 1;
            }
            b'"' => {
                i += 1;
                let mut out = Vec::new();
                loop {
                    match src.get(i) {
                        None => return Err("unterminated string".into()),
                        Some(b'"') => {
                            i += 1;
                            break;
                        }
                        Some(b'\\') => match src.get(i + 1) {
                            Some(b'x') => {
                                let hex = src.get(i + 2..i + 4).ok_or("truncated \\x escape")?;
                                let hex = std::str::from_utf8(hex).map_err(|e| e.to_string())?;
                                out.push(u8::from_str_radix(hex, 16).map_err(|e| e.to_string())?);
                                i += 4;
                            }
                            Some(&c) => {
                                out.push(c);
                                i += 2;
                            }
                            None => return Err("truncated escape".into()),
                        },
                        Some(&c) => {
                            out.push(c);
                            i += 1;
                        }
                    }
                }
                stack.last_mut().unwrap().push(Sx::Str(out));
            }
            _ => {
                let start = i;
                while i < src.len() && !delim(src[i]) {
                    i += 1;
                }
                let atom = String::from_utf8_lossy(&src[start..i]).into_owned();
                stack.last_mut().unwrap().push(Sx::Atom(atom));
            }
        }
    }
    if stack.len() != 1 {
        return Err("unbalanced `(`".into());
    }
    Ok(stack.pop().unwrap())
}
