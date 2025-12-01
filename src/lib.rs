use std::collections::HashMap;
use std::iter::Peekable;

#[derive(Debug)]
pub enum JSONValue {
    Array(JSONArray),
    Object(JSONObject),
    Bool(bool),
    Float(f32),
    Integer(i32),
    String(String)
}

#[derive(Debug)]
pub struct JSONArray(pub Vec<JSONValue>);

#[derive(Debug)]
pub struct JSONObject(pub HashMap<String, JSONValue>);

#[derive(Debug, PartialEq)]
pub enum JSONToken {
    OpenCurlyBracket,
    ClosedCurlyBracket,
    OpenSquareBracket,
    ClosedSquareBracket,
    Comma,
    Colon,
    StringLiteral(String),
    BoolLiteral(bool),
    FloatLiteral(f32),
    IntegerLiteral(i32),
    ParseError
}

pub struct Tokenizer<I> where I: Iterator<Item=char> {
    source: Peekable<I>,
    failed: bool
}

impl<I> Iterator for Tokenizer<I> where I: Iterator<Item=char> {
    type Item = JSONToken;

    fn next(&mut self) -> Option<JSONToken> {
        'outer: loop {
            if self.failed {
                return Some(JSONToken::ParseError);
            }

            let Some(char) = self.source.next() else {return None};

            match char {
                ' ' => continue,
                '\n' => continue,
                '{' => return Some(JSONToken::OpenCurlyBracket),
                '}' => return Some(JSONToken::ClosedCurlyBracket),
                '[' => return Some(JSONToken::OpenSquareBracket),
                ']' => return Some(JSONToken::ClosedSquareBracket),
                ',' => return Some(JSONToken::Comma),
                ':' => return Some(JSONToken::Colon),
                '"' => {
                    let mut literal = String::new();
                    let mut ignore = false;
                    loop {
                        let Some(char) = self.source.next() else {
                            self.failed = true;
                            continue 'outer;
                        };

                        match char {
                            '"' if ignore => literal.push('"'),
                            '\\' if ignore => literal.push('\\'),
                            '"' => return Some(JSONToken::StringLiteral(literal)),
                            '\\' => {ignore = true; continue;},
                            _ if ignore => {self.failed = true; continue 'outer;},
                            x => literal.push(x)
                        }
                        ignore = false;
                    }
                },
                x@('0'|'1'|'2'|'3'|'4'|'5'|'6'|'7'|'8'|'9') => {
                    let mut literal = String::new();
                    literal.push(x);
                    let mut dot = false;

                    loop {
                        let Some(char) = self.source.peek() else {break};

                        match char {
                            y@('0'|'1'|'2'|'3'|'4'|'5'|'6'|'7'|'8'|'9') => {
                                literal.push(*y);
                                self.source.next();
                            },
                            '.' if !dot => {
                                literal.push('.');
                                self.source.next();
                                dot = true;
                            },
                            '.' => {
                                self.failed = true;
                                continue 'outer;
                            },
                            _ => break
                        }
                    }

                    match dot {
                        false => return Some(JSONToken::IntegerLiteral(literal.parse::<i32>().unwrap())),
                        true => return Some(JSONToken::FloatLiteral(literal.parse::<f32>().unwrap()))
                    }
                },
                't' => {
                    if self.source.next() != Some('r') {self.failed = true};
                    if self.source.next() != Some('u') {self.failed = true};
                    if self.source.next() != Some('e') {self.failed = true};
                    if self.failed {continue 'outer};
                    return Some(JSONToken::BoolLiteral(true));
                },
                'f' => {
                    if self.source.next() != Some('a') {self.failed = true};
                    if self.source.next() != Some('l') {self.failed = true};
                    if self.source.next() != Some('s') {self.failed = true};
                    if self.source.next() != Some('e') {self.failed = true};
                    if self.failed {continue 'outer};
                    return Some(JSONToken::BoolLiteral(false));
                },
                _ => self.failed = true
            }
        }
    }
}

pub trait TokenizerExtension: Iterator<Item=char> {
    fn tokenize(self) -> impl Iterator<Item=JSONToken>;
}

impl<I> TokenizerExtension for I where I: Iterator<Item=char> {
    fn tokenize(self) -> impl Iterator<Item=JSONToken> {
        Tokenizer {source: self.peekable(), failed: false}
    }
}

pub fn parse_value<I>(iter: &mut Peekable<I>) -> Option<JSONValue> where I: Iterator<Item=JSONToken> {
    let result = match iter.peek() {
        Some(JSONToken::OpenCurlyBracket) => parse_object(iter).map(|x| JSONValue::Object(x)),
        Some(JSONToken::OpenSquareBracket) => parse_array(iter).map(|x| JSONValue::Array(x)),
        Some(JSONToken::FloatLiteral(x)) => Some(JSONValue::Float(*x)),
        Some(JSONToken::IntegerLiteral(x)) => Some(JSONValue::Integer(*x)),
        Some(JSONToken::BoolLiteral(x)) => Some(JSONValue::Bool(*x)),
        Some(JSONToken::StringLiteral(x)) => Some(JSONValue::String(x.clone())),
        _ => None
    };

    match result {
        Some(JSONValue::Float(_)) | Some(JSONValue::Integer(_)) | Some(JSONValue::String(_)) | Some(JSONValue::Bool(_)) => _ = iter.next(),
        _ => ()
    }

    return result;
}

pub fn parse_array<I>(iter: &mut Peekable<I>) -> Option<JSONArray> where I: Iterator<Item=JSONToken> {
    let mut array: Vec<JSONValue> = Vec::new();

    if iter.next() != Some(JSONToken::OpenSquareBracket) {return None};
    loop {
        let Some(result) = parse_value(iter) else {return None};
        array.push(result);

        match iter.next() {
            Some(JSONToken::Comma) => (),
            Some(JSONToken::ClosedSquareBracket) => return Some(JSONArray(array)),
            _ => return None
        }
    }
}

pub fn parse_object<I>(iter: &mut Peekable<I>) -> Option<JSONObject> where I: Iterator<Item=JSONToken> {
    let mut object: HashMap<String, JSONValue> = HashMap::new();

    if iter.next() != Some(JSONToken::OpenCurlyBracket) {return None};
    loop {
        let Some(JSONToken::StringLiteral(key)) = iter.next() else {return None};
        if iter.next() != Some(JSONToken::Colon) {return None};
        let Some(result) = parse_value(iter) else {return None};
        object.insert(key, result);
        
        match iter.next() {
            Some(JSONToken::Comma) => (),
            Some(JSONToken::ClosedCurlyBracket) => return Some(JSONObject(object)),
            _ => return None
        }
    }
}

pub fn parse(input: &str) -> Option<JSONValue> {
    let mut iter = input.chars().tokenize().peekable();
    parse_value(&mut iter)
}