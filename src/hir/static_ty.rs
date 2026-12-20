//! What NVSE's compiler takes an expression for before anything runs, and
//! what it lets one of these stand in for. The types are its `Token_Type`,
//! and the rules the ones of `CanConvertOperand` and of the operators in
//! xNVSE's `ScriptTokens.cpp` and `ScriptUtils.cpp`.
//!
//! The compiler goes by these alone: an expression that evaluates to a string
//! is no string to it, and one that it takes for a string is one whatever it
//! evaluates to.

/// What the compiler takes an expression for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StaticTy {
    Number,
    Boolean,
    String,
    /// The name of a form, and what a command returns that is one.
    Form,
    /// What a `ref` variable is where a function returns it, and nowhere
    /// else.
    Ref,
    Array,
    /// An element of an array, which is one whatever is in it. What is in it
    /// is an array to the compiler once it is in a variable of its own.
    Element,
    /// The `a:b` in the brackets of a subscript.
    Slice,
    /// A variable of the script that is declared as a number. A variable is
    /// no value of its type to the compiler, but converts to one.
    NumericVar,
    RefVar,
    StringVar,
    ArrayVar,
    /// Anything: what the compiler knows no type of, like a variable of
    /// another script and what a script is called for.
    Ambiguous,
    Pair,
    /// A character or a slice of a string variable.
    AssignableString,
    /// A function, where it is written.
    Lambda,
    /// What a function that returns no value is called for, which the
    /// compiler takes nowhere that a value goes.
    Nothing,
}

/// The builds of xNVSE, each of which has the compiler. They differ in one
/// conversion: the editor takes an element of an array for anything, and the
/// game does not.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Build {
    Editor,
    Game,
}

impl StaticTy {
    /// Whether a value of this type goes where the compiler asks for one of
    /// another, which is what its rules are written in.
    fn converts_to(self, to: Self, build: Build) -> bool {
        use StaticTy::*;

        self == to
            || match self {
                Number => to == Boolean,
                Boolean => to == Number,
                String | Form | Array => to == Boolean,
                Ref | RefVar => matches!(to, Form | Boolean),
                NumericVar => matches!(to, Number | Boolean),
                StringVar => matches!(to, String | Boolean),
                ArrayVar => matches!(to, Array | Boolean),
                Element => {
                    matches!(to, Number | Form | String | Array | Boolean)
                        || (to == Ambiguous && build == Build::Editor)
                }
                AssignableString => to == String,
                Lambda => to == Form,
                Slice | Ambiguous | Pair | Nothing => false,
            }
    }

    /// What a function returns that has a `return` with a value of this
    /// type: a variable is a value of its type from there on.
    pub fn returned(self) -> Self {
        match self {
            Self::NumericVar => Self::Number,
            Self::StringVar => Self::String,
            Self::ArrayVar => Self::Array,
            Self::RefVar => Self::Ref,
            ty => ty,
        }
    }

    /// Whether a function that returns a value of the type `first` can
    /// return one of this type as well, in either build.
    pub fn is_returned_with(self, first: Self) -> bool {
        self.converts_to(first, Build::Editor) || self.converts_to(first, Build::Game)
    }

    pub fn is_string(self) -> bool {
        matches!(self, Self::String | Self::StringVar | Self::AssignableString)
    }

    pub fn is_array(self) -> bool {
        matches!(self, Self::Array | Self::ArrayVar)
    }
}

/// What a rule makes of the operands that it takes.
#[derive(Debug, Clone, Copy)]
enum Outcome {
    Is(StaticTy),
    /// What the right operand is.
    Right,
}

struct Rule {
    lhs: StaticTy,
    rhs: StaticTy,
    outcome: Outcome,
    /// The rule takes its operands in either order.
    is_symmetric: bool,
}

const fn rule(lhs: StaticTy, rhs: StaticTy, result: StaticTy) -> Rule {
    Rule { lhs, rhs, outcome: Outcome::Is(result), is_symmetric: true }
}

const fn ordered(lhs: StaticTy, rhs: StaticTy, result: StaticTy) -> Rule {
    Rule { lhs, rhs, outcome: Outcome::Is(result), is_symmetric: false }
}

/// The operators that make something else of their operands by what these
/// are. Any other one makes the same of all that it takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operator {
    /// `&&` and `||`.
    Logical,
    Add,
    Multiply,
    /// `a[b]`, with what is subscripted on the left.
    Subscript,
}

impl Operator {
    /// The rules of the operator, the first of which that takes the operands
    /// is the one that the compiler goes by.
    fn rules(self) -> &'static [Rule] {
        use StaticTy::*;

        const LOGICAL: &[Rule] =
            &[rule(Ambiguous, Ambiguous, Boolean), rule(Ambiguous, Boolean, Boolean), Rule {
                lhs: Boolean,
                rhs: Boolean,
                outcome: Outcome::Right,
                is_symmetric: true,
            }];
        const ADD: &[Rule] = &[
            rule(Ambiguous, Ambiguous, Ambiguous),
            rule(Ambiguous, Number, Number),
            rule(Ambiguous, String, String),
            rule(Number, Number, Number),
            rule(String, String, String),
        ];
        // A string times a number is the string that many times, so that a
        // number times anything might be a string.
        const MULTIPLY: &[Rule] = &[
            rule(Ambiguous, Ambiguous, Ambiguous),
            rule(String, Ambiguous, String),
            rule(Number, Ambiguous, Ambiguous),
            rule(Number, Number, Number),
            rule(String, Number, String),
        ];
        const SUBSCRIPT: &[Rule] = &[
            ordered(Array, Ambiguous, Element),
            ordered(String, Ambiguous, String),
            ordered(Ambiguous, String, Element),
            ordered(Ambiguous, Number, Ambiguous),
            ordered(Ambiguous, Ambiguous, Ambiguous),
            ordered(Ambiguous, Slice, Ambiguous),
            ordered(Array, Number, Element),
            ordered(Array, String, Element),
            ordered(Element, Number, AssignableString),
            ordered(StringVar, Number, AssignableString),
            ordered(Element, Slice, AssignableString),
            ordered(StringVar, Slice, AssignableString),
            ordered(String, Number, String),
            ordered(Array, Slice, Array),
            ordered(String, Slice, String),
        ];

        match self {
            Self::Logical => LOGICAL,
            Self::Add => ADD,
            Self::Multiply => MULTIPLY,
            Self::Subscript => SUBSCRIPT,
        }
    }

    fn result_in(self, lhs: StaticTy, rhs: StaticTy, build: Build) -> Option<StaticTy> {
        let takes = |a: StaticTy, b: StaticTy, rule: &Rule| {
            a.converts_to(rule.lhs, build) && b.converts_to(rule.rhs, build)
        };
        let rule = self
            .rules()
            .iter()
            .find(|x| takes(lhs, rhs, x) || (x.is_symmetric && takes(rhs, lhs, x)))?;

        Some(match rule.outcome {
            Outcome::Is(ty) => ty,
            Outcome::Right => rhs,
        })
    }

    /// What the compiler makes of two operands. `None` is for the operands
    /// that it has no rule for, which is a script that doesn't compile, and
    /// for the ones that the two builds make something else of.
    pub fn result(self, lhs: StaticTy, rhs: StaticTy) -> Option<StaticTy> {
        let editor = self.result_in(lhs, rhs, Build::Editor)?;
        (self.result_in(lhs, rhs, Build::Game)? == editor).then_some(editor)
    }
}

#[cfg(test)]
mod tests {
    use super::{Operator::*, StaticTy::*, *};

    #[test]
    fn a_variable_converts_to_a_value_of_its_type() {
        for build in [Build::Editor, Build::Game] {
            assert!(NumericVar.converts_to(Number, build));
            assert!(StringVar.converts_to(String, build));
            assert!(ArrayVar.converts_to(Array, build));
            assert!(RefVar.converts_to(Form, build));
            assert!(!Number.converts_to(NumericVar, build));
            assert!(!Form.converts_to(RefVar, build));
            // Nothing converts to anything, and anything to nothing else.
            assert!(!Number.converts_to(Ambiguous, build));
            assert!(!Ambiguous.converts_to(Number, build));
            assert!(Ambiguous.converts_to(Ambiguous, build));
        }
    }

    #[test]
    fn an_element_is_anything_to_the_editor_alone() {
        assert!(Element.converts_to(Ambiguous, Build::Editor));
        assert!(!Element.converts_to(Ambiguous, Build::Game));
        assert!(Element.is_returned_with(Ambiguous));
        assert!(!Ambiguous.is_returned_with(Element));

        // The game adds two of them as numbers.
        assert_eq!(Add.result(Element, Element), None);
        assert_eq!(Add.result(Element, Number), Some(Number));
        assert_eq!(Add.result(StringVar, Element), Some(String));
        assert_eq!(Logical.result(Element, StringVar), None);
        assert_eq!(Subscript.result(Element, Number), None);
    }

    #[test]
    fn a_function_returns_what_converts_to_its_first_value() {
        assert!(Boolean.is_returned_with(Number));
        assert!(Number.is_returned_with(Boolean));
        assert!(String.is_returned_with(Boolean));
        assert!(!Boolean.is_returned_with(String));
        assert!(!Form.is_returned_with(Number));
        assert!(!Number.is_returned_with(Form));
        // A `ref` variable is a form, and a form is no `ref` variable.
        assert_eq!(RefVar.returned(), Ref);
        assert!(Ref.is_returned_with(Form));
        assert!(!Form.is_returned_with(Ref));
        assert!(Lambda.is_returned_with(Form));
        assert!(!Lambda.is_returned_with(Number));
        assert!(Element.is_returned_with(Number));
        assert!(!Number.is_returned_with(Element));
        assert!(AssignableString.is_returned_with(String));
        assert!(!String.is_returned_with(AssignableString));
        assert!(!Nothing.is_returned_with(Number));
    }

    #[test]
    fn operators_go_by_their_first_rule_that_takes_the_operands() {
        assert_eq!(Multiply.result(NumericVar, Ambiguous), Some(Ambiguous));
        assert_eq!(Multiply.result(Ambiguous, NumericVar), Some(Ambiguous));
        assert_eq!(Multiply.result(StringVar, Ambiguous), Some(String));
        assert_eq!(Multiply.result(Number, Number), Some(Number));
        assert_eq!(Multiply.result(String, Number), Some(String));
        assert_eq!(Multiply.result(Form, Number), None);

        assert_eq!(Add.result(NumericVar, Ambiguous), Some(Number));
        assert_eq!(Add.result(Ambiguous, String), Some(String));
        assert_eq!(Add.result(Ambiguous, Ambiguous), Some(Ambiguous));
        assert_eq!(Add.result(Number, String), None);

        assert_eq!(Logical.result(NumericVar, StringVar), Some(StringVar));
        assert_eq!(Logical.result(Ambiguous, StringVar), Some(Boolean));
        assert_eq!(Logical.result(StringVar, Ambiguous), Some(Boolean));
        assert_eq!(Logical.result(Form, ArrayVar), Some(ArrayVar));
        assert_eq!(Logical.result(Pair, Number), None);
    }

    #[test]
    fn a_subscript_goes_by_what_is_subscripted() {
        assert_eq!(Subscript.result(ArrayVar, Number), Some(Element));
        assert_eq!(Subscript.result(Array, StringVar), Some(Element));
        assert_eq!(Subscript.result(ArrayVar, Ambiguous), Some(Element));
        assert_eq!(Subscript.result(ArrayVar, Element), Some(Element));
        assert_eq!(Subscript.result(ArrayVar, Slice), Some(Array));
        // A string variable has characters that can be assigned to.
        assert_eq!(Subscript.result(StringVar, NumericVar), Some(AssignableString));
        assert_eq!(Subscript.result(StringVar, Slice), Some(AssignableString));
        assert_eq!(Subscript.result(StringVar, Ambiguous), Some(String));
        assert_eq!(Subscript.result(String, Number), Some(String));
        assert_eq!(Subscript.result(AssignableString, Number), Some(String));
        assert_eq!(Subscript.result(Ambiguous, String), Some(Element));
        assert_eq!(Subscript.result(Ambiguous, Number), Some(Ambiguous));
        assert_eq!(Subscript.result(Number, Number), None);
    }
}
