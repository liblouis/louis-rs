//! Create, modify and query named sets of characters
//!
//! Character classes or character attributes as liblouis also calls them, are named sets of
//! characters. They are mostly used in regular expressions but also for braille indication.

use std::collections::{HashMap, HashSet};

use crate::parser::braille::{BrailleChar, BrailleChars};
use crate::translator::CharacterDefinition;

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum CharacterClass {
    Space,
    Digit,
    Litdigit,
    Letter,
    Uppercase,
    Lowercase,
    Punctuation,
    Sign,
    Math,
    Seqdelimiter,
    Seqbeforechars,
    Seqafterchars,
    UserDefined(String),
}

impl From<&str> for CharacterClass {
    fn from(value: &str) -> Self {
        match value {
            "space" => CharacterClass::Space,
            "digit" => CharacterClass::Digit,
            "litdigit" => CharacterClass::Litdigit,
            "letter" => CharacterClass::Letter,
            "uppercase" => CharacterClass::Uppercase,
            "lowercase" => CharacterClass::Lowercase,
            "punctuation" => CharacterClass::Punctuation,
            "sign" => CharacterClass::Sign,
            "math" => CharacterClass::Math,
            "seqdelimiter" => CharacterClass::Seqdelimiter,
            "seqbeforechars" => CharacterClass::Seqbeforechars,
            "seqafterchars" => CharacterClass::Seqafterchars,
            class => Self::UserDefined(class.to_string()),
        }
    }
}

/// A mapping between a character class and the associated set of characters
#[derive(Debug, Default, Clone)]
pub struct CharacterClasses(HashMap<CharacterClass, HashSet<char>>, Vec<CharacterClass>);

impl CharacterClasses {
    #[cfg(test)]
    pub fn new(mappings: &[(CharacterClass, &[char])]) -> Self {
        Self(
            HashMap::from_iter(
                mappings
                    .iter()
                    .cloned()
                    .map(|(class, chars)| (class, HashSet::from_iter(chars.iter().cloned()))),
            ),
            Vec::new(),
        )
    }

    /// C assigns user attribute bits once, in first declaration order.
    pub fn declare_user_class(&mut self, class: &CharacterClass) {
        // Numbered attributes 0..7 have a separate bit allocation in C;
        // they do not consume the named attributes addressed by w..z.
        if matches!(class, CharacterClass::UserDefined(name) if !(name.len() == 1 && name.as_bytes()[0].is_ascii_digit()))
            && !self.1.contains(class)
        {
            self.1.push(class.clone());
        }
        self.define(class.clone());
    }

    pub fn by_order(&self, order: u8) -> Option<HashSet<char>> {
        self.1
            .get(usize::from(order.checked_sub(1)?))
            .and_then(|class| self.get(class))
    }

    pub fn insert(&mut self, class: CharacterClass, c: char) -> bool {
        self.0.entry(class).or_default().insert(c)
    }

    /// Define `class`, without characters if it has none yet, so that a test naming it is
    /// valid in every stage
    pub fn define(&mut self, class: CharacterClass) {
        self.0.entry(class).or_default();
    }

    pub fn insert_dot(&mut self, class: CharacterClass, dot: &BrailleChar) -> bool {
        self.0.entry(class).or_default().insert(dot.to_unicode())
    }

    pub fn insert_dots(&mut self, class: CharacterClass, dots: &BrailleChars) -> bool {
        if dots.len() == 1 {
            let dot = dots.iter().next().unwrap();
            self.insert_dot(class, dot)
        } else {
            false
        }
    }

    pub fn insert_associated_dot(
        &mut self,
        class: CharacterClass,
        c: char,
        character_definitions: &CharacterDefinition,
    ) -> bool {
        // the class exists even if none of its characters has a single cell
        self.define(class.clone());
        // if there is an associated single cell braille dot for the character add it to the
        // dots_classes
        if let Some(dots) = character_definitions.get(&c)
            && dots.chars().count() == 1
        {
            let dot = dots.chars().next().unwrap();
            self.insert(class, dot)
        } else {
            false
        }
    }

    pub fn get(&self, class: &CharacterClass) -> Option<HashSet<char>> {
        self.0.get(class).cloned()
    }

    /// Whether `c` is in some class, which means the table defines it
    pub fn defines(&self, c: char) -> bool {
        self.0.values().any(|chars| chars.contains(&c))
    }

    pub fn is_whitespace(&self, c: char) -> bool {
        self.0
            .get(&CharacterClass::Space)
            .is_some_and(|class| class.contains(&c))
    }
}
