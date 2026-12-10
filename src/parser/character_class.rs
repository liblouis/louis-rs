//! Create, modify and query named sets of characters
//!
//! Character classes or character attributes as liblouis also calls them, are named sets of
//! characters. They are mostly used in regular expressions but also for braille indication.

use crate::collections::{HashMap, HashSet};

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
pub struct CharacterClasses {
    classes: HashMap<CharacterClass, HashSet<char>>,
    /// Every character in any class, kept as the classes are filled: whether a character
    /// is defined is asked for most characters of the input, and asking each class in turn
    /// costs a lookup per class
    defined: HashSet<char>,
}

impl CharacterClasses {
    #[cfg(test)]
    pub fn new(mappings: &[(CharacterClass, &[char])]) -> Self {
        let classes = HashMap::from_iter(
            mappings
                .iter()
                .cloned()
                .map(|(class, chars)| (class, HashSet::from_iter(chars.iter().cloned()))),
        );
        let defined = classes.values().flatten().copied().collect();
        Self { classes, defined }
    }

    pub fn insert(&mut self, class: CharacterClass, c: char) -> bool {
        self.defined.insert(c);
        self.classes.entry(class).or_default().insert(c)
    }

    /// Define `class`, without characters if it has none yet, so that a test naming it is
    /// valid in every stage
    pub fn define(&mut self, class: CharacterClass) {
        self.classes.entry(class).or_default();
    }

    pub fn insert_dot(&mut self, class: CharacterClass, dot: &BrailleChar) -> bool {
        self.defined.insert(dot.to_unicode());
        self.classes
            .entry(class)
            .or_default()
            .insert(dot.to_unicode())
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
        self.classes.get(class).cloned()
    }

    /// Every character in any class
    pub fn chars(&self) -> HashSet<char> {
        self.defined.clone()
    }

    /// Whether `c` is in some class, which means the table defines it
    pub fn defines(&self, c: char) -> bool {
        self.defined.contains(&c)
    }

    /// Whether `c` is a space: in the space class, or in no class at all, as liblouis gives
    /// a character the table doesn't define the attributes of a space
    pub fn is_whitespace(&self, c: char) -> bool {
        self.classes
            .get(&CharacterClass::Space)
            .is_some_and(|class| class.contains(&c))
            || !self.defines(c)
    }
}
