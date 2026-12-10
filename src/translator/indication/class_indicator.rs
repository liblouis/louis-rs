//! Capitals and modes on [`Tiers`] (ADR-0031)
//!
//! Capitals and every mode mark the runs of the characters with an attribute: uppercase,
//! `digit`, or a class the table defines. [`ClassIndicator`] says for each character what
//! [`Tiers`] needs to know:
//!
//! - in the run: it has the attribute
//! - carries the indication: it has the attribute, or a character with the attribute is
//!   based on it; with `base uppercase A a`, "a" carries capitals, and a letter without
//!   case doesn't. With `base digit 1 a` as well, "a" carries the `digit` mode, but "A",
//!   based on "a" for capitals, doesn't, as in liblouis
//! - ends a word indicator: it carries nothing and isn't one of the class's word
//!   characters, the letters and `capsmodechars` for capitals, the digits, `litdigit`s and
//!   numeric mode characters for `digit`, and the letters for any other mode

use crate::collections::{HashMap, HashSet};

use super::tiers::{Character, Tiers};
use crate::translator::ResolvedTranslation;

/// The indicators of capitals or of one mode, with the characters they hold for
#[derive(Debug, Clone)]
pub struct ClassIndicator {
    tiers: Tiers,
    /// The characters with the attribute
    members: HashSet<char>,
    /// The members and the characters they are based on
    carriers: HashSet<char>,
    /// The characters, besides those that carry it, that keep a word indicator going
    word_chars: HashSet<char>,
    spaces: HashSet<char>,
}

impl ClassIndicator {
    pub fn new(
        mut tiers: Tiers,
        members: HashSet<char>,
        word_chars: HashSet<char>,
        bases: &HashMap<char, char>,
        spaces: HashSet<char>,
    ) -> Self {
        tiers.letters_in_run_only(true);
        let carriers = members
            .iter()
            .map(|&c| root(bases, c))
            .chain(members.iter().copied())
            .collect();
        ClassIndicator {
            tiers,
            members,
            carriers,
            word_chars,
            spaces,
        }
    }

    /// The indications for `chars`, at their positions
    pub fn indications(&self, chars: &[char]) -> Vec<(usize, ResolvedTranslation)> {
        let characters: Vec<Character> = chars.iter().map(|&c| self.character(c)).collect();
        self.tiers.indications(&characters)
    }

    fn character(&self, c: char) -> Character {
        let carries = self.carriers.contains(&c);
        Character::new()
            .in_run(carries && self.members.contains(&c))
            .carries(carries)
            .ends_word(!carries && !self.word_chars.contains(&c))
            .space(self.spaces.contains(&c))
    }
}

/// The character `c` is based on, through all its `base` links, or `c` itself
fn root(bases: &HashMap<char, char>, c: char) -> char {
    // a table can't base a character on itself, but don't loop if one does
    let mut root = c;
    for _ in 0..bases.len() {
        match bases.get(&root) {
            Some(&base) => root = base,
            None => break,
        }
    }
    root
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn root_follows_the_base_links() {
        let bases = HashMap::from_iter([('Å', 'A'), ('A', 'a')]);
        assert_eq!(root(&bases, 'Å'), 'a');
        assert_eq!(root(&bases, 'b'), 'b');
        // a loop ends
        let bases = HashMap::from_iter([('a', 'b'), ('b', 'a')]);
        root(&bases, 'a');
    }
}
