use std::{collections::HashSet, ops::Deref};

use crate::{board::Board, position::Position};

impl<T> Board<T> {
    /// Returns all [`Area`]s which fullfill the given predicate and are not
    /// connected to each other. The positions in the area are cardinally neighboured.
    pub fn cardinal_areas(
        &self,
        predicate: impl Fn(&T) -> bool,
    ) -> Vec<Area> {
        let mut areas = vec![];

        for (t, pos) in self.tiles_and_positions() {
            if !Self::pos_in_areas(pos, &areas) && predicate(t) {
                // There is no area with this position yet. Create one
                if let Some(area) = self.cardinal_area(pos, &predicate) {
                    areas.push(area);
                }
            }
        }

        areas
    }

    /// Returns all [`Area`]s which fullfill the given predicate and are not
    /// connected to each other. The positions in the area are neighboured in all directions.
    pub fn areas(
        &self,
        predicate: impl Fn(&T) -> bool,
    ) -> Vec<Area> {
        let mut areas = vec![];

        for (t, pos) in self.tiles_and_positions() {
            if !Self::pos_in_areas(pos, &areas) && predicate(t) {
                // There is no area with this position yet. Create one
                if let Some(area) = self.area(pos, &predicate) {
                    areas.push(area);
                }
            }
        }

        areas
    }

    fn pos_in_areas(
        pos: Position,
        areas: &[Area],
    ) -> bool {
        areas.iter().any(|a| a.contains(&pos))
    }

    /// Return the [`Area`] which contains the given position and all its
    /// cardinally reachable neighbours, if they fullfil the given predicate.
    ///
    /// Returns [`None`] if the position itself does not fulfill the predicate.
    pub fn cardinal_area(
        &self,
        start: Position,
        predicate: &impl Fn(&T) -> bool,
    ) -> Option<Area> {
        if !predicate(self.get_tile(start)?) {
            return None;
        }

        let mut area = HashSet::new();

        area.insert(start);

        self.collect_cardinal_area(start, predicate, &mut area);

        Some(Area(area))
    }

    /// Return the [`Area`] which contains the given position and all its
    /// reachable neighbours, if they fullfil the given predicate.
    ///
    /// Returns [`None`] if the position itself does not fulfill the predicate.
    pub fn area(
        &self,
        start: Position,
        predicate: &impl Fn(&T) -> bool,
    ) -> Option<Area> {
        if !predicate(self.get_tile(start)?) {
            return None;
        }

        let mut area = HashSet::new();

        area.insert(start);

        self.collect_area(start, predicate, &mut area);

        Some(Area(area))
    }

    fn collect_cardinal_area(
        &self,
        pos: Position,
        predicate: &impl Fn(&T) -> bool,
        area: &mut HashSet<Position>,
    ) {
        let neighbours = pos.cardinal_neighbours();

        for neighbour in neighbours {
            if let Some(tile) = self.get_tile(neighbour)
                && !area.contains(&neighbour)
                && predicate(tile)
            {
                area.insert(neighbour);
                self.collect_cardinal_area(neighbour, predicate, area);
            }
        }
    }

    fn collect_area(
        &self,
        pos: Position,
        predicate: &impl Fn(&T) -> bool,
        area: &mut HashSet<Position>,
    ) {
        let neighbours = pos.neighbours();

        for neighbour in neighbours {
            if let Some(tile) = self.get_tile(neighbour)
                && !area.contains(&neighbour)
                && predicate(tile)
            {
                area.insert(neighbour);
                self.collect_area(neighbour, predicate, area);
            }
        }
    }
}

#[derive(Default)]
pub struct Area(HashSet<Position>);

impl Deref for Area {
    type Target = HashSet<Position>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

#[cfg(test)]
mod tests {
    use crate::{board::Board, create_board, p};

    #[test]
    fn cardinal_area_works() {
        let board: Board<char> = create_board!(
            "
            bbbb
            baab
            baab
            bbbb
        "
        );

        let area = board.cardinal_area(p!(0, 0), &|&c| c == 'a');
        assert!(area.is_none());

        let area = board.cardinal_area(p!(1, 1), &|&c| c == 'a');
        assert!(area.is_some());
        assert_eq!(area.unwrap().len(), 4);

        let area = board.cardinal_area(p!(1, 1), &|&c| c == 'b');
        assert!(area.is_none());
    }

    #[test]
    fn area_works() {
        let board: Board<char> = create_board!(
            "
            bbbb
            baab
            baab
            bbbb
        "
        );

        let area = board.area(p!(0, 0), &|&c| c == 'a');
        assert!(area.is_none());

        let area = board.area(p!(1, 1), &|&c| c == 'a');
        assert!(area.is_some());
        assert_eq!(area.unwrap().len(), 4);

        let area = board.area(p!(1, 1), &|&c| c == 'b');
        assert!(area.is_none());
    }

    #[test]
    fn cardinal_areas_works() {
        let board: Board<char> = create_board!(
            "
            ......
            .aa.a.
            .aa...
            ...aa.
            .a.aa.
            ......
        "
        );

        let areas = board.cardinal_areas(|&c| c == 'a');

        assert_eq!(areas.len(), 4);
        // Areas area collected from top left to bottom right
        assert_eq!(areas[0].len(), 4);
        assert_eq!(areas[1].len(), 1);
        assert_eq!(areas[2].len(), 4);
        assert_eq!(areas[3].len(), 1);
    }

    #[test]
    fn areas_works() {
        let board: Board<char> = create_board!(
            "
            ......
            .aa.a.
            .aa...
            ...aa.
            .a.aa.
            ......
        "
        );

        let areas = board.areas(|&c| c == 'a');

        assert_eq!(areas.len(), 3);
        // Areas area collected from top left to bottom right
        assert_eq!(areas[0].len(), 8);
        assert_eq!(areas[1].len(), 1);
        assert_eq!(areas[2].len(), 1);
    }
}
