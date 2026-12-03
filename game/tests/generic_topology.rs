use std::sync::Arc;

use heddobureika_game::{
    GenericTopology, GridTopology, LogicalState, PlayRules, PlayableState, PuzzleTopology,
    TopologySpec, TriangularTessellationTopology, build_topology_from_spec,
};

#[test]
fn arc_dyn_topology_works_with_playable_state() {
    let topology: GenericTopology = Arc::new(GridTopology::try_new(2, 1).expect("valid grid"));
    let playable = PlayableState::new(LogicalState::new(topology), PlayRules::default());

    assert_eq!(playable.piece_count(), 2);
    assert_eq!(playable.logical.edge_count(), 1);
}

#[test]
fn descriptors_build_supported_topologies() {
    let grid =
        build_topology_from_spec(&TopologySpec::grid(3, 2)).expect("grid descriptor should build");
    assert_eq!(grid.piece_count(), 6);
    assert_eq!(grid.edge_count(), 7);

    let triangular = build_topology_from_spec(&TopologySpec::triangular_tessellation(3, 5))
        .expect("triangular descriptor should build");
    assert!(triangular.piece_count() > 0);
    assert!(triangular.edge_count() > 0);
}

#[test]
fn concrete_topologies_report_descriptors() {
    let grid = GridTopology::try_new(2, 3).expect("valid grid");
    assert_eq!(grid.to_spec(), TopologySpec::grid(2, 3));

    // `example_3x2` builds a horizontal (3 lines, 5 points) lattice.
    let triangular = TriangularTessellationTopology::example_3x2();
    assert_eq!(
        triangular.to_spec(),
        TopologySpec::triangular_tessellation(3, 5)
    );
}

/// Specs come from peers and stored data; an absurd declared size must be
/// refused before any per-piece work is done.
#[test]
fn oversized_specs_are_rejected_without_being_built() {
    for spec in [
        TopologySpec::grid(u32::MAX, u32::MAX),
        TopologySpec::grid(200, 101),
        TopologySpec::hexagonal(1_000_001, 1_000, 1.5),
        TopologySpec::triangular_tessellation(100_000, 100_000),
        TopologySpec::voronoi(50_000_000, 1, 1.5),
    ] {
        assert!(
            build_topology_from_spec(&spec).is_none(),
            "{} should be rejected",
            spec.tag
        );
    }
    assert!(build_topology_from_spec(&TopologySpec::grid(200, 100)).is_some());
}

/// Grid, hexagonal and triangular answer `piece_extent_mm` from a constant or
/// a cache; both must agree with the edge-derived definition they replace.
#[test]
fn cached_piece_extents_match_the_edge_derived_definition() {
    use heddobureika_game::PieceId;
    use heddobureika_game::traits::topology::piece_extents_from_edges;

    let topologies: Vec<GenericTopology> = [
        TopologySpec::grid(1, 1),
        TopologySpec::grid(5, 1),
        TopologySpec::grid(1, 5),
        TopologySpec::grid(4, 3),
        TopologySpec::hexagonal(5, 4, 1.5),
        TopologySpec::hexagonal(7, 3, 2.4),
        TopologySpec::triangular_tessellation(3, 4),
    ]
    .iter()
    .map(|spec| build_topology_from_spec(spec).expect("buildable"))
    .collect();
    for topology in topologies {
        let expected = piece_extents_from_edges(&topology);
        assert_eq!(expected.len(), topology.piece_count() as usize);
        for (idx, extent) in expected.iter().enumerate() {
            assert_eq!(
                topology.piece_extent_mm(PieceId(idx as u32)),
                *extent,
                "{} piece {idx}",
                topology.to_spec().tag
            );
        }
    }
}

/// The app, worker and session all hold topologies behind `Arc<dyn …>`, so a
/// wrapper that fell back to the trait default would silently discard a
/// topology's own extent.
#[test]
fn wrappers_forward_a_topology_s_own_piece_extent() {
    use heddobureika_game::{PieceId, VoronoiTopology};

    let concrete = VoronoiTopology::try_new(40, 3, 16.0 / 9.0).expect("voronoi");
    let wrapped: GenericTopology = Arc::new(concrete.clone());
    for idx in 0..concrete.piece_count() {
        let piece = PieceId(idx);
        assert_eq!(
            wrapped.piece_extent_mm(piece),
            concrete.piece_extent_mm(piece)
        );
    }
    assert_eq!(
        wrapped.typical_piece_extent_mm(),
        concrete.typical_piece_extent_mm()
    );
}
