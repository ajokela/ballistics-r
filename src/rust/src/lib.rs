#![allow(deprecated)]

mod convert;
mod mappers;
mod mod_atmosphere;
mod mod_cards_pdf;
mod mod_drag_bc;
mod mod_optics_reticles;
mod mod_physics;
mod mod_profiles_utilities;
mod mod_solver;
mod mod_truing;
mod mod_uncertainty;
mod mod_wind;

use extendr_api::prelude::*;

extendr_module! {
    mod ballistics;
    use mod_solver;
    use mod_atmosphere;
    use mod_wind;
    use mod_drag_bc;
    use mod_physics;
    use mod_uncertainty;
    use mod_truing;
    use mod_optics_reticles;
    use mod_cards_pdf;
    use mod_profiles_utilities;
}
