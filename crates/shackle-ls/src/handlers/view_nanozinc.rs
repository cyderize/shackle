use std::{panic::AssertUnwindSafe, path::PathBuf};

use lsp_server::{ErrorCode, ResponseError};
use shackle::{CompileTarget, Model, Solver};
use shackle_hir::{
	db::{CompilerDatabase, Setter},
	input::{InputFiles, NamedModelFile},
};

use crate::{
	db::LanguageServerContext,
	dispatch::RequestHandler,
	extensions::{ViewNanoZinc, ViewNanoZincParams},
	utils::uri_to_path,
};

#[derive(Debug)]
pub(crate) struct ViewNanoZincHandler;

impl RequestHandler<ViewNanoZinc, (AssertUnwindSafe<Model>, Option<PathBuf>)>
	for ViewNanoZincHandler
{
	fn prepare(
		db: &mut impl LanguageServerContext,
		params: ViewNanoZincParams,
	) -> Result<(AssertUnwindSafe<Model>, Option<PathBuf>), ResponseError> {
		let _ = db.set_active_file_from_document(&params.document.text_document)?;
		let mut scratch = db.new_scratch_database();
		let file = NamedModelFile::new(&scratch, uri_to_path(&params.document.text_document.uri));
		let _ = InputFiles::get(&scratch)
			.set_files(&mut scratch)
			.to(vec![file.into()]);
		let mut model = Model::from_database(scratch);
		model.set_target(CompileTarget::NanoZinc);
		let data = params
			.data_uri
			.map(|uri| {
				if uri
					.scheme()
					.is_none_or(|s| !s.as_str().eq_ignore_ascii_case("file"))
				{
					return Err(ResponseError {
						code: ErrorCode::InvalidParams as i32,
						message: "Data URI must be a file URI".into(),
						data: None,
					});
				}
				Ok(uri_to_path(&uri))
			})
			.transpose()?;
		Ok((AssertUnwindSafe(model), data))
	}

	fn execute(
		_: &CompilerDatabase,
		(model, data): (AssertUnwindSafe<Model>, Option<PathBuf>),
	) -> Result<String, ResponseError> {
		let solver = Solver::lookup("").expect("solver lookup is infallible");
		let result = model
			.0
			.compile(&solver)
			.map_err(|e| e.to_string())
			.and_then(|mut program| {
				if let Some(path) = data {
					program
						.add_data_files(std::iter::once(path.as_path()))
						.map_err(|e| e.to_string())?;
				}
				let mut output = Vec::new();
				program.write(&mut output).map_err(|e| e.to_string())?;
				String::from_utf8(output).map_err(|e| e.to_string())
			});
		Ok(result.unwrap_or_else(|error| {
			format!(
				"% NanoZinc generation failed:\n% {}",
				error.replace('\n', "\n% ")
			)
		}))
	}
}

#[cfg(test)]
mod tests {
	use super::*;
	use crate::handlers::tests::run_handler;
	use lsp_types::{TextDocumentIdentifier, TextDocumentPositionParams, Uri};
	use std::str::FromStr;

	fn view(source: &str, data_uri: Option<Uri>) -> String {
		run_handler::<ViewNanoZincHandler, ViewNanoZinc, _>(
			source,
			false,
			ViewNanoZincParams {
				data_uri,
				document: TextDocumentPositionParams {
					text_document: TextDocumentIdentifier {
						uri: Uri::from_str("file:///test.mzn").unwrap(),
					},
					position: Default::default(),
				},
			},
		)
		.unwrap()
	}

	#[test]
	fn renders_model_and_reports_missing_data() {
		let output = view("var 1..10: x; constraint x < 5; solve satisfy;", None);
		assert!(output.contains("var 1..4:"), "{output}");
		assert!(!output.contains("constraint fzn_int_lin_le"), "{output}");
		assert!(output.contains("solve satisfy;"), "{output}");
		let error = view("int: n; var 1..n: x; solve satisfy;", None);
		assert!(error.contains("NanoZinc generation failed"), "{error}");
		assert!(error.contains('n'), "{error}");
	}
	#[test]
	fn renders_with_saved_data_and_reports_invalid_data() {
		let dir = tempfile::tempdir().unwrap();
		let model = "int: n; var int: x; constraint x <= n; solve satisfy;";
		for (name, contents) in [("input.dzn", "n = 4;"), ("input.json", r#"{"n": 4}"#)] {
			let path = dir.path().join(name);
			std::fs::write(&path, contents).unwrap();
			let result = view(model, Some(crate::utils::path_to_uri(&path)));
			assert!(result.contains("var ..4:"), "{result}");
			assert!(!result.contains("constraint fzn_int_lin_le"), "{result}");
			assert!(result.contains("solve satisfy;"), "{result}");
		}
		let path = dir.path().join("invalid.dzn");
		std::fs::write(&path, "unknown = 4;").unwrap();
		let result = view(model, Some(crate::utils::path_to_uri(&path)));
		assert!(result.contains("NanoZinc generation failed"), "{result}");
	}
}
