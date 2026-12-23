use pyo3::prelude::*;

#[pyfunction]
fn token(text : &str) -> Vec<String> {
    let mut sentences = Vec::new();
    for sentence in text.split(['.',',','!','?']){
        let sentence = sentence.trim();
        if !sentence.is_empty(){
            sentences.push(sentence);
        }
    }
    let mut tokens = Vec::new();
    for sentence_token in sentences{
        for token in sentence_token.split_whitespace(){
            if !token.is_empty(){
                tokens.push(token.to_string());
            }
        }
    }
    return tokens;
}

#[pyfunction]
fn token_id(tokens: Vec<String>) -> (Vec<usize>, Vec<String>){
    let mut token_ids = Vec::new();
    let mut token_list : Vec<String> = Vec::new();
    for token in tokens{
        let mut enthalten = false;
        if !token_list.is_empty(){
            for (i,list_word) in token_list.iter().enumerate(){
                if &token==list_word{
                    enthalten=true;
                    token_ids.push(i);
                    break;
                }        
            }
            if !enthalten {
                token_list.push(token);
                token_ids.push(token_list.len() - 1);
            }
            
        }
        else{
            token_list.push(token);
            token_ids.push(0);
        }
    }
    return (token_ids,token_list);
}

#[pymodule]
#[pyo3(name = "token_ID")]
fn token_ID(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_function(wrap_pyfunction!(token, m)?)?;
    m.add_function(wrap_pyfunction!(token_id, m)?)?;
    Ok(())
}
