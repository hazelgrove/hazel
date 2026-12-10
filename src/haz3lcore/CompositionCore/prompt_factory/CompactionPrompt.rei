let preamble_sections: list(string);
let output_contract_sections: list(string);
let preamble: string;
let agent_prompt_excerpt: unit => string;
let mk_system_prompt: (~dev_notes: string) => string;
