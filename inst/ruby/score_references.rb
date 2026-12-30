# Confidence of the anystyle parser, one reference per line.
#
# Usage: ruby score_references.rb INPUT OUTPUT [MODEL]
#
# Writes one JSON object per reference: `min` and `mean`, over its tokens, of the probability
# of the label anystyle gives to the token, and `labels`, the lowest probability by label.
#
# The labels are those of the usual parse (Viterbi). The probabilities (posterior) come from a
# second run of the model, whose best label may differ: the label of the usual parse is then
# less probable than that one, and its probability is at most min(p, 1 - p), the value used.
require 'anystyle'
require 'json'

input, output, model = ARGV
parser = model ? AnyStyle::Parser.new(model: model) : AnyStyle.parser
text = File.read(input, encoding: 'UTF-8')

# [label, score] of each token, by reference
tokens = ->(dataset) { dataset.map { |sequence| sequence.map { |token| [token.label.to_s, token.score.to_f] } } }
labelled = tokens.(parser.model.label(parser.prepare(text)))
scored = tokens.(parser.model.label(parser.prepare(text), score: true, posterior: true))
abort 'Error processing: different numbers of references' if labelled.length != scored.length

File.open(output, 'w:UTF-8') do |file|
  labelled.zip(scored) do |usual, posterior|
    by_label = Hash.new { |hash, key| hash[key] = [] }
    usual.each_with_index do |(label, _), i|
      other, score = posterior[i]
      score = [score, 1 - score].min if other != label
      by_label[label] << score
    end
    all = by_label.values.flatten
    file.puts({ min: all.min, mean: all.sum / all.length, labels: by_label.transform_values(&:min) }.to_json)
  end
end
