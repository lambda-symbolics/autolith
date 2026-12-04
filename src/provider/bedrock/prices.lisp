(in-package #:autolith)

;;;; -- Amazon Bedrock Prices --

(defparameter *bedrock-model-prices*
  '(("claude-fable-5-2"   8  1/5  40)
    ("claude-fable-5-1"   10 1/4  50)
    ("claude-fable-5"     10 1    50)
    ("claude-opus-5-5"    4  1/5  20)
    ("claude-opus-5"      5  1/2  25)
    ("claude-opus-4-8"    5  1/2  25)
    ("claude-opus-4-7"    5  1/2  25)
    ("claude-opus-4-6-v1" 5  1/2  25)
    ("claude-sonnet-5-5"  2  1/10 10)
    ("claude-sonnet-5"    2  1/5  10)
    ("claude-sonnet-4-6"  3  3/10 15)
    ("claude-haiku-4-5"   1  1/10 5))
  "Amazon Bedrock prices of global cross-Region inference as (MODEL INPUT CACHE-READ OUTPUT), US dollars per million tokens.

MODEL is a model identifier without its geography and publisher. The prices
are the on-demand prices of the standard tier at
https://aws.amazon.com/bedrock/pricing/ on 2026-11-30. Claude Haiku 5.5 is
absent, because its price has two prompt-length tiers.")

(defmethod provider-model-price
    ((provider bedrock-provider) (configuration configuration) &key usage)
  "Use configured prices, else the Amazon Bedrock list price at the prompt length of USAGE.

A global inference profile takes the price of global cross-Region inference.
Any other identifier takes the price of geographic and in-Region inference,
which is one tenth higher, and one fifth higher in an AWS GovCloud region.
Claude Haiku 5.5 changes its price above 100,000 prompt tokens. A cache write
costs 1.25 times input for five minutes and twice input for one hour."
  (declare (ignore provider))
  (or (provider--configured-model-price configuration)
      (let* ((model        (config :model configuration))
             (name         (anthropic--model-name model))
             (global-p     (uiop:string-prefix-p "global." model))
             (factor       (cond
                             (global-p
                              1)
                             ((uiop:string-prefix-p "us-gov-" (config :bedrock-region configuration))
                              6/5)
                             (t
                              11/10)))
             (input-tokens (and (json-object-p usage) (json-get usage "input_tokens")))
             (rates
               (if (equal name "claude-haiku-5-5")
                   (when (typep input-tokens '(integer 0))
                     (if (<= input-tokens 100000)
                         (list 1/10 1/100 1/2)
                         (list 1/2 1/20 5/2)))
                   (rest (assoc name *bedrock-model-prices* :test #'equal)))))
        (when rates
          (destructuring-bind (input cache-read output) rates
            (make-model-price
             :input       (* factor input)
             :cache-read  (* factor cache-read)
             :cache-write (* factor input (if (provider-prompt-cache-ttl configuration)
                                              2
                                              5/4))
             :output      (* factor output)
             :source      (format nil "Amazon Bedrock ~:[geographic and in-Region~;global~] list prices, 2026-11-30"
                                  global-p)))))))
