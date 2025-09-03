//[[Rcpp::depends(RcppArmadillo)]]
#include <RcppArmadillo.h>
using namespace Rcpp;

//[[Rcpp::depends]]
//[[Rcpp::depends(RcppArmadillo)]]
namespace Get{
arma::mat Set2ndCol( arma::mat x, arma::vec y ){
  int n = y.n_elem;
  for(int i = 0; i < n; i++){
    x(i, 1) = y(i);
  }
  return x;}

List genCI(arma::colvec coefs, arma::colvec stdEr, int n){
  
  NumericVector level = NumericVector::create(0.975);
  NumericVector critval = qt(level, n-2);
  
  arma::rowvec b0CI = arma::rowvec(2);
  arma::rowvec b1CI = arma::rowvec(2);
  b0CI(0) = coefs[0] - critval[0]*stdEr[0];
  b0CI(1) = coefs[0] + critval[0]*stdEr[0];
  b1CI(0) = coefs[1] - critval[0]*stdEr[1]; 
  b1CI(1) = coefs[1] + critval[0]*stdEr[1];
  
  return List::create(Named("beta_0") = b0CI,
                      Named("beta_1") = b1CI);
  }
}



// [[Rcpp::export]]
List SimpLinCpp(const arma::vec x, const arma::vec y) {
  
  //Initialization
  int n = x.n_elem;
  
  //Generate X
  arma::mat X = arma::mat(n, 2).ones();
  X = Get::Set2ndCol(X,x);
  
  arma::colvec coefs = arma::solve(X, y);
  arma::colvec resid = y - X*coefs;
  double SS          = arma::sum(resid.t()*resid)/(n - 2);
  arma::colvec stdEr = arma::sqrt(arma::diagvec(SS*arma::pinv(X.t() * X)));
  
  List Coefs = List::create(Named("Estimates") = coefs,
                            Named("Std_Error") = stdEr);
  
  List CIs = Get::genCI(coefs, stdEr, n);
  
  
  return List::create(Named("Coefs")                = Coefs,
                      Named("CI")                   = CIs,
                      Named("Residuals")            = resid,
                      Named("Predicted")            = X*coefs);
  
}


